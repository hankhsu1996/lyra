#include "lyra/lowering/ast_to_hir/accesses.hpp"

#include <algorithm>
#include <concepts>
#include <cstddef>
#include <expected>
#include <iterator>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Statement.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/sensitivity.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/source/span.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Whether an implicit list follows `call` into the function it calls (LRM
// 9.2.2.2.1): one the clause analyzes as a normal function -- a function of a
// design element or a package, one named hierarchically, a static method named
// through its class, a DPI-C import, whose body is foreign code that reads
// nothing a list can hold and whose defaults are the declaring scope's (LRM
// 35.5.4). The list asks the function each default the call leaves to it, as
// it asks its body. A method called on an object, a static one included, adds
// nothing but the arguments its caller wrote: the clause analyzes nothing of
// its body, so nothing it declares is excluded either, and its defaults, which
// the object's class evaluates, add nothing; a task adds nothing at all; a
// method the front end supplies for a facility of its own -- one of a `std`
// class or of a covergroup (LRM 9.7, 8.30, 19.8) -- has no text to analyze
// and reads nothing a list can hold; and a construction is a reference to a
// class object.
auto IsListed(
    const slang::ast::CallExpression& call,
    const slang::ast::SubroutineSymbol& callee) -> bool {
  return callee.subroutineKind == slang::ast::SubroutineKind::Function &&
         !callee.flags.has(slang::ast::MethodFlags::Constructor) &&
         !IsBuiltInMethod(callee) && !IsMadeOnAnObject(call, callee);
}

// Walks what a function, a procedure or an evaluator runs for the calls an
// implicit list follows.
class ListedCalls : public slang::ast::ASTVisitor<
                        ListedCalls, slang::ast::VisitFlags::AllGood> {
 public:
  ListedCalls(ProcessLowerer& proc, WalkFrame frame)
      : proc_(&proc), frame_(std::move(frame)) {
  }

  void handle(const slang::ast::CallExpression& call) {
    if (failure_.has_value()) return;
    if (const auto* const* callee =
            std::get_if<const slang::ast::SubroutineSymbol*>(
                &call.subroutine)) {
      if (IsListed(call, **callee)) Add(call);
    }
    call.visitExprsNoArgs(*this);
    // A default the call leaves is the callee's code, and the function
    // evaluating it states the calls it makes.
    const auto args = call.arguments();
    for (std::size_t i = 0; i < args.size(); ++i) {
      if (!OmitsArgument(call, i)) args[i]->visit(*this);
    }
  }

  auto Take() && -> diag::Result<std::vector<hir::ExprId>> {
    if (failure_.has_value()) return std::unexpected(*std::move(failure_));
    return std::move(calls_);
  }

 private:
  void Add(const slang::ast::CallExpression& call) {
    auto lowered = proc_->LowerExpr(call, frame_);
    if (!lowered) {
      failure_ = std::move(lowered.error());
      return;
    }
    calls_.push_back(frame_.Exprs().Add(*std::move(lowered)));
  }

  ProcessLowerer* proc_;
  WalkFrame frame_;
  std::vector<hir::ExprId> calls_;
  std::optional<diag::Diagnostic> failure_;
};

template <typename Node>
auto CallsListedIn(
    ProcessLowerer& proc, const WalkFrame& frame, const Node& code)
    -> diag::Result<std::vector<hir::ExprId>> {
  ListedCalls collector(proc, frame);
  code.visit(collector);
  return std::move(collector).Take();
}

// A construction, whose calls no implicit list follows: the list enters no
// constructor (LRM 9.2.2.2.1), and a wait runs it.
struct FollowsNoCalls {};

// What one piece of code a wait or an implicit list asks states: what its text
// reads and writes; the static variables of its own the list excludes however
// a name reaches them, whoever's text reads them (LRM 9.2.2.2.1 a); and the
// code whose calls the list follows. Every access set is built from one of
// these, so no kind of code can state some of what a list asks and drop the
// rest.
struct CodeAccesses {
  NodeAccesses accesses;
  std::vector<AccessedPart> declared;
  std::variant<
      const slang::ast::Statement*, const slang::ast::Expression*,
      FollowsNoCalls>
      calls_in;
};

// The access summary `code` states: what its text reads, what it writes, the
// variables `code` declares, and the calls an implicit list follows out of it.
auto AccessesStated(
    ProcessLowerer& proc, const WalkFrame& frame, CodeAccesses code)
    -> diag::Result<hir::AccessSummary> {
  auto reads = proc.Owner().StaticPrefixesOf(proc, code.accesses.reads, frame);
  if (!reads) return std::unexpected(std::move(reads.error()));
  // A variable the build leaves out of the design with the statement that
  // declares it (LRM 16) is no storage, so nothing excludes it or orders
  // anything by it, whether the code declares it or the left-out statement
  // writes it. A covergroup's options are the coverage library's (LRM 19.7),
  // held where no wait watches, so a write of them wakes nothing to order.
  const auto static_prefixes_of = [&](std::vector<AccessedPart> parts) {
    std::erase_if(parts, [&](const AccessedPart& part) {
      return proc.Owner().InBlockLeftOut(*part.symbol) ||
             IsCovergroupMember(*part.symbol);
    });
    return proc.Owner().StaticPrefixesOf(proc, parts, frame);
  };
  std::vector<hir::WrittenPart> written;
  for (WriteGroup& group : code.accesses.writes) {
    auto prefixes = static_prefixes_of(std::move(group.parts));
    if (!prefixes) return std::unexpected(std::move(prefixes.error()));
    for (hir::StaticPrefix& prefix : *prefixes) {
      written.push_back(
          hir::WriteOf(std::move(prefix), group.lands, group.reach));
    }
  }
  // A prefix naming a larger part than the variable would leave out more than
  // the list does, and is not stated.
  auto declared = static_prefixes_of(std::move(code.declared));
  if (!declared) return std::unexpected(std::move(declared.error()));
  std::erase_if(*declared, [](const hir::StaticPrefix& prefix) {
    return hir::PositionsOf(prefix.part).inexact;
  });
  auto calls = std::visit(
      Overloaded{
          [&](const slang::ast::Statement* body) {
            return CallsListedIn(proc, frame, *body);
          },
          [&](const slang::ast::Expression* expr) {
            return CallsListedIn(proc, frame, *expr);
          },
          [](FollowsNoCalls) -> diag::Result<std::vector<hir::ExprId>> {
            return std::vector<hir::ExprId>{};
          }},
      code.calls_in);
  if (!calls) return std::unexpected(std::move(calls.error()));
  return hir::AccessSummary{
      .reads = *std::move(reads),
      .writes = std::move(written),
      .declared_statics = *std::move(declared),
      .calls = *std::move(calls),
      .unreportable = std::nullopt};
}

// A body is compiled whether or not a wait reaches it, so what it cannot state
// yet is the wait's to refuse when it asks, never the body's. `body` is where
// the refusal stands where what failed names no span of its own.
auto RefusedWhenAsked(
    const WalkFrame& frame, diag::Diagnostic diagnostic, source::Span body)
    -> hir::AccessSummary {
  diag::Diagnostic refusal =
      diag::WithFallbackSpan(std::move(diagnostic), frame.InternSpan(body));
  return hir::AccessSummary{
      .reads = {},
      .writes = {},
      .declared_statics = {},
      .calls = {},
      .unreportable = hir::UnreportableAccesses{
          .why = std::move(refusal.message), .span = refusal.span}};
}

}  // namespace

template <typename Lowerer>
auto CellsOfWaitedExpression(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& expr,
    hir::ExprId lowered, support::EventEdge edge)
    -> diag::Result<std::vector<hir::StaticPrefix>> {
  // A read is analyzed in the symbol whose code holds it: the procedure, or
  // outside any the scope itself.
  const slang::ast::Symbol& holder = [&]() -> const slang::ast::Symbol& {
    if constexpr (std::same_as<Lowerer, ProcessLowerer>) {
      return lowerer.ContainingSymbol();
    } else {
      return frame.reader_scope->asSymbol();
    }
  }();
  // What it reads may be something the front end declares with no span of its
  // own, so a refusal of it stands at the expression.
  return diag::WithFallbackSpan(
      lowerer.Owner().StaticPrefixesOf(
          lowerer, lowerer.Owner().Sensitivity().AnalyzeReads(expr, holder),
          frame, expr, lowered, edge),
      frame.InternSpan(frontend::SpanOf(expr.sourceRange)));
}

template auto CellsOfWaitedExpression(
    ProcessLowerer&, WalkFrame, const slang::ast::Expression&, hir::ExprId,
    support::EventEdge) -> diag::Result<std::vector<hir::StaticPrefix>>;
template auto CellsOfWaitedExpression(
    StructuralScopeLowerer&, WalkFrame, const slang::ast::Expression&,
    hir::ExprId, support::EventEdge)
    -> diag::Result<std::vector<hir::StaticPrefix>>;

auto CellsOfDrivenTarget(
    StructuralScopeLowerer& lowerer, WalkFrame frame,
    const slang::ast::Expression& target, const slang::ast::Symbol& containing,
    hir::ExprId lowered) -> diag::Result<std::vector<hir::StaticPrefix>> {
  const NodeAccesses& accesses =
      lowerer.Owner().Sensitivity().AnalyzeActualAccesses(
          target, containing, hir::ParamDirection::kOutput);
  std::vector<AccessedPart> written;
  for (const WriteGroup& group : accesses.writes) {
    written.insert(written.end(), group.parts.begin(), group.parts.end());
  }
  return diag::WithFallbackSpan(
      lowerer.Owner().StaticPrefixesOf(
          lowerer, written, frame, target, lowered,
          support::EventEdge::kAnyChange),
      frame.InternSpan(frontend::SpanOf(target.sourceRange)));
}

auto AccessesOfFunctionBody(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::SubroutineSymbol& function) -> hir::AccessSummary {
  auto accesses = AccessesStated(
      proc, frame,
      CodeAccesses{
          .accesses = proc.Owner().Sensitivity().AnalyzeAccesses(function),
          .declared = StaticsDeclaredIn(function),
          .calls_in = &function.getBody()});
  if (!accesses) {
    return RefusedWhenAsked(
        frame, std::move(accesses.error()),
        frontend::PointSpanOf(function.location));
  }
  return *std::move(accesses);
}

auto AccessesOfEvaluator(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::Expression& expr,
    hir::ParamDirection result_direction,
    std::span<const slang::ast::FormalArgumentSymbol* const> parameters)
    -> hir::AccessSummary {
  NodeAccesses text = proc.Owner().Sensitivity().AnalyzeActualAccesses(
      expr, proc.ContainingSymbol(), result_direction);
  const auto handed = [&](const AccessedPart& part) {
    return std::ranges::contains(parameters, part.symbol);
  };
  std::erase_if(text.reads, handed);
  for (WriteGroup& group : text.writes) {
    std::erase_if(group.parts, handed);
  }
  // An expression declares nothing of its own.
  auto accesses = AccessesStated(
      proc, frame,
      CodeAccesses{
          .accesses = std::move(text), .declared = {}, .calls_in = &expr});
  if (!accesses) {
    return RefusedWhenAsked(
        frame, std::move(accesses.error()),
        frontend::PointSpanOf(proc.ContainingSymbol().location));
  }
  return *std::move(accesses);
}

auto AccessesOfConstruction(
    ProcessLowerer& proc, WalkFrame frame, const slang::ast::ClassType& cls,
    const slang::ast::SubroutineSymbol* constructor,
    const slang::ast::Expression* base_clause) -> hir::AccessSummary {
  // Only a wait asks a construction what it reads, and a wait leaves nothing
  // out, so a construction states its reads alone.
  NodeAccesses accesses;
  if (constructor != nullptr) {
    accesses.reads =
        proc.Owner().Sensitivity().AnalyzeAccesses(*constructor).reads;
  }
  // What the class itself evaluates as an object is built, in the class's own
  // scope: each property initializer, and the arguments an extends specifier
  // hands the base.
  std::vector<const slang::ast::Expression*> evaluated_by_the_class;
  for (const auto& property :
       MembersOfType<slang::ast::ClassPropertySymbol>(cls)) {
    if (property.getParentScope() != &cls ||
        property.lifetime == slang::ast::VariableLifetime::Static) {
      continue;
    }
    if (const slang::ast::Expression* init = property.getInitializer();
        init != nullptr) {
      evaluated_by_the_class.push_back(init);
    }
  }
  if (base_clause != nullptr) evaluated_by_the_class.push_back(base_clause);
  for (const slang::ast::Expression* expr : evaluated_by_the_class) {
    std::ranges::copy(
        proc.Owner().Sensitivity().AnalyzeReads(*expr, cls),
        std::back_inserter(accesses.reads));
  }
  auto stated = AccessesStated(
      proc, frame,
      CodeAccesses{
          .accesses = std::move(accesses),
          .declared = {},
          .calls_in = FollowsNoCalls{}});
  if (!stated) {
    return RefusedWhenAsked(
        frame, std::move(stated.error()), frontend::PointSpanOf(cls.location));
  }
  return *std::move(stated);
}

auto AccessesOfProcedure(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ProceduralBlockSymbol& procedure)
    -> diag::Result<hir::AccessSummary> {
  // The procedure states what its own text reads and writes and the static
  // variables it declares, and each function it calls states its own once the
  // list is collected, wherever the function is declared. What it reads may be
  // something the front end declares with no span of its own, so a refusal of
  // it stands at the procedure.
  return diag::WithFallbackSpan(
      AccessesStated(
          proc, frame,
          CodeAccesses{
              .accesses =
                  proc.Owner().Sensitivity().AnalyzeProcedureText(procedure),
              .declared = StaticsDeclaredIn(procedure),
              .calls_in = &procedure.getBody()}),
      frame.InternSpan(frontend::PointSpanOf(procedure.location)));
}

auto WritesOfProcedure(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::ProceduralBlockSymbol& procedure) -> hir::AccessSummary {
  const NodeAccesses& text =
      proc.Owner().Sensitivity().AnalyzeProcedureText(procedure);
  // A nonblocking write lands in the NBA region (LRM 10.4.2), where no pass
  // takes reactions in an order, and no list is collected here for it to be
  // left out of.
  std::vector<WriteGroup> as_run;
  std::ranges::copy_if(
      text.writes, std::back_inserter(as_run), [](const WriteGroup& group) {
        switch (group.lands) {
          case support::WriteLands::kAsTheBodyRuns:
            return true;
          case support::WriteLands::kInTheNbaRegion:
            return false;
        }
        throw InternalError("WritesOfProcedure: unknown WriteLands");
      });
  auto writes = AccessesStated(
      proc, frame,
      CodeAccesses{
          .accesses = NodeAccesses{.reads = {}, .writes = std::move(as_run)},
          .declared = {},
          .calls_in = &procedure.getBody()});
  if (!writes) {
    return RefusedWhenAsked(
        frame, std::move(writes.error()),
        frontend::PointSpanOf(procedure.location));
  }
  return *std::move(writes);
}

}  // namespace lyra::lowering::ast_to_hir
