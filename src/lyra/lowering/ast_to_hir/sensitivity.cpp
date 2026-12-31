#include "lyra/lowering/ast_to_hir/sensitivity.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <span>
#include <type_traits>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/analysis/AnalysisManager.h>
#include <slang/analysis/AnalysisOptions.h>
#include <slang/analysis/AnalyzedProcedure.h>
#include <slang/analysis/DataFlowAnalysis.h>
#include <slang/ast/ASTVisitor.h>
#include <slang/ast/EvalContext.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Patterns.h>
#include <slang/ast/Statement.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/ValuePath.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/statements/ConditionalStatements.h>
#include <slang/ast/statements/LoopStatements.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/Type.h>
#include <slang/util/TypeTraits.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/lowering/ast_to_hir/expression/evaluates_argument.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/support/access_summary.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// What a text does with a declaration where it names it: reads it, assigns it,
// or hands it to an `output` formal, which the call writes as it returns (LRM
// 13.5).
enum class NameUse : std::uint8_t { kRead, kAssigned, kHandedToOutput };

auto IsWrite(NameUse use) -> bool {
  switch (use) {
    case NameUse::kRead:
      return false;
    case NameUse::kAssigned:
    case NameUse::kHandedToOutput:
      return true;
  }
  throw InternalError("IsWrite: unknown NameUse");
}

// One name a text reaches a declaration by: the declaration, the longest
// static prefix the source wrote, the expression the name starts at, whether
// the name goes on past its prefix, what the text does with it there, whether
// it stands in an immediate assertion's action, and when a write of it lands.
struct NameInText {
  const slang::ast::ValueSymbol* symbol = nullptr;
  const slang::ast::Expression* prefix = nullptr;
  const slang::ast::Expression* start = nullptr;
  bool ends_at_prefix = false;
  NameUse use = NameUse::kRead;
  bool in_action = false;
  support::WriteLands lands = support::WriteLands::kAsTheBodyRuns;
};

// A static class property is where a path through it starts (LRM 8.9).
auto IsStaticProperty(const slang::ast::MemberAccessExpression& access)
    -> bool {
  const auto* property = access.member.as_if<slang::ast::ClassPropertySymbol>();
  return property != nullptr &&
         property->lifetime == slang::ast::VariableLifetime::Static;
}

// A member reached through a class handle (LRM 8.4) is no part of the
// variable holding the handle, so writing it writes nothing that variable
// holds.
auto IsThroughHandle(const slang::ast::MemberAccessExpression& access) -> bool {
  const auto& value_type = access.value().type->getCanonicalType();
  return value_type.isObjectHandleType() || value_type.isVoid();
}

// Every name in a node's text and every call of a subroutine it makes, in the
// order the text has them. A name is marked read or written as LRM 9.2.2.2.1
// and 9.4.2.2 count it: an assignment's target and an output argument are
// written, a nonblocking assignment's as its update lands (LRM 10.4.2); a
// compound assignment's target and an `++` / `--` operand, which read the value
// they replace (LRM 11.4.1, 11.4.2), an `inout` and a by-reference argument are
// both; what selects inside any name, and what else an expression names, is
// read. Naming a place to override it or to end an override of it does neither
// (LRM 10.6), nor does naming an array for indices its type gives (LRM 12.7.3).
// An argument a call leaves to its default is the callee's code, evaluated
// where the callee is declared (LRM 13.5.3), so it is no text of the node's and
// counts for neither, and nor does a timing control's own expression (LRM
// 9.2.2.2.1 c) or a concurrent assertion, which runs apart from the statement
// holding it. Every name counts wherever the text has it, so a branch that a
// value the body is built with never takes still counts, and so does a select
// that value puts past its value's end. A name or a call in an immediate
// assertion's action is marked so. The call a deferred assertion's action is
// runs apart from the node, so it is no call the node makes and what it writes
// through a reference is no write of the node's, while its arguments are
// evaluated as the assertion is (LRM 16.4).
class TextCollector : public slang::ast::ASTVisitor<
                          TextCollector, slang::ast::VisitFlags::AllGood> {
 public:
  TextCollector(
      slang::ast::EvalContext& eval_context, std::vector<NameInText>& names,
      std::vector<CallMade>& calls)
      : eval_context_(&eval_context), names_(&names), calls_(&calls) {
  }

  template <typename T>
    requires(
        std::is_same_v<T, slang::ast::NamedValueExpression> ||
        std::is_same_v<T, slang::ast::HierarchicalValueExpression> ||
        std::is_same_v<T, slang::ast::ElementSelectExpression> ||
        std::is_same_v<T, slang::ast::RangeSelectExpression> ||
        std::is_same_v<T, slang::ast::MemberAccessExpression>)
  void handle(const T& expr) {
    const slang::ast::ValuePath path(expr, *eval_context_);
    bool through_a_handle = false;
    for (const slang::ast::Expression& elem : path) {
      const auto* access = elem.as_if<slang::ast::MemberAccessExpression>();
      through_a_handle |= access != nullptr && IsThroughHandle(*access);
    }
    const slang::ast::Expression* prefix =
        PrefixAsWritten(path, *eval_context_);
    if (prefix != nullptr) {
      names_->push_back(
          NameInText{
              .symbol = path.rootSymbol(),
              .prefix = prefix,
              .start = path.rootExpr,
              .ends_at_prefix = path.fullExpr == prefix,
              .use = through_a_handle ? NameUse::kRead : use_,
              .in_action = in_action_,
              .lands = nonblocking_ ? support::WriteLands::kInTheNbaRegion
                                    : support::WriteLands::kAsTheBodyRuns});
    }
    const NameUse outer_use = std::exchange(use_, NameUse::kRead);
    const bool outer_nonblocking = std::exchange(nonblocking_, false);
    for (const slang::ast::Expression& elem : path) {
      if (const auto* select =
              elem.as_if<slang::ast::ElementSelectExpression>()) {
        select->selector().visit(*this);
      } else if (
          const auto* range = elem.as_if<slang::ast::RangeSelectExpression>()) {
        range->left().visit(*this);
        range->right().visit(*this);
      } else if (
          const auto* access =
              elem.as_if<slang::ast::MemberAccessExpression>()) {
        // What names a static property -- `objs[i].count` -- is still read
        // to reach it.
        if (IsStaticProperty(*access)) access->value().visit(*this);
      } else if (elem.as_if<slang::ast::ValueExpressionBase>() == nullptr) {
        elem.visit(*this);
      }
    }
    use_ = outer_use;
    nonblocking_ = outer_nonblocking;
  }

  void handle(const slang::ast::AssignmentExpression& assign) {
    if (assign.isLValueArg()) {
      Write(assign.left(), NameUse::kHandedToOutput);
      return;
    }
    // A nonblocking assignment's update lands in the NBA region (LRM 10.4.2),
    // while what selects inside its target is read as it runs.
    const bool outer = std::exchange(nonblocking_, assign.isNonBlocking());
    if (assign.isCompound()) {
      ReadAndWrite(assign.left());
    } else {
      Write(assign.left(), NameUse::kAssigned);
    }
    nonblocking_ = outer;
    assign.right().visit(*this);
  }

  void handle(const slang::ast::UnaryExpression& unary) {
    if (slang::ast::OpInfo::isLValue(unary.op)) {
      ReadAndWrite(unary.operand());
      return;
    }
    visitDefault(unary);
  }

  void handle(const slang::ast::CallExpression& call) {
    call.visitExprsNoArgs(*this);
    const auto args = call.arguments();
    if (const auto* system =
            std::get_if<slang::ast::CallExpression::SystemCallInfo>(
                &call.subroutine)) {
      for (std::size_t i = 0; i < args.size(); ++i) {
        if (!EvaluatesArgument(call, i)) continue;
        if (system->subroutine->isArgByRef(i)) {
          ReadAndWrite(*args[i]);
        } else {
          args[i]->visit(*this);
        }
      }
      return;
    }
    // A target read and written is gone through twice, and what selects inside
    // it runs once.
    if (calls_kept_.insert(&call).second) {
      calls_->push_back({.call = &call, .in_action = in_action_});
    }
    const slang::ast::SubroutineSymbol* callee =
        std::get<const slang::ast::SubroutineSymbol*>(call.subroutine);
    const auto formals = callee->getArguments();
    for (std::size_t i = 0; i < args.size(); ++i) {
      if (OmitsArgument(call, i)) continue;
      const slang::ast::Expression* written = ArgLValue(*args[i]);
      BindActual(
          written != nullptr ? *written : *args[i],
          ParamDirectionOf(*formals[i]));
    }
  }

  // A call made apart from the node, whose arguments are evaluated as the node
  // runs: it reads them and does nothing else here.
  void ReadActualsOf(const slang::ast::CallExpression& call) {
    call.visitExprsNoArgs(*this);
    const auto args = call.arguments();
    for (std::size_t i = 0; i < args.size(); ++i) {
      if (!OmitsArgument(call, i)) args[i]->visit(*this);
    }
  }

  // What a call does to `actual`, the place or the value it binds to a formal
  // of `direction` (LRM 13.5): reads what an input or a `const ref` is handed,
  // writes the place an `output` names, and reads and writes the one an
  // `inout` copies in and back or a `ref` lends.
  void BindActual(
      const slang::ast::Expression& actual, hir::ParamDirection direction) {
    switch (direction) {
      case hir::ParamDirection::kInput:
      case hir::ParamDirection::kConstRef:
        actual.visit(*this);
        return;
      case hir::ParamDirection::kOutput:
        Write(actual, NameUse::kHandedToOutput);
        return;
      case hir::ParamDirection::kInOut:
      case hir::ParamDirection::kRef:
        ReadAndWrite(actual);
        return;
    }
    throw InternalError("TextCollector::BindActual: unknown ParamDirection");
  }

  // A procedural `assign` writes its target as any assignment does, so an
  // `always_comb` making one is the only process that may assign it (LRM
  // 9.2.2.2). A `force` is made to override what another process assigns (LRM
  // 10.6.2), so it is no such write, and every select in its target is
  // constant, so nothing there is read either.
  void handle(const slang::ast::ProceduralAssignStatement& stmt) {
    if (stmt.isForce) {
      stmt.assignment.as<slang::ast::AssignmentExpression>().right().visit(
          *this);
      return;
    }
    visitDefault(stmt);
  }

  // Ending an override gives its target no value of the statement's own (LRM
  // 10.6.1, 10.6.2), and every select in the target is constant.
  void handle(
      [[maybe_unused]] const slang::ast::ProceduralDeassignStatement& stmt) {
  }

  // A loop over an array reads the indices it has (LRM 12.7.3), which are the
  // program's wherever a dimension it has a variable for is dynamically sized.
  void handle(const slang::ast::ForeachLoopStatement& stmt) {
    const bool sized_by_the_program =
        std::ranges::any_of(stmt.loopDims, [](const auto& dim) {
          return dim.loopVar != nullptr && !dim.range.has_value();
        });
    if (sized_by_the_program) stmt.arrayRef.visit(*this);
    stmt.body.visit(*this);
  }

  // An automatic's initializer runs each time its block is entered; a static
  // one's runs once before time zero (LRM 6.21), so it reads nothing here.
  void handle(const slang::ast::VariableDeclStatement& stmt) {
    if (stmt.symbol.lifetime == slang::ast::VariableLifetime::Static) return;
    if (const slang::ast::Expression* init = stmt.symbol.getInitializer();
        init != nullptr) {
      init->visit(*this);
    }
  }

  void handle(const slang::ast::TimedStatement& stmt) {
    stmt.stmt.visit(*this);
  }

  void handle(const slang::ast::WaitStatement& stmt) {
    stmt.stmt.visit(*this);
  }

  void handle(const slang::ast::EventTriggerStatement& stmt) {
    stmt.target.visit(*this);
  }

  void handle(const slang::ast::WaitOrderStatement& stmt) {
    if (stmt.ifTrue != nullptr) stmt.ifTrue->visit(*this);
    if (stmt.ifFalse != nullptr) stmt.ifFalse->visit(*this);
  }

  // A concurrent assertion, and one a checker holds, runs apart from the
  // statement it is written in (LRM 16.14.6, 17.3), so it is no part of what
  // that statement reads or writes.
  void handle(
      [[maybe_unused]] const slang::ast::ConcurrentAssertionStatement& stmt) {
  }
  void handle(
      [[maybe_unused]] const slang::ast::ProceduralCheckerStatement& stmt) {
  }

  // What a `randsequence` reads (LRM 18.17) is not yet collected.
  void handle([[maybe_unused]] const slang::ast::RandSequenceStatement& stmt) {
  }

  // Every other statement evaluates each expression a visit of it reaches.
  template <typename T>
    requires std::is_base_of_v<slang::ast::Statement, T>
  void handle(const T& stmt) {
    static_assert(
        slang::IsAnyOf<
            T, slang::ast::InvalidStatement, slang::ast::EmptyStatement,
            slang::ast::StatementList, slang::ast::BlockStatement,
            slang::ast::ExpressionStatement, slang::ast::ReturnStatement,
            slang::ast::BreakStatement, slang::ast::ContinueStatement,
            slang::ast::DisableStatement, slang::ast::DisableForkStatement,
            slang::ast::WaitForkStatement, slang::ast::ConditionalStatement,
            slang::ast::CaseStatement, slang::ast::PatternCaseStatement,
            slang::ast::RandCaseStatement, slang::ast::ForLoopStatement,
            slang::ast::RepeatLoopStatement, slang::ast::WhileLoopStatement,
            slang::ast::DoWhileLoopStatement, slang::ast::ForeverLoopStatement>,
        "a kind of statement has to say which of the names it holds it reads");
    visitDefault(stmt);
  }

  // A deferred assertion's action is nothing, or one call with no `output` or
  // `inout` argument, made in a later region (LRM 16.4).
  void handle(const slang::ast::ImmediateAssertionStatement& stmt) {
    stmt.cond.visit(*this);
    const bool outer = std::exchange(in_action_, true);
    for (const slang::ast::Statement* action : {stmt.ifTrue, stmt.ifFalse}) {
      if (action == nullptr) continue;
      if (!stmt.isDeferred) {
        action->visit(*this);
      } else if (
          const auto* made_later =
              action->as_if<slang::ast::ExpressionStatement>()) {
        ReadActualsOf(made_later->expr.as<slang::ast::CallExpression>());
      }
    }
    in_action_ = outer;
  }

 private:
  void Write(const slang::ast::Expression& target, NameUse use) {
    const NameUse outer = std::exchange(use_, use);
    target.visit(*this);
    use_ = outer;
  }

  // A place the text both reads and writes: what a compound assignment or an
  // `++` / `--` replaces, and what an `inout` or by-reference argument hands
  // the callee (LRM 13.5).
  void ReadAndWrite(const slang::ast::Expression& target) {
    Write(target, NameUse::kAssigned);
    target.visit(*this);
  }

  // The longest static prefix of `path` (LRM 11.5.3) as the source wrote it:
  // the outermost select whose own selector and every selector inside it are
  // constant expressions, and the name itself where there is none. A select
  // is static where its selector evaluates as a constant expression around the
  // node, whatever the kind of the value it selects from -- an element of a
  // queue, a dynamic or an associative array, a character of a string -- and
  // a select past its value's end still does. None where the path starts at
  // something no name declares.
  static auto PrefixAsWritten(
      const slang::ast::ValuePath& path, slang::ast::EvalContext& eval_context)
      -> const slang::ast::Expression* {
    const slang::ast::Expression* prefix = nullptr;
    const auto note = [&](const slang::ast::Expression& select,
                          bool is_static) {
      if (!is_static) {
        prefix = nullptr;
      } else if (prefix == nullptr) {
        prefix = &select;
      }
    };
    const auto constant = [&](const slang::ast::Expression& selector) {
      return !selector.eval(eval_context).bad();
    };
    for (const slang::ast::Expression& elem : path) {
      if (const auto* select =
              elem.as_if<slang::ast::ElementSelectExpression>()) {
        note(elem, constant(select->selector()));
      } else if (
          const auto* range = elem.as_if<slang::ast::RangeSelectExpression>()) {
        note(elem, constant(range->left()) && constant(range->right()));
      } else if (
          const auto* access =
              elem.as_if<slang::ast::MemberAccessExpression>()) {
        if (!IsStaticProperty(*access)) {
          note(elem, !IsThroughHandle(*access));
        } else if (prefix == nullptr) {
          prefix = &elem;
        }
      } else if (elem.as_if<slang::ast::ValueExpressionBase>() != nullptr) {
        if (prefix == nullptr) prefix = &elem;
      } else {
        return nullptr;
      }
    }
    return path.rootSymbol() == nullptr ? nullptr : prefix;
  }

  slang::ast::EvalContext* eval_context_;
  std::vector<NameInText>* names_;
  std::vector<CallMade>* calls_;
  std::unordered_set<const slang::ast::CallExpression*> calls_kept_;
  NameUse use_ = NameUse::kRead;
  bool nonblocking_ = false;
  bool in_action_ = false;
};

// What a node brings into being itself: the scopes it opens, whose
// declarations are its own, and the variables it introduces for its own
// evaluation -- an array method's iterator (LRM 7.12) and a pattern's binding
// (LRM 12.6) -- which belong to no scope it opens. The scopes are in the order
// the text opens them, and `opened` finds one among them.
struct NodeDeclarations {
  std::vector<const slang::ast::Scope*> scopes;
  std::unordered_set<const slang::ast::Scope*> opened;
  std::unordered_set<const slang::ast::ValueSymbol*> temporaries;

  void Open(const slang::ast::Scope& scope) {
    if (opened.insert(&scope).second) scopes.push_back(&scope);
  }
};

class DeclarationsCollector
    : public slang::ast::ASTVisitor<
          DeclarationsCollector, slang::ast::VisitFlags::AllGood> {
 public:
  explicit DeclarationsCollector(NodeDeclarations& declarations)
      : declarations_(&declarations) {
  }

  void handle(const slang::ast::BlockStatement& block) {
    if (block.blockSymbol != nullptr) {
      declarations_->Open(*block.blockSymbol);
    }
    visitDefault(block);
  }

  void handle(const slang::ast::CallExpression& call) {
    if (const auto* system =
            std::get_if<slang::ast::CallExpression::SystemCallInfo>(
                &call.subroutine)) {
      if (const slang::ast::ValueSymbol* iterator =
              system->getIteratorInfo().second;
          iterator != nullptr) {
        declarations_->temporaries.insert(iterator);
      }
    }
    visitDefault(call);
  }

  void handle(const slang::ast::VariablePattern& pattern) {
    declarations_->temporaries.insert(&pattern.variable);
  }

 private:
  NodeDeclarations* declarations_;
};

template <typename Node>
auto DeclarationsOf(const Node& node) -> NodeDeclarations {
  NodeDeclarations declarations;
  DeclarationsCollector collector(declarations);
  node.visit(collector);
  return declarations;
}

// What a subroutine brings into being: what its body declares, and its own
// scope, which holds its formals and its result.
auto DeclarationsOfSubroutine(const slang::ast::SubroutineSymbol& subroutine)
    -> NodeDeclarations {
  NodeDeclarations declarations = DeclarationsOf(subroutine.getBody());
  declarations.Open(subroutine);
  return declarations;
}

// Whether `variable`, declared inside a node, lives from time zero (LRM 6.21):
// static storage the source declared, never one the front end made.
auto IsDeclaredStatic(const slang::ast::VariableSymbol& variable) -> bool {
  return HasStaticStorage(variable) &&
         !variable.flags.has(slang::ast::VariableFlags::CompilerGenerated);
}

// Whether the node brings `symbol` into being: a temporary it introduces, or a
// declaration of a scope it opens.
auto IsDeclaredInside(
    const slang::ast::ValueSymbol& symbol, const NodeDeclarations& declarations)
    -> bool {
  if (declarations.temporaries.contains(&symbol)) return true;
  for (const slang::ast::Scope* scope = symbol.getParentScope();
       scope != nullptr; scope = scope->asSymbol().getParentScope()) {
    if (declarations.opened.contains(scope)) return true;
  }
  return false;
}

// Whether a read of `symbol` inside a node is a read of state that is there
// before the node runs. What is declared outside is; so is a static variable
// the source declares inside, which lives from time zero (LRM 6.21). An
// automatic one and a function's result come into being as the node is
// entered, a formal holds what each call binds to it, and a temporary holds
// only what the node puts in it.
auto IsStateOutside(
    const slang::ast::ValueSymbol& symbol, const NodeDeclarations& declarations)
    -> bool {
  if (declarations.temporaries.contains(&symbol)) return false;
  if (!IsDeclaredInside(symbol, declarations)) return true;
  if (symbol.kind != slang::ast::SymbolKind::Variable) return false;
  return IsDeclaredStatic(symbol.as<slang::ast::VariableSymbol>());
}

// What `name` states of its declaration: all of it where its prefix is the
// name itself, or where the declaration has no part a select states; the part
// its prefix names otherwise.
auto PartNamed(const NameInText& name) -> StatedPart {
  const PartAddressing addressing = PartAddressingOf(name.symbol->getType());
  if (name.prefix == name.start || addressing == PartAddressing::kWholeOnly) {
    return WholePart{};
  }
  return SelectedParts{.prefixes = {name.prefix}};
}

// How much of the part `name` states its write reaches. A write that goes on
// past a prefix that is a select into a value whose parts are stated by
// selects -- an entry of an associative array, an element at an index the
// program computes -- writes only somewhere inside what the prefix names.
auto WriteReachOf(const NameInText& name) -> support::WriteReach {
  const bool inside =
      name.prefix != name.start && !name.ends_at_prefix &&
      PartAddressingOf(name.symbol->getType()) == PartAddressing::kSelects;
  return inside ? support::WriteReach::kSomewhereInside
                : support::WriteReach::kWhole;
}

// One access per declaration of the `names` `kept` keeps, in the order the
// text first names each, holding every prefix it names that declaration by
// once; all of the declaration where any name reaches all of it.
template <typename Keep>
auto AccessesOf(std::span<const NameInText> names, const Keep& kept)
    -> std::vector<AccessedPart> {
  std::vector<AccessedPart> out;
  // Where each declaration's access stands in `out`. A prefix and the start
  // of a name are expressions of one name, which names one declaration, so
  // each is kept once by its own address.
  std::unordered_map<const slang::ast::ValueSymbol*, std::size_t> access_of;
  std::unordered_set<const slang::ast::Expression*> prefixes_kept;
  for (const NameInText& name : names) {
    if (!kept(name)) continue;
    StatedPart part = PartNamed(name);
    const auto [at, first] = access_of.try_emplace(name.symbol, out.size());
    if (first) {
      if (const auto* selected = std::get_if<SelectedParts>(&part)) {
        prefixes_kept.insert(selected->prefixes.front());
      }
      out.push_back(
          {.symbol = name.symbol, .part = std::move(part), .reached_by = {}});
      continue;
    }
    AccessedPart& access = out[at->second];
    auto* named = std::get_if<SelectedParts>(&access.part);
    if (named == nullptr) continue;
    if (std::holds_alternative<WholePart>(part)) {
      access.part = WholePart{};
      continue;
    }
    const slang::ast::Expression* prefix =
        std::get<SelectedParts>(part).prefixes.front();
    if (prefixes_kept.insert(prefix).second) named->prefixes.push_back(prefix);
  }
  // Every name the text reaches a declaration by, read or written, is one it
  // is reached by from another instance too.
  std::unordered_set<const slang::ast::Expression*> starts_kept;
  for (const NameInText& name : names) {
    const auto at = access_of.find(name.symbol);
    if (at != access_of.end() && starts_kept.insert(name.start).second) {
      out[at->second].reached_by.push_back(name.start);
    }
  }
  return out;
}

// The names a text holds and the calls it makes.
struct TextContents {
  std::vector<NameInText> names;
  std::vector<CallMade> calls;
};

// What the text `collect` hands a collector names of the state there before the
// node it is in runs, given what that node declares, settled against the scope
// around `containing_symbol`, and the calls it makes.
template <typename Collect>
auto ContentsCollected(
    const slang::ast::Symbol& containing_symbol,
    const NodeDeclarations& declarations, Collect collect) -> TextContents {
  slang::ast::EvalContext eval_context(
      containing_symbol, slang::ast::EvalFlags::SpecparamsAllowed);
  TextContents contents;
  TextCollector collector(eval_context, contents.names, contents.calls);
  collect(collector);
  std::erase_if(contents.names, [&](const NameInText& name) {
    return !IsStateOutside(*name.symbol, declarations);
  });
  return contents;
}

// What that text reads and writes of that state, and the calls it makes. An
// immediate assertion's action reads nothing here, its expressions adding
// nothing to the list these reads make (LRM 9.2.2.2.1).
template <typename Collect>
auto AccessesCollected(
    const slang::ast::Symbol& containing_symbol,
    const NodeDeclarations& declarations, Collect collect) -> NodeAccesses {
  auto [names, calls] =
      ContentsCollected(containing_symbol, declarations, collect);
  std::erase_if(names, [](const NameInText& name) {
    return name.in_action && !IsWrite(name.use);
  });
  NodeAccesses accesses{
      .reads = AccessesOf(
          names, [](const NameInText& name) { return !IsWrite(name.use); }),
      .writes = {},
      .calls = std::move(calls)};
  for (const support::WriteLands lands :
       {support::WriteLands::kAsTheBodyRuns,
        support::WriteLands::kInTheNbaRegion}) {
    for (const support::WriteReach reach :
         {support::WriteReach::kWhole, support::WriteReach::kSomewhereInside}) {
      accesses.writes.push_back(
          WriteGroup{
              .lands = lands,
              .reach = reach,
              .parts = AccessesOf(names, [&](const NameInText& name) {
                return IsWrite(name.use) && name.lands == lands &&
                       WriteReachOf(name) == reach;
              })});
    }
  }
  return accesses;
}

// What `node` reads and writes of the state there before it runs.
template <typename Node>
auto AccessesOfNode(
    const slang::ast::Symbol& containing_symbol, const Node& node,
    const NodeDeclarations& declarations) -> NodeAccesses {
  return AccessesCollected(
      containing_symbol, declarations,
      [&](TextCollector& collector) { node.visit(collector); });
}

// The variables a statement uses only to control its `for` loops: each is
// assigned by the initialization of a loop (LRM 12.7.1) before that loop reads
// it, and the statement names it nowhere outside such a loop.
class LoopControlCollector
    : public slang::ast::ASTVisitor<
          LoopControlCollector, slang::ast::VisitFlags::AllGood> {
 public:
  void handle(const slang::ast::ForLoopStatement& loop) {
    // What an initialization reads, it reads before the variable it assigns is
    // under the loop's control, so `for (i = i + 1; ...)` still names `i`.
    std::vector<const slang::ast::Symbol*> controlled;
    for (const slang::ast::Expression* initializer : loop.initializers) {
      const slang::ast::Symbol* assigned = VariableAssignedWhole(*initializer);
      if (assigned == nullptr) {
        initializer->visit(*this);
        continue;
      }
      initializer->as<slang::ast::AssignmentExpression>().right().visit(*this);
      controlled.push_back(assigned);
    }
    for (const slang::ast::VariableSymbol* declared : loop.loopVars) {
      if (const slang::ast::Expression* value = declared->getInitializer();
          value != nullptr) {
        value->visit(*this);
      }
    }
    controls_.insert(controlled.begin(), controlled.end());
    for (const slang::ast::Symbol* symbol : controlled) {
      ++under_control_[symbol];
    }
    if (loop.stopExpr != nullptr) loop.stopExpr->visit(*this);
    for (const slang::ast::Expression* step : loop.steps) {
      step->visit(*this);
    }
    loop.body.visit(*this);
    for (const slang::ast::Symbol* symbol : controlled) {
      if (--under_control_[symbol] == 0) under_control_.erase(symbol);
    }
  }

  void handle(const slang::ast::NamedValueExpression& name) {
    if (!under_control_.contains(&name.symbol)) {
      named_outside_.insert(&name.symbol);
    }
  }

  [[nodiscard]] auto OnlyLoopControls() const
      -> std::unordered_set<const slang::ast::Symbol*> {
    std::unordered_set<const slang::ast::Symbol*> only;
    for (const slang::ast::Symbol* symbol : controls_) {
      if (!named_outside_.contains(symbol)) only.insert(symbol);
    }
    return only;
  }

 private:
  // The variable `expr` assigns by name with a plain `=`, and null where it is
  // any other expression.
  static auto VariableAssignedWhole(const slang::ast::Expression& expr)
      -> const slang::ast::Symbol* {
    if (expr.kind != slang::ast::ExpressionKind::Assignment) return nullptr;
    const auto& assignment = expr.as<slang::ast::AssignmentExpression>();
    if (assignment.isCompound()) return nullptr;
    const slang::ast::Expression& target = assignment.left();
    if (target.kind != slang::ast::ExpressionKind::NamedValue) return nullptr;
    return &target.as<slang::ast::NamedValueExpression>().symbol;
  }

  std::unordered_set<const slang::ast::Symbol*> controls_;
  // How many loops enclosing what is visited control each variable.
  std::unordered_map<const slang::ast::Symbol*, std::size_t> under_control_;
  std::unordered_set<const slang::ast::Symbol*> named_outside_;
};

// Whether an `@*` over a statement lists a name it uses this way: every one it
// has but the target of an assignment (LRM 9.4.2.2).
auto IsListedImplicitly(NameUse use) -> bool {
  switch (use) {
    case NameUse::kRead:
    case NameUse::kHandedToOutput:
      return true;
    case NameUse::kAssigned:
      return false;
  }
  throw InternalError("IsListedImplicitly: unknown NameUse");
}

// Every static variable a scope `declarations` names declares, each whole.
auto StaticsIn(const NodeDeclarations& declarations)
    -> std::vector<AccessedPart> {
  std::vector<AccessedPart> statics;
  for (const slang::ast::Scope* scope : declarations.scopes) {
    for (const auto& variable :
         MembersOfType<slang::ast::VariableSymbol>(*scope)) {
      if (!IsDeclaredStatic(variable)) continue;
      statics.push_back(
          {.symbol = &variable, .part = WholePart{}, .reached_by = {}});
    }
  }
  return statics;
}

}  // namespace

auto StaticsDeclaredIn(const slang::ast::SubroutineSymbol& function)
    -> std::vector<AccessedPart> {
  return StaticsIn(DeclarationsOfSubroutine(function));
}

auto StaticsDeclaredIn(const slang::ast::ProceduralBlockSymbol& procedure)
    -> std::vector<AccessedPart> {
  return StaticsIn(DeclarationsOf(procedure.getBody()));
}

auto PartAddressingOf(const slang::ast::Type& type) -> PartAddressing {
  const slang::ast::Type& canonical = type.getCanonicalType();
  if (canonical.isIntegral()) {
    return PartAddressing::kBits;
  }
  if (canonical.isUnpackedArray() || canonical.isUnpackedStruct() ||
      canonical.isString()) {
    return PartAddressing::kSelects;
  }
  return PartAddressing::kWholeOnly;
}

SensitivityAnalyzer::SensitivityAnalyzer()
    : manager_(
          std::make_unique<slang::analysis::AnalysisManager>(
              slang::analysis::AnalysisOptions{
                  .flags = slang::analysis::AnalysisFlags::
                      IgnoreConstantConditions})),
      context_(std::make_unique<slang::analysis::AnalysisContext>(*manager_)) {
}

SensitivityAnalyzer::~SensitivityAnalyzer() = default;
SensitivityAnalyzer::SensitivityAnalyzer(SensitivityAnalyzer&&) noexcept =
    default;
auto SensitivityAnalyzer::operator=(SensitivityAnalyzer&&) noexcept
    -> SensitivityAnalyzer& = default;

auto SensitivityAnalyzer::AnalyzeReads(
    const slang::ast::Expression& expr,
    const slang::ast::Symbol& containing_symbol)
    -> const std::vector<AccessedPart>& {
  return AnalyzeAccesses(expr, containing_symbol).reads;
}

auto SensitivityAnalyzer::AnalyzeAccesses(
    const slang::ast::Expression& expr,
    const slang::ast::Symbol& containing_symbol) -> const NodeAccesses& {
  if (const auto it = expression_cache_.find(&expr);
      it != expression_cache_.end()) {
    return it->second;
  }
  auto [inserted_it, _] = expression_cache_.emplace(
      &expr, AccessesOfNode(containing_symbol, expr, DeclarationsOf(expr)));
  return inserted_it->second;
}

auto SensitivityAnalyzer::AnalyzeActualAccesses(
    const slang::ast::Expression& actual,
    const slang::ast::Symbol& containing_symbol, hir::ParamDirection direction)
    -> const NodeAccesses& {
  const auto key = std::pair{&actual, direction};
  if (const auto it = actual_cache_.find(key); it != actual_cache_.end()) {
    return it->second;
  }
  auto [inserted_it, _] = actual_cache_.emplace(
      key, AccessesCollected(
               containing_symbol, DeclarationsOf(actual),
               [&](TextCollector& collector) {
                 collector.BindActual(actual, direction);
               }));
  return inserted_it->second;
}

auto SensitivityAnalyzer::AnalyzeImplicitEventList(
    const slang::ast::Statement& stmt,
    const slang::ast::Symbol& containing_symbol)
    -> const std::vector<AccessedPart>& {
  if (const auto it = statement_cache_.find(&stmt);
      it != statement_cache_.end()) {
    return it->second;
  }
  const TextContents contents = ContentsCollected(
      containing_symbol, DeclarationsOf(stmt),
      [&](TextCollector& collector) { stmt.visit(collector); });
  LoopControlCollector loops;
  stmt.visit(loops);
  const std::unordered_set<const slang::ast::Symbol*> left_out =
      loops.OnlyLoopControls();
  auto [inserted_it, _] = statement_cache_.emplace(
      &stmt, AccessesOf(contents.names, [&](const NameInText& name) {
        return IsListedImplicitly(name.use) && !left_out.contains(name.symbol);
      }));
  return inserted_it->second;
}

auto SensitivityAnalyzer::AnalyzeAccesses(
    const slang::ast::SubroutineSymbol& subroutine) -> const NodeAccesses& {
  if (const auto it = subroutine_cache_.find(&subroutine);
      it != subroutine_cache_.end()) {
    return it->second;
  }
  auto [inserted_it, _] = subroutine_cache_.emplace(
      &subroutine, AccessesOfNode(
                       subroutine, subroutine.getBody(),
                       DeclarationsOfSubroutine(subroutine)));
  return inserted_it->second;
}

auto SensitivityAnalyzer::AnalyzeProcedureText(
    const slang::ast::ProceduralBlockSymbol& proc) -> const NodeAccesses& {
  if (const auto it = procedure_text_cache_.find(&proc);
      it != procedure_text_cache_.end()) {
    return it->second;
  }
  const slang::ast::Statement& body = proc.getBody();
  auto [inserted_it, _] = procedure_text_cache_.emplace(
      &proc, AccessesOfNode(proc, body, DeclarationsOf(body)));
  return inserted_it->second;
}

auto SensitivityAnalyzer::AnalyzeProcedureClock(
    const slang::ast::ProceduralBlockSymbol& proc)
    -> const slang::ast::TimingControl* {
  if (const auto it = procedure_clock_cache_.find(&proc);
      it != procedure_clock_cache_.end()) {
    return it->second;
  }
  slang::analysis::DefaultDFA dfa(*context_, proc, false);
  dfa.run();
  const slang::analysis::AnalyzedProcedure analyzed(
      *context_, proc, nullptr, dfa);
  const auto* clock = analyzed.getInferredClock();
  procedure_clock_cache_.emplace(&proc, clock);
  return clock;
}

}  // namespace lyra::lowering::ast_to_hir
