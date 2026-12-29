#include "lyra/lowering/ast_to_hir/inferred_clocking.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include <slang/analysis/ClockInference.h>
#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Compilation.h>
#include <slang/ast/Expression.h>
#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/LiteralExpressions.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/parsing/KnownSystemName.h>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/generate_construct.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

auto ScopeBeside(const slang::ast::Symbol& declared)
    -> const slang::ast::Scope* {
  const slang::ast::Scope* scope = declared.getParentScope();
  if (scope != nullptr &&
      scope->asSymbol().kind == slang::ast::SymbolKind::ClockingBlock) {
    return scope->asSymbol().getParentScope();
  }
  return scope;
}

auto EnclosesInOneInstance(
    const slang::ast::Scope& scope, const slang::ast::Scope& within) -> bool {
  const slang::ast::Scope* around = &within;
  while (around != nullptr) {
    if (around == &scope) return true;
    if (around->asSymbol().kind == slang::ast::SymbolKind::InstanceBody) {
      return false;
    }
    around = around->asSymbol().getParentScope();
  }
  return false;
}

auto HeadOfName(
    const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written)
    -> const slang::ast::Symbol* {
  return written.path.empty() ? &found : written.path.front().symbol.get();
}

auto ReachedThrough(const slang::ast::AssertionInstanceExpression& instance)
    -> const slang::ast::HierarchicalReference* {
  return instance.hierRef.target != nullptr ? &instance.hierRef : nullptr;
}

auto ExpansionWriting(
    std::span<const ExpansionInstance> enclosing,
    const slang::ast::Symbol& head) -> const ExpansionInstance* {
  const slang::ast::Scope* binds_in = ScopeBeside(head);
  if (binds_in == nullptr) return nullptr;
  for (const ExpansionInstance& expansion : std::views::reverse(enclosing)) {
    const slang::ast::Scope* declaring =
        ScopeBeside(expansion.instance->symbol);
    if (ReachedThrough(*expansion.instance) != nullptr &&
        declaring != nullptr && EnclosesInOneInstance(*binds_in, *declaring)) {
      return &expansion;
    }
  }
  return nullptr;
}

auto ExpansionsAround(
    std::span<const ExpansionInstance> enclosing,
    const ExpansionInstance& expansion) -> std::span<const ExpansionInstance> {
  return enclosing.first(
      static_cast<std::size_t>(&expansion - enclosing.data()));
}

auto ClockingEventsOf(const slang::ast::ClockingBlockSymbol& block)
    -> std::vector<const slang::ast::SignalEventControl*> {
  // An event the front end could not bind is still the event the source wrote,
  // around an operand or a qualifier that resolves to nothing: in what stands
  // for a virtual interface's type, a name outside the interface lands nowhere
  // (LRM 25.9).
  const auto written = [](const slang::ast::TimingControl* control)
      -> const slang::ast::TimingControl* {
    const auto* unbound = control->as_if<slang::ast::InvalidTimingControl>();
    if (unbound == nullptr || unbound->child == nullptr) return control;
    return unbound->child;
  };
  const slang::ast::TimingControl& event = *written(&block.getEvent());
  if (event.kind == slang::ast::TimingControlKind::SignalEvent) {
    return {&event.as<slang::ast::SignalEventControl>()};
  }
  if (event.kind != slang::ast::TimingControlKind::EventList) {
    throw InternalError(
        "ClockingEventsOf: a clocking event is an event or a list of them "
        "(LRM 14.3)");
  }
  std::vector<const slang::ast::SignalEventControl*> events;
  for (const slang::ast::TimingControl* listed :
       event.as<slang::ast::EventListControl>().events) {
    const slang::ast::TimingControl* entry = written(listed);
    if (entry->kind != slang::ast::TimingControlKind::SignalEvent) {
      throw InternalError(
          "ClockingEventsOf: an entry of a clocking event's list is an event "
          "(LRM 9.4.2.1)");
    }
    events.push_back(&entry->as<slang::ast::SignalEventControl>());
  }
  return events;
}

auto DefaultClockingEvent(const slang::ast::Scope& scope)
    -> const slang::ast::TimingControl* {
  const slang::ast::Symbol* clocking =
      scope.getCompilation().getDefaultClocking(scope);
  if (clocking == nullptr) {
    return nullptr;
  }
  return &clocking->as<slang::ast::ClockingBlockSymbol>().getEvent();
}

namespace {

// The innermost of `enclosing` whose formal `inferred`, a call of
// `$inferred_clock` or `$inferred_disable`, is the default of (LRM 16.14.7).
// The call is bound in the declaration of that formal, which is how its
// instance is found.
auto InstanceDefaulted(
    std::span<const ExpansionInstance> enclosing,
    const slang::ast::CallExpression& inferred) -> const ExpansionInstance& {
  const slang::ast::Symbol& declaration =
      std::get<slang::ast::CallExpression::SystemCallInfo>(inferred.subroutine)
          .scope->asSymbol();
  for (const ExpansionInstance& expansion : std::views::reverse(enclosing)) {
    if (&expansion.instance->symbol == &declaration) return expansion;
  }
  throw InternalError(
      "InstanceDefaulted: an inferred clock or disable condition stood outside "
      "every instance of the declaration whose formal it defaults");
}

}  // namespace

auto ResolvedClockingEvent(
    const WalkFrame& frame, const slang::ast::TimingControl& written,
    source::Span span) -> diag::Result<ClockingEvent> {
  if (written.kind == slang::ast::TimingControlKind::EventList) {
    ClockingEvent entries;
    for (const slang::ast::TimingControl* event :
         written.as<slang::ast::EventListControl>().events) {
      auto resolved = ResolvedClockingEvent(frame, *event, span);
      if (!resolved) return resolved;
      std::ranges::copy(*resolved, std::back_inserter(entries));
    }
    return entries;
  }
  if (written.kind != slang::ast::TimingControlKind::SignalEvent) {
    throw InternalError(
        "ResolvedClockingEvent: a clocking event reached lowering that is "
        "neither an event nor a list of them");
  }
  const auto& event = written.as<slang::ast::SignalEventControl>();
  if (!slang::analysis::ClockInference::isInferredClockCall(event.expr)) {
    return ClockingEvent{ClockEntry{
        .event = &event,
        .written_within = frame.expansion_stack,
        .gate = std::nullopt}};
  }
  const ExpansionInstance* instance = &InstanceDefaulted(
      frame.expansion_stack, event.expr.as<slang::ast::CallExpression>());
  if (!instance->clock.has_value()) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedTimingControlKind,
        "this '$inferred_clock' names no clocking event, because none is in "
        "force where its sequence or property is instantiated");
  }
  return *instance->clock;
}

auto ClockInForce(
    ExprLowerer& lowerer, const WalkFrame& frame, source::Span span)
    -> diag::Result<std::optional<ClockingEvent>> {
  if (frame.assertion_clock.has_value()) {
    return frame.assertion_clock;
  }
  const slang::ast::TimingControl* written =
      lowerer.Owner().InferredProcedureClock(lowerer.ContainingSymbol());
  if (written == nullptr) written = DefaultClockingEvent(*frame.reader_scope);
  if (written == nullptr) return std::nullopt;
  auto clock = ResolvedClockingEvent(frame, *written, span);
  if (!clock) return std::unexpected(std::move(clock.error()));
  return *std::move(clock);
}

namespace {

// The path of a name written with none.
const slang::ast::HierarchicalReference kNoPath;

// A hierarchical name, and the sequence and property instances around where it
// was written, which its selects are read within.
struct WrittenPath {
  const slang::ast::HierarchicalReference* name;
  std::span<const ExpansionInstance> within;
};

// The paths a name takes to what it finds, innermost first: the one it writes,
// then those by which each declaration whose body wrote it was reached.
using WrittenPaths = std::vector<WrittenPath>;

void AppendPathsOf(
    std::span<const ExpansionInstance> within, const slang::ast::Symbol& found,
    const slang::ast::HierarchicalReference& written, WrittenPaths& paths) {
  paths.push_back(WrittenPath{.name = &written, .within = within});
  const ExpansionInstance* expansion =
      ExpansionWriting(within, *HeadOfName(found, written));
  if (expansion == nullptr) return;
  AppendPathsOf(
      ExpansionsAround(within, *expansion), expansion->instance->symbol,
      *ReachedThrough(*expansion->instance), paths);
}

// The paths of every name in an expression, in the order it holds them.
class PathsOfNames : public slang::ast::ASTVisitor<
                         PathsOfNames, slang::ast::VisitFlags::Expressions> {
 public:
  explicit PathsOfNames(std::span<const ExpansionInstance> within)
      : within_(within) {
  }

  void handle(const slang::ast::NamedValueExpression& name) {
    AppendPathsOf(within_, name.symbol, kNoPath, paths_);
  }
  void handle(const slang::ast::HierarchicalValueExpression& name) {
    AppendPathsOf(within_, name.symbol, name.ref, paths_);
  }
  void handle(const slang::ast::ArbitrarySymbolExpression& name) {
    AppendPathsOf(within_, *name.symbol, name.hierRef, paths_);
  }
  void handle(const slang::ast::CallExpression& call) {
    if (const auto* const* called =
            std::get_if<const slang::ast::SubroutineSymbol*>(
                &call.subroutine)) {
      AppendPathsOf(within_, **called, call.hierRef, paths_);
    }
    visitDefault(call);
  }
  void handle(const slang::ast::AssertionInstanceExpression& instance) {
    AppendPathsOf(within_, instance.symbol, instance.hierRef, paths_);
    visitDefault(instance);
  }

  [[nodiscard]] auto Paths() const -> const WrittenPaths& {
    return paths_;
  }

 private:
  std::span<const ExpansionInstance> within_;
  WrittenPaths paths_;
};

// Whether two paths lead to one instance: the same steps to the scope holding
// what each names last, a block of a loop picked by the same expression, whose
// value may differ from one block to the next (LRM 27.4).
auto ReachOneInstance(const WrittenPath& first, const WrittenPath& second)
    -> bool {
  const auto steps = first.name->path;
  const auto others = second.name->path;
  if (steps.size() != others.size()) return false;
  for (std::size_t at = 0; at + 1 < steps.size(); ++at) {
    if (steps[at].symbol != others[at].symbol ||
        steps[at].selector != others[at].selector ||
        !IsSameExpression(
            LoopBlockSelectOf(steps[at]), first.within,
            LoopBlockSelectOf(others[at]), second.within)) {
      return false;
    }
  }
  return true;
}

auto IsSameEvent(const ClockEntry& first, const ClockEntry& second) -> bool {
  return std::visit(
      Overloaded{
          [&](const slang::ast::SignalEventControl* written,
              const slang::ast::SignalEventControl* other) {
            return written->edge == other->edge &&
                   IsSameExpression(
                       &written->expr, first.written_within, &other->expr,
                       second.written_within) &&
                   IsSameExpression(
                       written->iffCondition, first.written_within,
                       other->iffCondition, second.written_within);
          },
          [&](const ClockOfAnotherInstance& published,
              const ClockOfAnotherInstance& other) {
            if (published.block != other.block) return false;
            WrittenPaths paths;
            AppendPathsOf(
                first.written_within, *published.block, kNoPath, paths);
            WrittenPaths other_paths;
            AppendPathsOf(
                second.written_within, *other.block, kNoPath, other_paths);
            return std::ranges::equal(paths, other_paths, ReachOneInstance);
          },
          [](const auto&, const auto&) { return false; }},
      first.event, second.event);
}

auto IsSameGate(
    const std::optional<ClockGate>& first,
    const std::optional<ClockGate>& second) -> bool {
  if (!first.has_value() || !second.has_value()) {
    return first.has_value() == second.has_value();
  }
  return IsSameExpression(
      first->expression, first->written_within, second->expression,
      second->written_within);
}

auto IsSameEntry(const ClockEntry& first, const ClockEntry& second) -> bool {
  return IsSameEvent(first, second) && IsSameGate(first.gate, second.gate);
}

// A hash of the declarations and integer literals expressions hold, in the
// order they hold them, which two expressions the front end finds equivalent
// share: a property written through `this` counts as written by its name.
class HashOfWritten : public slang::ast::ASTVisitor<
                          HashOfWritten, slang::ast::VisitFlags::Expressions> {
 public:
  void Add(const slang::ast::Symbol& named) {
    base::HashField(hash_, &named);
  }

  void handle(const slang::ast::ValueExpressionBase& name) {
    Add(name.symbol);
  }
  void handle(const slang::ast::MemberAccessExpression& access) {
    if (access.getThisMemberReference() == nullptr) access.value().visit(*this);
    Add(access.member);
  }
  void handle(const slang::ast::IntegerLiteral& literal) {
    base::HashCombine(hash_, literal.getValue().hash());
  }

  [[nodiscard]] auto Value() const -> std::size_t {
    return hash_;
  }

 private:
  std::size_t hash_ = 0;
};

}  // namespace

auto IsSameExpression(
    const slang::ast::Expression* first,
    std::span<const ExpansionInstance> first_within,
    const slang::ast::Expression* second,
    std::span<const ExpansionInstance> second_within) -> bool {
  if (first == nullptr || second == nullptr) return first == second;
  if (!first->isEquivalentTo(*second)) return false;
  PathsOfNames first_names(first_within);
  first->visit(first_names);
  PathsOfNames second_names(second_within);
  second->visit(second_names);
  return std::ranges::equal(
      first_names.Paths(), second_names.Paths(), ReachOneInstance);
}

auto HashOfExpression(const slang::ast::Expression& expr) -> std::size_t {
  HashOfWritten hash;
  expr.visit(hash);
  return hash.Value();
}

auto IsSameClock(const ClockingEvent& first, const ClockingEvent& second)
    -> bool {
  const auto covers = [](const ClockingEvent& outer,
                         const ClockingEvent& inner) {
    return std::ranges::all_of(inner, [&](const ClockEntry& entry) {
      return std::ranges::any_of(outer, [&](const ClockEntry& other) {
        return IsSameEntry(other, entry);
      });
    });
  };
  return covers(first, second) && covers(second, first);
}

auto HashOfClock(const ClockingEvent& event) -> std::size_t {
  // One clock may list its entries in any order and one of them twice, so the
  // least of their hashes is the same however it was written.
  return std::ranges::min(
      event | std::views::transform([](const ClockEntry& entry) {
        HashOfWritten hash;
        std::visit(
            Overloaded{
                [&](const slang::ast::SignalEventControl* written) {
                  written->expr.visit(hash);
                  if (written->iffCondition != nullptr) {
                    written->iffCondition->visit(hash);
                  }
                },
                [&](const ClockOfAnotherInstance& published) {
                  hash.Add(*published.block);
                }},
            entry.event);
        if (entry.gate.has_value()) entry.gate->expression->visit(hash);
        return hash.Value();
      }));
}

auto IsSameExpansion(
    std::span<const ExpansionInstance> first,
    std::span<const ExpansionInstance> second) -> bool {
  return std::ranges::equal(
      first, second,
      [](const ExpansionInstance& instance, const ExpansionInstance& other) {
        if (instance.instance != other.instance ||
            instance.clock.has_value() != other.clock.has_value()) {
          return false;
        }
        return !instance.clock.has_value() ||
               IsSameClock(*instance.clock, *other.clock);
      });
}

auto DefaultDisableCondition(const slang::ast::Scope& scope)
    -> const slang::ast::Expression* {
  return scope.getCompilation().getDefaultDisable(scope);
}

auto ResolveWrittenDisable(
    const WalkFrame& frame, const slang::ast::Expression& written)
    -> const slang::ast::Expression* {
  if (written.kind != slang::ast::ExpressionKind::Call) {
    return &written;
  }
  const auto& call = written.as<slang::ast::CallExpression>();
  if (call.getKnownSystemName() !=
      slang::parsing::KnownSystemName::InferredDisable) {
    return &written;
  }
  // An instance is written in the body of the one around it, and the outermost
  // in the assertion. The front end refuses a disable condition in an instance
  // written as an actual, so none stands elsewhere.
  const std::span<const ExpansionInstance> around = ExpansionsAround(
      frame.expansion_stack, InstanceDefaulted(frame.expansion_stack, call));
  const slang::ast::Scope* standing =
      around.empty() ? frame.reader_scope
                     : ScopeBeside(around.back().instance->symbol);
  return DefaultDisableCondition(*standing);
}

}  // namespace lyra::lowering::ast_to_hir
