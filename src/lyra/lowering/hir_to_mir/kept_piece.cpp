#include "lyra/lowering/hir_to_mir/kept_piece.hpp"

#include <algorithm>
#include <cstdint>
#include <map>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// When the value an expression has as of a tick can be taken, each later than
// the one before: an expression is as late as the latest of its parts.
enum class TakenWhen : std::uint8_t {
  // At any time: it reads nothing that changes.
  kAlways,
  // As the tick is handled.
  kAtTheTick,
  // As the tick's time step ends, which is when the triggered state of an
  // event is the one its sampled value names (LRM 16.5.1).
  kAsTheStepEnds,
  // Only where the operand is read: it reads something whose past value is its
  // current one, or something found only there.
  kWhereRead,
};

// What an expression names that another one around it binds: the element or
// index of a `with` clause (LRM 7.12), the identifier of a pattern (LRM 12.6),
// or the queue a `$` counts from (LRM 7.10.1).
using Binding =
    std::variant<hir::WithClauseDepth, hir::PatternId, hir::QueueLastIndex>;

// An expression as of a tick. One naming a binding from around it has a value
// only within what binds it.
struct AsOfTick {
  TakenWhen taken = TakenWhen::kAlways;
  // Whether evaluating it makes a call, other than the one asking for the
  // triggered state of an event.
  bool makes_a_call = false;
  std::vector<Binding> unbound;

  void Include(const AsOfTick& part) {
    taken = std::max(taken, part.taken);
    makes_a_call = makes_a_call || part.makes_a_call;
    for (const Binding& binding : part.unbound) {
      if (!std::ranges::contains(unbound, binding)) unbound.push_back(binding);
    }
  }

  void Bind(const Binding& binding) {
    std::erase(unbound, binding);
  }
};

// The expressions `expr` is made of, each where `expr` evaluates it.
auto PartsOf(const hir::ExpressionArenas& code, const hir::Expr& expr)
    -> std::vector<hir::ExprId> {
  std::vector<hir::ExprId> parts;
  const auto collect = [&](hir::ExprId part) { parts.push_back(part); };
  hir::ForEachOperand(
      expr.data, hir::EvaluatedOperands<decltype(collect)>{
                     .trees = code.Trees(), .visit = &collect});
  return parts;
}

auto IsTriggeredState(const hir::Expr& expr) -> bool {
  const auto* call = std::get_if<hir::CallExpr>(&expr.data);
  const auto* method = call == nullptr
                           ? nullptr
                           : std::get_if<hir::BuiltinMethodRef>(&call->callee);
  return method != nullptr && method->method == support::BuiltinFn::kTriggered;
}

// Each expression of an operand as of a tick, classified once.
class OperandClassifier {
 public:
  explicit OperandClassifier(const hir::ExpressionArenas& code) : code_(&code) {
  }

  [[nodiscard]] auto Of(hir::ExprId id) -> const AsOfTick& {
    if (const auto found = known_.find(id); found != known_.end()) {
      return found->second;
    }
    return known_.emplace(id, Classify(code_->exprs.Get(id))).first->second;
  }

 private:
  // An expression that is no more than what it is made of.
  [[nodiscard]] auto OfParts(const hir::Expr& expr) -> AsOfTick {
    AsOfTick whole;
    for (const hir::ExprId part : PartsOf(*code_, expr)) {
      whole.Include(Of(part));
    }
    return whole;
  }

  // An expression whose value may follow what none of its parts names, as a
  // function's may, so it is no earlier than the tick.
  [[nodiscard]] auto OfCallOver(const hir::Expr& expr) -> AsOfTick {
    AsOfTick whole = OfParts(expr);
    whole.taken = std::max(whole.taken, TakenWhen::kAtTheTick);
    whole.makes_a_call = true;
    return whole;
  }

  // The bounds of a select count from the queue it is taken from, while its
  // own base may name one from further out (LRM 7.10.1).
  [[nodiscard]] auto OfSelect(const hir::Expr& expr, hir::ExprId base)
      -> AsOfTick {
    AsOfTick whole;
    for (const hir::ExprId part : PartsOf(*code_, expr)) {
      if (part != base) whole.Include(Of(part));
    }
    whole.Bind(hir::QueueLastIndex{});
    whole.Include(Of(base));
    return whole;
  }

  void BindPattern(hir::PatternId id, AsOfTick& whole) const {
    std::visit(
        Overloaded{
            [](const hir::WildcardPattern&) {},
            [](const hir::ConstantPattern&) {},
            [&](const hir::VariablePattern&) { whole.Bind(id); },
            [&](const hir::TaggedPattern& tagged) {
              if (tagged.value_pattern.has_value()) {
                BindPattern(*tagged.value_pattern, whole);
              }
            },
            [&](const hir::StructurePattern& structure) {
              for (const auto& field : structure.field_patterns) {
                BindPattern(field.second, whole);
              }
            }},
        code_->patterns.Get(id).data);
  }

  [[nodiscard]] auto OfConditional(
      const hir::Expr& expr, const hir::ConditionalExpr& conditional)
      -> AsOfTick {
    AsOfTick whole = OfParts(expr);
    for (const hir::ConditionClause& clause : conditional.conditions) {
      if (clause.pattern.has_value()) BindPattern(*clause.pattern, whole);
    }
    return whole;
  }

  [[nodiscard]] auto OfCall(const hir::Expr& expr, const hir::CallExpr& call)
      -> AsOfTick {
    return std::visit(
        Overloaded{
            // The value of an earlier tick, whose step is over.
            [&](const hir::PastValueRef&) {
              AsOfTick past = Of(SampledOperandOf(expr));
              if (past.taken == TakenWhen::kAsTheStepEnds) {
                past.taken = TakenWhen::kAtTheTick;
              }
              return past;
            },
            [&](const hir::ValueChangeRef&) {
              return Of(SampledOperandOf(expr));
            },
            [&](const hir::BuiltinMethodRef&) {
              if (!IsTriggeredState(expr)) return OfCallOver(expr);
              AsOfTick state = OfParts(expr);
              state.taken = std::max(state.taken, TakenWhen::kAsTheStepEnds);
              return state;
            },
            [&](const hir::ArrayIteratorMethodRef& method) {
              AsOfTick whole = OfParts(expr);
              if (method.with_clause.has_value()) {
                whole.Bind(method.with_clause->depth);
              }
              return whole;
            },
            [&](const hir::EnumMethodRef&) { return OfParts(expr); },
            [&](const hir::SystemSubroutineRef&) { return OfCallOver(expr); },
            [&](const hir::StructuralSubroutineRef&) {
              return OfCallOver(expr);
            },
            [&](const hir::MethodCallRef&) { return OfCallOver(expr); },
            [&](const hir::StaticMethodCallRef&) { return OfCallOver(expr); },
            [&](const hir::ResolvedMethodCallRef&) { return OfCallOver(expr); },
            [&](const hir::ForeignImportRef&) { return OfCallOver(expr); },
            [&](const hir::NamespaceSubroutineRef&) {
              return OfCallOver(expr);
            },
            [&](const hir::PublishedScopeMethodRef&) {
              return OfCallOver(expr);
            }},
        call.callee);
  }

  [[nodiscard]] static auto OfPrimary(const hir::Primary& p) -> AsOfTick {
    const auto taken = [](TakenWhen when) {
      return AsOfTick{.taken = when, .makes_a_call = false, .unbound = {}};
    };
    // What an evaluation binds changes only with what it is bound to, which
    // the binding expression reads.
    const auto bound_around = [](const Binding& binding) {
      return AsOfTick{
          .taken = TakenWhen::kAlways,
          .makes_a_call = false,
          .unbound = {binding}};
    };
    return std::visit(
        Overloaded{
            [&](const hir::IntegerLiteral&) {
              return taken(TakenWhen::kAlways);
            },
            [&](const hir::StringLiteral&) {
              return taken(TakenWhen::kAlways);
            },
            [&](const hir::RealLiteral&) { return taken(TakenWhen::kAlways); },
            [&](const hir::NullLiteral&) { return taken(TakenWhen::kAlways); },
            [&](const hir::RoutedObjectRef&) {
              return taken(TakenWhen::kAlways);
            },
            [&](const hir::ScopeArgumentRef&) {
              return taken(TakenWhen::kAlways);
            },
            [&](const hir::QueueLastIndex& last) { return bound_around(last); },
            [&](const hir::IterationBindingRef& item) {
              return bound_around(item.clause);
            },
            [&](const hir::PatternVarRef& var) {
              return bound_around(var.pattern);
            },
            // A variable a body declares is automatic, a static one being
            // the scope's or the class's (LRM 6.21).
            [&](const hir::ProceduralVarRef&) {
              return taken(TakenWhen::kWhereRead);
            },
            [&](const hir::ThisHandle&) {
              return taken(TakenWhen::kWhereRead);
            },
            [&](const hir::RandomizedObject&) {
              return taken(TakenWhen::kWhereRead);
            },
            // A property of the object a body runs on lies in that object,
            // which no history the scope keeps reaches, so it is read where
            // the operand is, as one reached through `this` is.
            [&](const hir::ClassPropertyRef&) {
              return taken(TakenWhen::kWhereRead);
            },
            [&](const hir::StaticPropertyRef&) {
              return taken(TakenWhen::kAtTheTick);
            },
            [&](const hir::RoutedValueRef&) {
              return taken(TakenWhen::kAtTheTick);
            },
            [&](const hir::RoutedViewPlaceRef&) {
              return taken(TakenWhen::kAtTheTick);
            },
            [&](const hir::NamespaceValueRef&) {
              return taken(TakenWhen::kAtTheTick);
            },
            // The construct that evaluates it reads it, there.
            [&](const hir::OpaqueValueRef&) {
              return taken(TakenWhen::kWhereRead);
            }},
        p);
  }

  [[nodiscard]] auto Classify(const hir::Expr& expr) -> AsOfTick {
    const diag::FailureContext at(expr.span);
    const AsOfTick always;
    const AsOfTick where_read{
        .taken = TakenWhen::kWhereRead, .makes_a_call = false, .unbound = {}};
    return std::visit(
        Overloaded{
            [&](const hir::PrimaryExpr& p) { return OfPrimary(p.data); },
            [&](const hir::CallExpr& call) { return OfCall(expr, call); },
            // The sampled value of a constant cast, past ones included, is
            // its argument's current value (LRM 16.5.1).
            [&](const hir::ConversionExpr& conversion) {
              return IsConstCast(conversion.kind) ? where_read : OfParts(expr);
            },
            [&](const hir::ConstantExpr&) { return always; },
            [&](const hir::ElaborationConstantExpr&) { return always; },
            [&](const hir::ResolvedValueExpr&) { return always; },
            // The callee evaluates it, as part of the call.
            [&](const hir::CalleeDefaultExpr&) { return always; },
            [&](const hir::ElementSelectExpr& select) {
              return OfSelect(expr, select.base_value);
            },
            [&](const hir::RangeSelectExpr& select) {
              return OfSelect(expr, select.base_value);
            },
            [&](const hir::ConditionalExpr& conditional) {
              return OfConditional(expr, conditional);
            },
            // Which instance a virtual interface names is known where the
            // operand is read (LRM 25.9).
            [&](const hir::InterfaceMemberAccessExpr&) { return where_read; },
            [&](const hir::UnaryExpr&) { return OfParts(expr); },
            [&](const hir::BinaryExpr&) { return OfParts(expr); },
            [&](const hir::ValueRangeExpr&) { return OfParts(expr); },
            [&](const hir::InsideExpr&) { return OfParts(expr); },
            [&](const hir::MemberAccessExpr&) { return OfParts(expr); },
            [&](const hir::ClassPropertyAccessExpr&) { return OfParts(expr); },
            [&](const hir::StaticMemberAccessExpr&) { return OfParts(expr); },
            [&](const hir::InterfaceInstanceAccessExpr&) {
              return OfParts(expr);
            },
            [&](const hir::ConcatExpr&) { return OfParts(expr); },
            [&](const hir::StreamingConcatExpr&) { return OfParts(expr); },
            [&](const hir::ReplicationExpr&) { return OfParts(expr); },
            [&](const hir::AssignmentPatternExpr&) { return OfParts(expr); },
            [&](const hir::AssignmentPatternReplicationExpr&) {
              return OfParts(expr);
            },
            [&](const hir::AssignmentPatternKeyedExpr&) {
              return OfParts(expr);
            },
            [&](const hir::AssociativeAssignmentPatternExpr&) {
              return OfParts(expr);
            },
            [&](const hir::TaggedUnionExpr&) { return OfParts(expr); },
            [&](const hir::CovergroupMethodCallExpr&) {
              return OfCallOver(expr);
            },
            [&](const hir::CovergroupOptionsExpr&) { return OfCallOver(expr); },
            [&](const hir::RandModeGetExpr&) { return OfCallOver(expr); },
            [&](const hir::ConstraintModeGetExpr&) { return OfCallOver(expr); },
            // What changes something, or makes something new, is done where
            // the operand is read.
            [&](const hir::AssignExpr&) { return where_read; },
            [&](const hir::IncDecExpr&) { return where_read; },
            [&](const hir::DynamicArrayNewExpr&) { return where_read; },
            [&](const hir::ClassNewExpr&) { return where_read; },
            [&](const hir::CopyClassExpr&) { return where_read; },
            [&](const hir::DynamicCastExpr&) { return where_read; },
            [&](const hir::CovergroupNewExpr&) { return where_read; },
            [&](const hir::RandomizeExpr&) { return where_read; },
            [&](const hir::RandModeSetExpr&) { return where_read; },
            [&](const hir::ConstraintModeSetExpr&) { return where_read; }},
        expr.data);
  }

  const hir::ExpressionArenas* code_;
  std::map<hir::ExprId, AsOfTick> known_;
};

// What a walk keeps the pieces of an operand for: the ticks that happen, or
// only the default sampled values a read before them is evaluated from.
enum class Keeping : std::uint8_t { kTicks, kDefaults };

// Gathers the pieces an operand is read from.
class PieceWalk {
 public:
  PieceWalk(
      const hir::ScopeClassRegistry& scope_classes,
      const hir::ExpressionArenas& code, Keeping keeping)
      : scope_classes_(&scope_classes),
        code_(&code),
        keeping_(keeping),
        classified_(code) {
  }

  // Keeps what a read of `id` as of a tick takes from the history: the whole
  // of it where it has a value of its own that a tick can take, and otherwise
  // what its parts take, since the read evaluates it from them.
  void Read(hir::ExprId id) {
    const hir::Expr& expr = code_->exprs.Get(id);
    const diag::FailureContext at(expr.span);
    switch (classified_.Of(id).taken) {
      case TakenWhen::kAlways:
        return;
      case TakenWhen::kAtTheTick:
        if (StandsAlone(id)) {
          KeepValue(id, expr, RecordedWhen::kAtTheTick);
          return;
        }
        break;
      case TakenWhen::kAsTheStepEnds:
        if (StandsAlone(id)) {
          KeepValue(id, expr, RecordedWhen::kAsTheStepEnds);
          return;
        }
        break;
      case TakenWhen::kWhereRead:
        break;
    }
    ReadFromParts(id, expr);
  }

  [[nodiscard]] auto Kept() && -> std::vector<KeptPiece> {
    return std::move(kept_);
  }

 private:
  // A member of every instance is one history whatever names it, so an operand
  // naming the member twice keeps it once.
  void Keep(KeptPiece piece) {
    const bool is_kept =
        std::holds_alternative<MemberOfEveryScope>(piece.kept_as)
            ? std::ranges::any_of(
                  kept_,
                  [&](const KeptPiece& other) {
                    return other.kept_as == piece.kept_as &&
                           other.through == piece.through;
                  })
            : std::ranges::contains(kept_, piece);
    if (!is_kept) kept_.push_back(std::move(piece));
  }

  // Whether `id` has a value of its own, as what records a history evaluates
  // it: a range of values is only a bound of the membership or the case item
  // it stands in.
  [[nodiscard]] auto StandsAlone(hir::ExprId id) -> bool {
    return !std::holds_alternative<hir::ValueRangeExpr>(
               code_->exprs.Get(id).data) &&
           classified_.Of(id).unbound.empty();
  }

  // Keeps the value of `id`, recorded `when` a tick settles it. A value a call
  // makes is followed by the defaults of what it is made of, and among those
  // defaults no call has a value.
  void KeepValue(hir::ExprId id, const hir::Expr& expr, RecordedWhen when) {
    const bool makes_a_call = classified_.Of(id).makes_a_call;
    switch (keeping_) {
      case Keeping::kDefaults:
        if (makes_a_call) {
          ReadFromParts(id, expr);
          return;
        }
        Keep(
            KeptPiece{
                .piece = id,
                .through = {},
                .kept_as = KeptAsValue{
                    .recorded = RecordedWhen::kNever, .makes_a_call = false}});
        return;
      case Keeping::kTicks:
        Keep(
            KeptPiece{
                .piece = id,
                .through = {},
                .kept_as = KeptAsValue{
                    .recorded = when, .makes_a_call = makes_a_call}});
        if (!makes_a_call) return;
        PieceWalk defaults(*scope_classes_, *code_, Keeping::kDefaults);
        defaults.ReadFromParts(id, expr);
        for (KeptPiece& piece : std::move(defaults).Kept()) {
          Keep(std::move(piece));
        }
        return;
    }
    throw InternalError("PieceWalk::KeepValue: unknown Keeping");
  }

  void ReadFromParts(hir::ExprId id, const hir::Expr& expr) {
    if (const auto* conversion = std::get_if<hir::ConversionExpr>(&expr.data);
        conversion != nullptr && IsConstCast(conversion->kind)) {
      return;
    }
    if (SampledClockOf(expr) != nullptr) {
      ReadThroughInnerHistory(id, expr);
      return;
    }
    // A member reached through a virtual interface lies in the instance the
    // handle names where the operand is read, as the handle was at the earlier
    // tick (LRM 25.9): the history keeps that member of every instance the
    // handle can name, and the read finds it in the one the handle names,
    // which is evaluated there with its own kept parts.
    if (const auto* access =
            std::get_if<hir::InterfaceMemberAccessExpr>(&expr.data)) {
      for (const hir::PublishedMemberId member : MembersNamedBy(*access)) {
        Keep(
            KeptPiece{
                .piece = id,
                .through = {},
                .kept_as = MemberOfEveryScope{
                    .scope_class = access->scope_class, .member = member}});
      }
    }
    for (const hir::ExprId part : PartsOf(*code_, expr)) Read(part);
  }

  // The members of an instance `access` names: one, or those a modport's name
  // is put together from (LRM 25.5.4).
  [[nodiscard]] auto MembersNamedBy(
      const hir::InterfaceMemberAccessExpr& access) const
      -> std::vector<hir::PublishedMemberId> {
    return std::visit(
        Overloaded{
            [](hir::PublishedMemberId member) { return std::vector{member}; },
            [&](hir::PublishedViewNameId name) {
              return hir::WatchedMembers(
                  scope_classes_->Signature(access.scope_class).ViewName(name));
            }},
        access.component);
  }

  // A sampled value function inside the operand reads what its own history
  // kept, so what this one keeps of each of those pieces is that history's
  // reading of it at each of this one's ticks; a value change function reads
  // its pieces as of the current step too, which this one keeps as they are.
  void ReadThroughInnerHistory(hir::ExprId inner, const hir::Expr& expr) {
    const bool reads_the_current_step =
        std::holds_alternative<hir::ValueChangeRef>(
            std::get<hir::CallExpr>(expr.data).callee);
    PieceWalk within(*scope_classes_, *code_, keeping_);
    within.Read(SampledOperandOf(expr));
    for (KeptPiece& piece : std::move(within).Kept()) {
      if (reads_the_current_step) Keep(piece);
      piece.through.insert(piece.through.begin(), inner);
      Keep(std::move(piece));
    }
  }

  const hir::ScopeClassRegistry* scope_classes_;
  const hir::ExpressionArenas* code_;
  Keeping keeping_;
  OperandClassifier classified_;
  std::vector<KeptPiece> kept_;
};

auto IsMadeByACall(const KeptPiece& kept) -> bool {
  const auto* value = std::get_if<KeptAsValue>(&kept.kept_as);
  return value != nullptr && value->makes_a_call;
}

}  // namespace

auto IsConstCast(hir::ConversionKind kind) -> bool {
  switch (kind) {
    case hir::ConversionKind::kConstCast:
      return true;
    case hir::ConversionKind::kImplicit:
    case hir::ConversionKind::kPropagated:
    case hir::ConversionKind::kStreamingConcat:
    case hir::ConversionKind::kExplicit:
    case hir::ConversionKind::kBitstreamCast:
    case hir::ConversionKind::kCondition:
      return false;
  }
  throw InternalError("IsConstCast: unknown hir::ConversionKind");
}

auto ProceduralVarRead(const hir::Expr& expr)
    -> std::optional<hir::ProceduralVarId> {
  const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data);
  const auto* var = primary == nullptr
                        ? nullptr
                        : std::get_if<hir::ProceduralVarRef>(&primary->data);
  if (var == nullptr) return std::nullopt;
  return var->var;
}

auto KeptPieces(
    const hir::ScopeClassRegistry& scope_classes,
    const hir::ExpressionArenas& code, hir::ExprId call)
    -> std::vector<KeptPiece> {
  const hir::Expr& expr = code.exprs.Get(call);
  const diag::FailureContext at(expr.span);
  const hir::ExprId operand = SampledOperandOf(expr);
  PieceWalk walk(scope_classes, code, Keeping::kTicks);
  walk.Read(operand);
  std::vector<KeptPiece> kept = std::move(walk).Kept();
  if (std::ranges::any_of(kept, IsMadeByACall)) {
    kept.push_back(
        KeptPiece{.piece = operand, .through = {}, .kept_as = KeptTick{}});
  }
  return kept;
}

auto SampledClockOf(const hir::Expr& call) -> const hir::ClockingEvent* {
  const auto* as_call = std::get_if<hir::CallExpr>(&call.data);
  if (as_call == nullptr) return nullptr;
  if (const auto* past = std::get_if<hir::PastValueRef>(&as_call->callee)) {
    return &past->clock;
  }
  if (const auto* change = std::get_if<hir::ValueChangeRef>(&as_call->callee)) {
    return &change->clock;
  }
  return nullptr;
}

auto SampledOperandOf(const hir::Expr& call) -> hir::ExprId {
  const auto* as_call = std::get_if<hir::CallExpr>(&call.data);
  if (as_call == nullptr || SampledClockOf(call) == nullptr ||
      as_call->arguments.empty() || !as_call->arguments.front().has_value()) {
    throw InternalError(
        "SampledOperandOf: a sampled value function states its operand first");
  }
  return *as_call->arguments.front();
}

auto SampledValueCalls(const base::Arena<hir::Expr, hir::ExprId>& exprs)
    -> std::vector<hir::ExprId> {
  std::vector<hir::ExprId> calls;
  for (const hir::ExprId id : exprs.Ids()) {
    if (SampledClockOf(exprs.Get(id)) != nullptr) calls.push_back(id);
  }
  return calls;
}

}  // namespace lyra::lowering::hir_to_mir
