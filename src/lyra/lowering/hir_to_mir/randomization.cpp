#include "lyra/lowering/hir_to_mir/randomization.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <expected>
#include <format>
#include <functional>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/packed_projection.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/value_range.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

auto Unsupported(diag::SourceSpan span, std::string_view what)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "{} in a constraint is not yet supported", what);
}

// The part a name reaches, named where the constraint is stated with each
// position on the way evaluated once, as rustc lowers a `PlaceBuilder` to a
// place: storage a variable of the problem is, which the problem names by a
// reference to it (LRM 18.4), or a part that is no variable of its own -- a
// part of a value, held where the constraint is stated, or bits of a variable
// -- which a term reads as it is now (LRM 18.3).
struct VariablePlace {
  SettledPath path;
};
struct ValuePlace {
  SettledPath path;
};
using Place = std::variant<VariablePlace, ValuePlace>;

auto PathOf(const Place& place) -> const SettledPath& {
  return std::visit(
      Overloaded{
          [](const VariablePlace& p) -> const SettledPath& { return p.path; },
          [](const ValuePlace& p) -> const SettledPath& { return p.path; }},
      place);
}

// What lowering one constraint needs at hand: the body it lowers into, the
// calls it makes on the problem the frame holds, the loop variables of the
// `foreach` constraints around it, each a value fixed for one pass (LRM
// 18.5.7) rather than a variable of the problem, and what the `with` clause of
// each reduction around it binds for the element of its pass.
class ConstraintWriter {
 public:
  ConstraintWriter(
      ProcessLowerer& lowerer, const WalkFrame& frame,
      std::vector<hir::ProceduralVarId> loop_vars = {})
      : lowerer_(&lowerer), frame_(frame), loop_vars_(std::move(loop_vars)) {
  }

  // The writer for the body of a `foreach` constraint, one pass of it
  // written into `frame`'s block, its loop variables `bound`.
  [[nodiscard]] auto Within(
      const WalkFrame& frame,
      std::span<const std::optional<hir::ProceduralVarId>> bound) const
      -> ConstraintWriter {
    std::vector<hir::ProceduralVarId> loop_vars = loop_vars_;
    for (const std::optional<hir::ProceduralVarId>& var : bound) {
      if (var.has_value()) {
        loop_vars.push_back(*var);
      }
    }
    return {*lowerer_, frame, std::move(loop_vars)};
  }

  // The same writer, writing where `frame` is.
  [[nodiscard]] auto At(const WalkFrame& frame) const -> ConstraintWriter {
    ConstraintWriter out = *this;
    out.frame_ = frame;
    return out;
  }

  [[nodiscard]] auto IsLoopVar(hir::ProceduralVarId var) const -> bool {
    return std::ranges::contains(loop_vars_, var);
  }

  // What an array method's `with` clause binds for one element (LRM 7.12.4,
  // 18.5.7.2), as rustc binds a pattern by reference: the element is the
  // array's own at the index, so what the clause reaches of it is a part of
  // the array. The index is a value the pass holds, read as any other.
  struct Iteration {
    hir::WithClauseDepth clause;
    Place element;
  };
  // The same writer, `iteration` bound.
  [[nodiscard]] auto Iterating(Iteration iteration) const -> ConstraintWriter {
    ConstraintWriter out = *this;
    out.iterations_.push_back(std::move(iteration));
    return out;
  }
  // What `clause` binds where the writer is within a pass of its reduction,
  // and nothing where it reads the clause's text whole -- for the parts a soft
  // constraint or an ordering names -- outside any pass.
  [[nodiscard]] auto FindIteration(hir::WithClauseDepth clause) const
      -> const Iteration* {
    const auto found =
        std::ranges::find(iterations_, clause, &Iteration::clause);
    return found == iterations_.end() ? nullptr : &*found;
  }
  [[nodiscard]] auto IterationOf(hir::WithClauseDepth clause) const
      -> const Iteration& {
    if (const Iteration* iteration = FindIteration(clause)) {
      return *iteration;
    }
    throw InternalError(
        "ConstraintWriter: a with clause names an element no reduction "
        "around it binds -- please report this as a bug");
  }

  [[nodiscard]] auto Unit() const -> mir::CompilationUnit& {
    return lowerer_->Owner().Unit();
  }
  [[nodiscard]] auto Block() const -> mir::Builder {
    return frame_.Builder();
  }
  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return frame_;
  }
  [[nodiscard]] auto Lowerer() const -> ProcessLowerer& {
    return *lowerer_;
  }

  [[nodiscard]] auto Problem() const -> mir::ExprId {
    if (!frame_.constraint_problem.has_value()) {
      throw InternalError(
          "ConstraintWriter: a constraint is lowered where no call of "
          "randomize() holds a problem -- please report this as a bug");
    }
    return Block().ReadLocal(
        *frame_.constraint_problem, Unit().builtins.constraint_problem);
  }

  [[nodiscard]] auto Call(
      BuiltinFn fn, std::vector<mir::ExprId> arguments, mir::TypeId type) const
      -> mir::ExprId {
    return Block().Add(
        mir::MakeCallExpr(
            mir::Direct{.target = fn}, std::move(arguments), type));
  }

  // A term the problem answers, a machine integer.
  [[nodiscard]] auto Term(BuiltinFn fn, std::vector<mir::ExprId> operands) const
      -> mir::ExprId {
    operands.insert(operands.begin(), Problem());
    return Call(fn, std::move(operands), Unit().builtins.machine_int64);
  }

  void Effect(BuiltinFn fn, std::vector<mir::ExprId> operands) const {
    operands.insert(operands.begin(), Problem());
    Block().AppendStmt(
        mir::ExprStmt{
            .expr = Call(fn, std::move(operands), Unit().builtins.void_type)});
  }

  [[nodiscard]] auto Bool(bool value) const -> mir::ExprId {
    return BuildMachineBool(Unit(), Block(), value);
  }
  [[nodiscard]] auto Machine(std::int64_t value) const -> mir::ExprId {
    return mir::BuildMachineIntLiteral(Unit(), Block(), value);
  }

  // `value` held in a local of the body, so the steps after it may name it more
  // than once.
  [[nodiscard]] auto Bind(mir::TypeId type, mir::ExprId value) const
      -> mir::LocalId {
    const mir::LocalId local = frame_.bindings->DeclareAnonymous(type);
    Block().AppendStmt(mir::LocalDeclStmt{.target = local, .init = value});
    return local;
  }

  [[nodiscard]] auto ReadTerm(mir::LocalId term) const -> mir::ExprId {
    return Block().ReadLocal(term, Unit().builtins.machine_int64);
  }

  // `value` written over what the local `local`, of type `type`, holds.
  void Assign(mir::LocalId local, mir::TypeId type, mir::ExprId value) const {
    mir::Builder block = Block();
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeAssignExpr(
                    Unit().builtins, block.LocalPlace(local, type), value))});
  }

  // `value` written over the term the local `term` holds.
  void AssignTerm(mir::LocalId term, mir::ExprId value) const {
    Assign(term, Unit().builtins.machine_int64, value);
  }

 private:
  ProcessLowerer* lowerer_;
  WalkFrame frame_;
  std::vector<hir::ProceduralVarId> loop_vars_;
  std::vector<Iteration> iterations_;
};

auto HirExpr(const ConstraintWriter& w, hir::ExprId id) -> const hir::Expr& {
  return w.Lowerer().HirExprs().Get(id);
}

auto MirTypeOf(const ConstraintWriter& w, hir::ExprId id) -> mir::TypeId {
  return w.Lowerer().Owner().TranslateType(HirExpr(w, id).type);
}

auto IsIntegral(const ConstraintWriter& w, hir::ExprId id) -> bool {
  return w.Unit().types.Get(MirTypeOf(w, id)).IsIntegral();
}

auto WidthOf(const ConstraintWriter& w, hir::ExprId id) -> std::int64_t {
  return static_cast<std::int64_t>(
      w.Unit().types.Get(MirTypeOf(w, id)).Integral().bit_width);
}

auto IsSigned(const ConstraintWriter& w, hir::ExprId id) -> bool {
  return w.Unit().types.Get(MirTypeOf(w, id)).Integral().signedness ==
         mir::Signedness::kSigned;
}

// Whether a part of a value of the HIR type `type` may be a random variable of
// its own: an element of an unpacked array of any kind, or a member of an
// unpacked structure (LRM 18.4). Those are storage of their own; a union's
// member is never random, its union not being one (LRM 18.4), and bits of an
// integral value are that value's.
auto PartsMayBeRandom(const ConstraintWriter& w, hir::TypeId type) -> bool {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  return held.Is<hir::UnpackedArrayType>() ||
         held.Is<hir::DynamicArrayType>() || held.Is<hir::QueueType>() ||
         held.Is<hir::AssociativeArrayType>() ||
         held.Is<hir::UnpackedStructType>();
}

// Whether a value of the HIR type `type` is one the call may choose, or holds
// parts that may be: an integral or real value, or an aggregate whose parts
// may be random (LRM 18.4). A string, a handle, a chandle or an event never
// is; what a handle leads to is its object's members, each named through it.
auto MayHoldChosenValue(const ConstraintWriter& w, hir::TypeId type) -> bool {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  return w.Unit()
             .types.Get(w.Lowerer().Owner().TranslateType(type))
             .IsIntegral() ||
         held.IsFloating() || PartsMayBeRandom(w, type);
}

// Whether the HIR type `type` is a dynamic array or a queue whose elements are
// integral or real values, each a variable an ordering may name (LRM 18.5.9).
auto IsDynamicArrayOrQueueOfNumbers(const ConstraintWriter& w, hir::TypeId type)
    -> bool {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  const auto number = [&](hir::TypeId element) {
    return MayHoldChosenValue(w, element) && !PartsMayBeRandom(w, element);
  };
  if (const auto* array = held.As<hir::DynamicArrayType>()) {
    return number(array->element_type);
  }
  if (const auto* queue = held.As<hir::QueueType>()) {
    return number(queue->element_type);
  }
  return false;
}

// Whether anything under the expression is a variable of the problem, which
// is what makes it more than a value to evaluate where the constraint is.
auto MentionsVariable(const ConstraintWriter& w, hir::ExprId id) -> bool;

// A position a select is taken at, and whether the call may choose it: an
// integral one that reads a variable of the problem. A key that is not integral
// is a string or a handle, neither a value the call chooses (LRM 7.8, 18.4);
// any other position is held by the description, read as it is stated.
struct Position {
  hir::ExprId expr;
  bool chosen;
};

auto PositionOf(const ConstraintWriter& w, hir::ExprId expr) -> Position {
  return Position{
      .expr = expr, .chosen = IsIntegral(w, expr) && MentionsVariable(w, expr)};
}

// The positions `projection` is taken at.
auto PositionsOf(const ConstraintWriter& w, const hir::Projection& projection)
    -> std::vector<Position> {
  return std::visit(
      Overloaded{
          [&](const hir::IndexProjection& p) -> std::vector<Position> {
            return {PositionOf(w, p.index)};
          },
          [&](const hir::SubsliceProjection& p) {
            std::vector<Position> bounds;
            hir::ReachRangeBounds(
                p.bounds, [&](hir::ExprId bound, hir::OperandSlot) {
                  bounds.push_back(PositionOf(w, bound));
                });
            return bounds;
          },
          [](const hir::FieldProjection&) -> std::vector<Position> {
            return {};
          },
          [](const hir::PropertyProjection&) -> std::vector<Position> {
            return {};
          }},
      projection.kind);
}

// Whether `projection` takes a part of the value it selects from -- an element,
// a member, a slice -- rather than bits of an integral value, which are bits
// of that value's term.
auto SelectsPart(const ConstraintWriter& w, const hir::Projection& projection)
    -> bool {
  return !IsIntegral(w, projection.from);
}

// Where the selects of a name begin, as rustc's `PlaceBase` is where a place
// does, each kind told apart here once: storage a variable of the problem may
// be; a value held already -- a literal, a loop variable, a `with` clause's
// index, a value the frame binds -- which the constraint reads as the call
// states it (LRM 18.3, 18.5.7); a value computed there -- a parameter's, what
// a function returns -- which is evaluated and held before a part of it is
// read, as clang materializes a temporary before a member of it is; and the
// element a `with` clause names, which is the array's own element at the
// index the clause binds (LRM 7.12.4), so a part of it is a part of the array.
struct StorageRoot {};
struct HeldValueRoot {};
struct TemporaryRoot {
  hir::ExprId expr;
};
struct IterationElementRoot {
  hir::WithClauseDepth clause;
};
using Root = std::variant<
    StorageRoot, HeldValueRoot, TemporaryRoot, IterationElementRoot>;

// The root `id` is where a name's selects begin there. An expression the frame
// binds stands for the value it was bound to.
auto RootOf(const ConstraintWriter& w, hir::ExprId id) -> Root {
  const hir::Expr& expr = HirExpr(w, id);
  if (w.Frame().Binds(id)) {
    return HeldValueRoot{};
  }
  const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data);
  if (primary == nullptr) {
    return TemporaryRoot{.expr = id};
  }
  const Root storage = StorageRoot{};
  const Root held = HeldValueRoot{};
  return std::visit(
      Overloaded{
          [&](const hir::IntegerLiteral&) { return held; },
          [&](const hir::StringLiteral&) { return held; },
          [&](const hir::RealLiteral&) { return held; },
          [&](const hir::NullLiteral&) { return held; },
          [&](const hir::ThisHandle&) { return held; },
          [&](const hir::RandomizedObject&) { return held; },
          [&](const hir::QueueLastIndex&) { return held; },
          [&](const hir::ProceduralVarRef& r) {
            return w.IsLoopVar(r.var) ? held : storage;
          },
          [&](const hir::ClassPropertyRef&) { return storage; },
          [&](const hir::StaticPropertyRef&) { return storage; },
          [&](const hir::RoutedValueRef&) { return storage; },
          [&](const hir::RoutedViewPlaceRef&) {
            return WholeRoutedTarget(
                       w.Lowerer().Owner(),
                       w.Lowerer().EnclosingScopeLowerer().HirScope(), expr)
                           .has_value()
                       ? storage
                       : held;
          },
          [&](const hir::RoutedViewValueRef&) { return held; },
          [&](const hir::RoutedObjectRef&) { return held; },
          [&](const hir::ScopeArgumentRef&) { return held; },
          [&](const hir::IterationBindingRef& r) -> Root {
            switch (r.role) {
              case hir::IterationBindingRole::kElement:
                return IterationElementRoot{.clause = r.clause};
              case hir::IterationBindingRole::kIndex:
                return held;
            }
            std::unreachable();
          },
          [&](const hir::PatternVarRef&) { return held; },
          [&](const hir::NamespaceValueRef&) { return storage; }},
      primary->data);
}

// The way to the part `name` reaches where `w` is: the place the name names,
// with its base told apart as a root, and cut short where the frame binds an
// expression on the way, since that expression stands for a value already
// evaluated and nothing under it is evaluated again. The value a static member
// is named through is evaluated before the way begins, for the error
// evaluating it may meet (LRM 18.5.12).
struct Reach {
  Root root;
  std::vector<hir::Projection> projections;
  std::optional<hir::ExprId> ignored;
};

auto ReachOf(const ConstraintWriter& w, hir::ExprId name) -> Reach {
  if (w.Frame().Binds(name)) {
    return Reach{
        .root = HeldValueRoot{}, .projections = {}, .ignored = std::nullopt};
  }
  hir::Place place = hir::PlaceOf(w.Lowerer().HirExprs(), name);
  const auto bound = std::ranges::find_if(
      place.projections,
      [&](const hir::Projection& p) { return w.Frame().Binds(p.from); });
  if (bound != place.projections.end()) {
    place.projections.erase(std::next(bound), place.projections.end());
    return Reach{
        .root = HeldValueRoot{},
        .projections = std::move(place.projections),
        .ignored = std::nullopt};
  }
  return Reach{
      .root = RootOf(w, place.base),
      .projections = std::move(place.projections),
      .ignored = place.ignored};
}

// The positions the selects of `reach` are taken at, the outermost first.
auto PositionsOf(const ConstraintWriter& w, const Reach& reach)
    -> std::vector<Position> {
  std::vector<Position> out;
  for (const hir::Projection& projection : reach.projections) {
    std::ranges::move(PositionsOf(w, projection), std::back_inserter(out));
  }
  return out;
}

// The value the selects of `name` begin from where it is computed there, which
// reaching a part of needs evaluated and held first.
auto TemporaryOf(const ConstraintWriter& w, hir::ExprId name)
    -> std::optional<hir::ExprId> {
  const Root root = ReachOf(w, name).root;
  if (const auto* temporary = std::get_if<TemporaryRoot>(&root)) {
    return temporary->expr;
  }
  return std::nullopt;
}

// What one select alone settles of whether the part lies in a variable of the
// problem: a property of an object is storage of its own, whatever handle
// reaches it; a slice is several elements (LRM 7.4.6); an element or a member
// of a value whose parts cannot be random lies in none; any other select
// leaves it to the selects further in.
enum class SelectSettles : std::uint8_t {
  kInVariable,
  kOutsideVariable,
  kNothing
};

auto SettledBy(const ConstraintWriter& w, const hir::Projection& projection)
    -> SelectSettles {
  const auto part_of_whole = [&] {
    return PartsMayBeRandom(w, HirExpr(w, projection.from).type)
               ? SelectSettles::kNothing
               : SelectSettles::kOutsideVariable;
  };
  return std::visit(
      Overloaded{
          [](const hir::PropertyProjection&) {
            return SelectSettles::kInVariable;
          },
          [](const hir::SubsliceProjection&) {
            return SelectSettles::kOutsideVariable;
          },
          [&](const hir::IndexProjection&) { return part_of_whole(); },
          [&](const hir::FieldProjection&) { return part_of_whole(); }},
      projection.kind);
}

// Whether `projections`, the outermost first, taken from `root` reach storage a
// variable of the problem is: a name, a property, or an element or a member of
// a variable whose parts are its own. Bits of an integral value are not; they
// are that value's.
auto LiesInVariable(
    const ConstraintWriter& w, const Root& root,
    std::span<const hir::Projection> projections) -> bool {
  for (const hir::Projection& projection : projections) {
    switch (SettledBy(w, projection)) {
      case SelectSettles::kInVariable:
        return true;
      case SelectSettles::kOutsideVariable:
        return false;
      case SelectSettles::kNothing:
        break;
    }
  }
  return std::visit(
      Overloaded{
          [](const StorageRoot&) { return true; },
          [](const HeldValueRoot&) { return false; },
          [](const TemporaryRoot&) { return false; },
          [&](const IterationElementRoot& r) {
            // Outside a pass the element is no one part; a reading of the
            // clause's text takes what it selects per element as a whole.
            const ConstraintWriter::Iteration* iteration =
                w.FindIteration(r.clause);
            return iteration != nullptr &&
                   std::holds_alternative<VariablePlace>(iteration->element);
          }},
      root);
}

// Whether the expression names storage a variable of the problem is.
auto NamesVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const Reach reach = ReachOf(w, id);
  return LiesInVariable(w, reach.root, reach.projections);
}

// The array `id` asks the size of, where it is `size()` of an array that is a
// variable of the problem (LRM 18.5.7.1): a size the call may choose.
auto SizedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  const auto* call = std::get_if<hir::CallExpr>(&HirExpr(w, id).data);
  if (call == nullptr) {
    return std::nullopt;
  }
  const auto* method = std::get_if<hir::BuiltinMethodRef>(&call->callee);
  if (method == nullptr || method->method != support::BuiltinFn::kSize ||
      !method->receiver.has_value() || !NamesVariable(w, *method->receiver)) {
    return std::nullopt;
  }
  return method->receiver;
}

// The method the call `id` names and the array it reduces, where it is
// `sum()`, `product()`, `and()`, `or()` or `xor()` of an array that is a
// variable of the problem, or whose `with` clause reads one (LRM 18.5.7.2): a
// value the choices of `randomize()` decide, stated element by element.
struct Reduction {
  const hir::ArrayIteratorMethodRef* method;
  hir::ExprId array;
};

auto ReducedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<Reduction> {
  const auto* call = std::get_if<hir::CallExpr>(&HirExpr(w, id).data);
  if (call == nullptr || call->arguments.empty() ||
      !call->arguments.front().has_value()) {
    return std::nullopt;
  }
  const auto* method = std::get_if<hir::ArrayIteratorMethodRef>(&call->callee);
  if (method == nullptr ||
      (!NamesVariable(w, *call->arguments.front()) &&
       !(method->with_clause.has_value() &&
         MentionsVariable(w, method->with_clause->expr)))) {
    return std::nullopt;
  }
  switch (method->method) {
    case hir::ArrayIteratorMethod::kSum:
    case hir::ArrayIteratorMethod::kProduct:
    case hir::ArrayIteratorMethod::kAnd:
    case hir::ArrayIteratorMethod::kOr:
    case hir::ArrayIteratorMethod::kXor:
      return Reduction{.method = method, .array = *call->arguments.front()};
    case hir::ArrayIteratorMethod::kSort:
    case hir::ArrayIteratorMethod::kRsort:
    case hir::ArrayIteratorMethod::kFind:
    case hir::ArrayIteratorMethod::kFindIndex:
    case hir::ArrayIteratorMethod::kFindFirst:
    case hir::ArrayIteratorMethod::kFindFirstIndex:
    case hir::ArrayIteratorMethod::kFindLast:
    case hir::ArrayIteratorMethod::kFindLastIndex:
    case hir::ArrayIteratorMethod::kMin:
    case hir::ArrayIteratorMethod::kMax:
    case hir::ArrayIteratorMethod::kUnique:
    case hir::ArrayIteratorMethod::kUniqueIndex:
    case hir::ArrayIteratorMethod::kMap:
      return std::nullopt;
  }
  std::unreachable();
}

// What a method reads of `receiver`, the string, array or object it acts on,
// that a variable of the problem may stand in. Of those a method reads
// characters, keys, a length or the object's state, none a value the call
// chooses (LRM 18.4); the size of an array the call chooses is asked by
// `size()`, which names the array (LRM 18.5.7.1). So a receiver is read only
// for how it is reached: the positions its selects are taken at, and the
// value they begin from where that is computed rather than named.
auto ReceiverReads(const ConstraintWriter& w, hir::ExprId receiver)
    -> std::vector<hir::ExprId> {
  const Reach reach = ReachOf(w, receiver);
  std::vector<hir::ExprId> reads;
  for (const Position& position : PositionsOf(w, reach)) {
    reads.push_back(position.expr);
  }
  if (const auto* temporary = std::get_if<TemporaryRoot>(&reach.root)) {
    reads.push_back(temporary->expr);
  }
  return reads;
}

// The expressions directly under `id` a variable of the problem may stand in:
// the operands of an operator, a select's subject and the positions it is
// taken at, and a call's arguments, what its method reads of the value it acts
// on, and an array method's `with` clause, which reads whatever its text names
// beside the element and the index it binds.
auto Operands(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  return std::visit(
      Overloaded{
          [](const hir::PrimaryExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::UnaryExpr& e) -> std::vector<hir::ExprId> {
            return {e.operand};
          },
          [](const hir::BinaryExpr& e) -> std::vector<hir::ExprId> {
            return {e.lhs, e.rhs};
          },
          [](const hir::ConditionalExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out;
            for (const hir::ConditionClause& clause : e.conditions) {
              out.push_back(clause.expr);
            }
            out.push_back(e.then_value);
            out.push_back(e.else_value);
            return out;
          },
          [](const hir::AssignExpr&) -> std::vector<hir::ExprId> { return {}; },
          [](const hir::IncDecExpr&) -> std::vector<hir::ExprId> { return {}; },
          [&](const hir::CallExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out;
            if (const auto* m = std::get_if<hir::MethodCallRef>(&e.callee)) {
              out = ReceiverReads(w, m->receiver);
            }
            if (const auto* m = std::get_if<hir::BuiltinMethodRef>(&e.callee);
                m != nullptr && m->receiver.has_value()) {
              out = ReceiverReads(w, *m->receiver);
            }
            for (const std::optional<hir::ExprId>& argument : e.arguments) {
              if (argument.has_value()) out.push_back(*argument);
            }
            if (const auto* m =
                    std::get_if<hir::ArrayIteratorMethodRef>(&e.callee);
                m != nullptr && m->with_clause.has_value()) {
              out.push_back(m->with_clause->expr);
            }
            return out;
          },
          [](const hir::CalleeDefaultExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ConversionExpr& e) -> std::vector<hir::ExprId> {
            return {e.operand};
          },
          [](const hir::ConstantExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ElaborationConstantExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ValueRangeExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out;
            hir::ReachValueRange(
                e, [&](hir::ExprId operand) { out.push_back(operand); });
            return out;
          },
          [](const hir::InsideExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out{e.lhs};
            out.insert(out.end(), e.items.begin(), e.items.end());
            return out;
          },
          [](const hir::ElementSelectExpr& e) -> std::vector<hir::ExprId> {
            return {e.base_value, e.index};
          },
          [](const hir::RangeSelectExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out{e.base_value};
            hir::ReachRangeBounds(
                e.bounds, [&](hir::ExprId bound, hir::OperandSlot) {
                  out.push_back(bound);
                });
            return out;
          },
          [](const hir::MemberAccessExpr& e) -> std::vector<hir::ExprId> {
            return {e.base_value};
          },
          [](const hir::ClassPropertyAccessExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::StaticMemberAccessExpr& e) -> std::vector<hir::ExprId> {
            return {e.member};
          },
          [](const hir::InterfaceMemberAccessExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::InterfaceInstanceAccessExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::ConcatExpr& e) -> std::vector<hir::ExprId> {
            return e.operands;
          },
          [](const hir::StreamingConcatExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ReplicationExpr& e) -> std::vector<hir::ExprId> {
            return {e.concat};
          },
          [](const hir::AssignmentPatternExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::AssignmentPatternReplicationExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::DynamicArrayNewExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ClassNewExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::CopyClassExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::AssociativeAssignmentPatternExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::AssignmentPatternKeyedExpr&)
              -> std::vector<hir::ExprId> { return {}; },
          [](const hir::TaggedUnionExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::DynamicCastExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::CovergroupNewExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::CovergroupMethodCallExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::CovergroupOptionsExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::RandomizeExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::RandModeSetExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::RandModeGetExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ConstraintModeSetExpr&) -> std::vector<hir::ExprId> {
            return {};
          },
          [](const hir::ConstraintModeGetExpr&) -> std::vector<hir::ExprId> {
            return {};
          }},
      expr.data);
}

auto MentionsVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  if (w.Frame().Binds(id)) {
    return false;
  }
  if ((NamesVariable(w, id) && MayHoldChosenValue(w, HirExpr(w, id).type)) ||
      SizedArray(w, id).has_value() || ReducedArray(w, id).has_value()) {
    return true;
  }
  return std::ranges::any_of(Operands(w, id), [&](hir::ExprId operand) {
    return MentionsVariable(w, operand);
  });
}

// The term of the expression `id`. One the frame binds to a value is that
// value, a constant, whatever it would otherwise name.
auto Term(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId>;

auto ReductionTerm(
    const ConstraintWriter& w, hir::ExprId id, const Reduction& reduction)
    -> diag::Result<mir::ExprId>;

// What a term of a part is made by, written where the writer it is handed is.
using PartForm =
    std::function<diag::Result<mir::ExprId>(const ConstraintWriter&)>;

// The term `form` makes where `id` can be evaluated where the constraint is,
// and the error it meets where it cannot (LRM 18.5.12).
auto EvaluatedTerm(
    const ConstraintWriter& w, hir::ExprId id, const PartForm& form)
    -> diag::Result<mir::ExprId>;

// The term `form` makes of the part the name `name` reaches, the error of
// reading through a handle on the way that names no object, and the error it
// meets where a position it is reached at cannot be evaluated (LRM 8.4,
// 18.5.12).
auto ReachedTerm(
    const ConstraintWriter& w, hir::ExprId name, const PartForm& form)
    -> diag::Result<mir::ExprId>;

// The term of a value that cannot be evaluated, `id` reading a member or
// calling a method through a handle that is null (LRM 8.4, 18.5.12), reported
// where `id` is.
auto NoObjectTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId {
  return w.At(w.Frame().WithSpan(HirExpr(w, id).span))
      .Term(BuiltinFn::kConstraintNoObject, {});
}

// The term of a value that cannot be evaluated, `id` selecting an element the
// call chooses past those the array holds (LRM 18.5.12), reported where `id`
// is.
auto NoElementTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId {
  return w.At(w.Frame().WithSpan(HirExpr(w, id).span))
      .Term(BuiltinFn::kConstraintNoElement, {});
}

// The term of the value `id` gives, which no variable stands in, evaluated
// where `w` is.
auto ValueTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  if (!IsIntegral(w, id)) {
    return Unsupported(expr.span, "a value that is not integral");
  }
  auto value = w.Lowerer().LowerExpr(expr, w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Term(
      BuiltinFn::kConstraintConstant, {w.Block().Add(*std::move(value))});
}

// A value the constraint reads that no variable stands in, evaluated where
// the constraint is.
auto ConstantTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  return EvaluatedTerm(
      w, id, [&](const ConstraintWriter& at) { return ValueTerm(at, id); });
}

// A constant term of 64 bits, signed, holding `value`, for the arithmetic a
// select does on a position.
auto NumberTerm(const ConstraintWriter& w, std::int64_t value) -> mir::ExprId {
  const mir::TypeId type = w.Unit().types.Intern(
      mir::Type{mir::IntegralType{
          .bit_width = 64,
          .signedness = mir::Signedness::kSigned,
          .state_kind = mir::IntegralStateKind::kTwoState}});
  const mir::ExprId literal = mir::BuildIntegralLiteral(
      w.Unit(), w.Block(), type,
      mir::IntegralConstant{
          .value_words = {static_cast<std::uint64_t>(value)},
          .state_words = {}});
  return w.Term(BuiltinFn::kConstraintConstant, {literal});
}

// The term holding zero in each of `width` bits.
auto ZeroTerm(const ConstraintWriter& w, std::int64_t width) -> mir::ExprId {
  return w.Term(
      BuiltinFn::kConstraintResize,
      {NumberTerm(w, 0), w.Machine(width), w.Bool(false)});
}

// The term of an expression read as a position: its value at 64 bits, signed,
// so the arithmetic of a select on it cannot wrap.
auto PositionTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto term = Term(w, id);
  if (!term) return term;
  return w.Term(
      BuiltinFn::kConstraintResize,
      {*term, w.Machine(64), w.Bool(IsSigned(w, id))});
}

// The value the storage a named variable names holds now, and, where it is an
// array whose size the program chooses, how many elements it holds now (LRM
// 7.5.2, 7.10.2.1), as a machine count.
auto ValueOf(const ConstraintWriter& w, const NamedReference& named)
    -> mir::ExprId {
  return w.Block().Read(named.Storage(w.Unit(), w.Block()));
}
auto CountOf(const ConstraintWriter& w, const NamedReference& named)
    -> mir::ExprId {
  mir::Builder block = w.Block();
  return BuildToInt64Call(
      w.Unit(), block,
      block.Add(BuildBuiltinMethodCall(
          w.Unit(), block, BuiltinFn::kSize, named.Storage(w.Unit(), block), {},
          w.Unit().builtins.int_type)));
}

// The storage `at` names, bound to a reference at the type it holds, as a
// `ref` formal of that type takes one (LRM 13.5.2).
auto ReferenceBound(const ConstraintWriter& w, const AccessPath& at)
    -> NamedReference {
  const mir::TypeId value_type = PathValueType(w.Unit(), w.Block().Body(), at);
  const mir::TypeId reference_type =
      *ParamTypeOf(w.Unit(), value_type, hir::ParamDirection::kRef);
  const mir::LocalId reference = w.Bind(
      reference_type,
      AtType(
          w.Unit(), w.Block(), PathReference(w.Unit(), w.Block(), at),
          reference_type));
  return NamedReference{
      .local = reference, .reference_type = reference_type, .type = value_type};
}

// Whether `id` is a slice of an unpacked array, which is several elements
// rather than storage of its own (LRM 7.4.6), so that no reference names it.
auto IsArraySlice(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const auto* select = std::get_if<hir::RangeSelectExpr>(&HirExpr(w, id).data);
  return select != nullptr && !IsIntegral(w, select->base_value);
}

// The path `whole` names, `step` taken further, settled where `w` is.
auto Descended(
    const ConstraintWriter& w, const SettledPath& whole, DescentStep step)
    -> SettledPath {
  return SettledForRead(
      w.Unit(), w.Frame(),
      DescendInto(NamedIn(w.Unit(), whole, w.Block()), std::move(step)));
}

// The path `projections`, the outermost first, reach from the part `from`
// names, each position on the way evaluated where `w` is.
auto PathAlong(
    const ConstraintWriter& w, const SettledPath& from,
    std::span<const hir::Projection> projections) -> diag::Result<SettledPath> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  SettledPath at = from;
  for (const hir::Projection& projection : std::views::reverse(projections)) {
    const hir::Expr& select = HirExpr(w, projection.select);
    auto step = std::visit(
        Overloaded{
            [&](const hir::IndexProjection&) {
              return LowerSelectStep(
                  w.Lowerer(), w.Frame(),
                  std::get<hir::ElementSelectExpr>(select.data),
                  MirTypeOf(w, projection.select));
            },
            [&](const hir::SubsliceProjection&) {
              return LowerSelectStep(
                  w.Lowerer(), w.Frame(),
                  std::get<hir::RangeSelectExpr>(select.data),
                  MirTypeOf(w, projection.select));
            },
            [&](const hir::FieldProjection& p) -> diag::Result<DescentStep> {
              return MemberStep(
                  unit_lowerer, w.Block(),
                  unit_lowerer.Hir().types.Get(
                      HirExpr(w, projection.from).type),
                  p.field, MirTypeOf(w, projection.select));
            },
            [&](const hir::PropertyProjection&) -> diag::Result<DescentStep> {
              return Unsupported(
                  select.span,
                  "a property of the object an array method's element leads "
                  "to");
            }},
        projection.kind);
    if (!step) return std::unexpected(std::move(step.error()));
    at = Descended(w, at, *std::move(step));
  }
  return at;
}

// The place the name `name` reaches, where the value its selects begin from is
// named or held already: the one way a constraint's operand becomes a place. A
// name a `with` clause's element begins is reached from the element's place,
// and every other from its own text.
auto PlaceOf(const ConstraintWriter& w, hir::ExprId name)
    -> diag::Result<Place> {
  const Reach reach = ReachOf(w, name);
  const auto from_text = [&]() -> diag::Result<SettledPath> {
    auto path = w.Lowerer().LowerLhsExpr(HirExpr(w, name), w.Frame());
    if (!path) return std::unexpected(std::move(path.error()));
    return SettledForRead(w.Unit(), w.Frame(), *std::move(path));
  };
  auto settled = std::visit(
      Overloaded{
          [&](const StorageRoot&) { return from_text(); },
          [&](const HeldValueRoot&) { return from_text(); },
          [](const TemporaryRoot&) -> diag::Result<SettledPath> {
            throw InternalError(
                "PlaceOf: a part of a computed value is named before the "
                "value is held -- please report this as a bug");
          },
          [&](const IterationElementRoot& r) {
            return PathAlong(
                w, PathOf(w.IterationOf(r.clause).element), reach.projections);
          }},
      reach.root);
  if (!settled) return std::unexpected(std::move(settled.error()));
  if (LiesInVariable(w, reach.root, reach.projections)) {
    return VariablePlace{.path = *std::move(settled)};
  }
  return ValuePlace{.path = *std::move(settled)};
}

// The place of the variable of the problem `name` names.
auto VariablePlaceOf(const ConstraintWriter& w, hir::ExprId name)
    -> diag::Result<VariablePlace> {
  auto place = PlaceOf(w, name);
  if (!place) return std::unexpected(std::move(place.error()));
  if (const auto* variable = std::get_if<VariablePlace>(&*place)) {
    return *variable;
  }
  throw InternalError(
      "VariablePlaceOf: the name names no variable of the problem -- please "
      "report this as a bug");
}

// The place `array`'s element at `index`, a value of the array's index type
// named in `w`'s block, settled there: a part of the same kind as the array,
// since each element of an array that is a variable is a variable of its own
// (LRM 18.4).
auto ElementPlace(
    const ConstraintWriter& w, const Place& array, hir::TypeId array_type,
    mir::ExprId index, mir::TypeId element_type) -> Place {
  const auto element = [&](const SettledPath& path) {
    return Descended(
        w, path,
        ElementStep(
            w.Lowerer().Owner(), w.Block(), array_type, index, element_type));
  };
  return std::visit(
      Overloaded{
          [&](const VariablePlace& p) -> Place {
            return VariablePlace{.path = element(p.path)};
          },
          [&](const ValuePlace& p) -> Place {
            return ValuePlace{.path = element(p.path)};
          }},
      array);
}

// A reference to the storage of the variable `place` names.
auto ReferenceTo(const ConstraintWriter& w, const VariablePlace& place)
    -> NamedReference {
  return ReferenceBound(w, NamedIn(w.Unit(), place.path, w.Block()));
}

// The term of the singular value `place` holds: a variable of the problem,
// through a reference to its storage, with the value it holds now, or a value
// no variable is, read where the constraint is stated.
auto PlaceTerm(const ConstraintWriter& w, const Place& place) -> mir::ExprId {
  return std::visit(
      Overloaded{
          [&](const VariablePlace& p) {
            const NamedReference named = ReferenceTo(w, p);
            return w.Term(
                BuiltinFn::kConstraintVariable,
                {named.Reference(w.Block()), ValueOf(w, named)});
          },
          [&](const ValuePlace& p) {
            mir::Builder block = w.Block();
            return w.Term(
                BuiltinFn::kConstraintConstant,
                {PathValue(w.Unit(), block, NamedIn(w.Unit(), p.path, block))});
          }},
      place);
}

// The variable the source declares that the part `at` reaches lies in (LRM
// 18.4): a property or a variable, or a member of a structure one is, reached
// by the steps that name storage of its own.
auto DeclaredVariableOf(const AccessPath& at) -> AccessPath {
  AccessPath declared{.owner = at.owner, .descent = {}};
  for (const DescentStep& step : at.descent) {
    if (!std::holds_alternative<StepToComponent>(step.to)) {
      break;
    }
    declared.descent.Append(step);
  }
  return declared;
}

// The variables the part `at`, of the HIR type `type`, stands for: itself, or,
// where it is an unpacked structure, each member at any depth, each a
// variable of its own (LRM 18.4), as a call naming a structure without a
// member names every member (LRM 18.8).
auto VariablesNamed(
    const ConstraintWriter& w, const AccessPath& at, hir::TypeId type)
    -> std::vector<AccessPath> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::Type& held = unit_lowerer.Hir().types.Get(type);
  const auto* declared = held.As<hir::UnpackedStructType>();
  if (declared == nullptr) {
    return {at};
  }
  const hir::UnpackedStructDefinition& structure =
      unit_lowerer.Hir().DefinitionOf(*declared);
  std::vector<AccessPath> out;
  for (std::uint32_t i = 0; i < structure.fields.size(); ++i) {
    const hir::TypeId member = structure.fields[i].type;
    AccessPath deeper = at;
    deeper.descent.Append(MemberStep(
        unit_lowerer, w.Block(), held, base::ComponentIndex{.value = i},
        unit_lowerer.TranslateType(member)));
    std::ranges::move(
        VariablesNamed(w, deeper, member), std::back_inserter(out));
  }
  return out;
}

// What `rand_mode()` names (LRM 18.8): the random variable the class declares
// as a reference, and the positions of the part the call names within it,
// none for the whole and an element's at any depth, as machine numbers. A
// mode is kept for the variable and those positions, which an element keeps
// when an array holding it moves.
struct NamedModeVariable {
  mir::ExprId declared;
  mir::ExprId positions;
};

// Each random variable `id` names (LRM 18.8).
auto NameModeVariables(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<std::vector<NamedModeVariable>> {
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  auto place = PlaceOf(w, id);
  if (!place) return std::unexpected(std::move(place.error()));
  const SettledPath& settled = PathOf(*place);
  const auto bind = [&](const AccessPath& at) {
    return ReferenceBound(w, at).Reference(block);
  };
  // The position of each element the steps past the variable's own name, at
  // any depth, which is all a mode is kept by; nothing where a step past an
  // element names a member of it, a part a mode is not yet kept for.
  const auto positions_of =
      [&](const AccessPath& at) -> std::optional<mir::ExprId> {
    const std::span<const DescentStep> past =
        at.descent.Steps().subspan(DeclaredVariableOf(at).descent.size());
    if (!std::ranges::all_of(past, [](const DescentStep& step) {
          return std::holds_alternative<StepToElement>(step.to);
        })) {
      return std::nullopt;
    }
    std::vector<mir::ExprId> positions;
    for (const DescentStep& step : past) {
      positions.push_back(BuildToInt64Call(
          unit, block, std::get<StepToElement>(step.to).position));
    }
    return mir::BuildMachineIntArray(unit, block, std::move(positions));
  };
  std::vector<NamedModeVariable> out;
  for (const AccessPath& at :
       VariablesNamed(w, NamedIn(unit, settled, block), HirExpr(w, id).type)) {
    const std::optional<mir::ExprId> positions = positions_of(at);
    if (!positions.has_value()) {
      return diag::Fail(
          HirExpr(w, id).span, diag::DiagCode::kUnsupportedExpressionForm,
          "the mode of a member of an element of an array of structures is "
          "not yet supported");
    }
    out.push_back(
        NamedModeVariable{
            .declared = bind(DeclaredVariableOf(at)), .positions = *positions});
  }
  return out;
}

// The term of the variable of the problem `id` names, reached where the
// constraint is stated.
auto VariableTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  if (!IsIntegral(w, id)) {
    return Unsupported(
        HirExpr(w, id).span, "a random variable that is not integral");
  }
  return ReachedTerm(
      w, id, [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto place = VariablePlaceOf(at, id);
        if (!place) return std::unexpected(std::move(place.error()));
        return PlaceTerm(at, *place);
      });
}

// Whether `id` names a variable of the problem, or a part of one its selects
// reach: an element, a member, or bits.
auto NamesPartOfVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const Reach reach = ReachOf(w, id);
  const std::span<const hir::Projection> projections = reach.projections;
  for (std::size_t from = 0; from <= projections.size(); ++from) {
    if (LiesInVariable(w, reach.root, projections.subspan(from))) {
      return true;
    }
  }
  return false;
}

// A select of an element of an unpacked value: the select, the value it
// selects from, and the position it is taken at.
struct PositionedElement {
  hir::ExprId select;
  hir::ExprId from;
  Position index;
};

// The select of an element of an unpacked array, or a character of a string,
// under the name `id`, at an index nothing the frame binds stands for, the one
// nearest the value the selects begin from. Which part the name reaches is
// settled by that index, which the call may choose (LRM 18.4) and the value
// may not hold (LRM 6.16, 7.4.5, 7.8.6).
auto PositionedElementOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<PositionedElement> {
  std::optional<PositionedElement> found;
  for (const hir::Projection& projection : ReachOf(w, id).projections) {
    if (const auto* p = std::get_if<hir::IndexProjection>(&projection.kind);
        p != nullptr && SelectsPart(w, projection) &&
        !w.Frame().Binds(p->index)) {
      found = PositionedElement{
          .select = projection.select,
          .from = projection.from,
          .index = PositionOf(w, p->index)};
    }
  }
  return found;
}

// `then`, written where `w` is, with the expression `expr` standing for
// `value`, a value of its type evaluated there. The binding lasts as long as
// `then` runs.
template <class Then>
auto WithBound(
    const ConstraintWriter& w, hir::ExprId expr, mir::ExprId value,
    const Then& then) {
  std::vector<BoundExpr> bound(
      w.Frame().bound_exprs.begin(), w.Frame().bound_exprs.end());
  bound.push_back(
      BoundExpr{
          .expr = expr,
          .origin =
              DeclareSynthesizedLocal(w.Lowerer().Owner(), w.Frame(), value)});
  return then(w.At(w.Frame().WithBoundExprs(bound)));
}

// `read`, written where `w` is, in the frame the index of `element`, selected
// from `array`, needs when it is read apart from its select: there a `$` is
// the last index of the queue the select is taken from (LRM 7.10.1).
template <class Read>
auto InIndexFrame(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const Read& read) -> decltype(read(w)) {
  if (!w.Lowerer()
           .Owner()
           .Hir()
           .types.Get(HirExpr(w, element.from).type)
           .Is<hir::QueueType>()) {
    return read(w);
  }
  return read(w.At(w.Frame().WithSelectedQueue(&PathOf(array))));
}

// The index `element`, selected from `array`, is selected at, read as the
// description is stated.
auto PositionReadNow(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::ExprId> {
  return InIndexFrame(
      w, element, array,
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto position =
            at.Lowerer().LowerExpr(HirExpr(at, element.index.expr), at.Frame());
        if (!position) return std::unexpected(std::move(position.error()));
        return at.Block().Add(*std::move(position));
      });
}

// What a construct states of a part, written where the writer it is handed is.
using PartStatement =
    std::function<diag::Result<void>(const ConstraintWriter&)>;

auto StatesNothing() -> PartStatement {
  return [](const ConstraintWriter&) { return diag::Result<void>{}; };
}

// The statement writing the term `form` makes over the term the local `result`
// holds.
auto Assigning(mir::LocalId result, const PartForm& form) -> PartStatement {
  return [result, &form](const ConstraintWriter& at) -> diag::Result<void> {
    auto term = form(at);
    if (!term) return std::unexpected(std::move(term.error()));
    at.AssignTerm(result, *term);
    return {};
  };
}

// `then` written where `condition`, a reduced predicate, holds, and
// `otherwise` where it does not.
auto WhereHolds(
    const ConstraintWriter& w, mir::ExprId condition, const PartStatement& then,
    const PartStatement& otherwise) -> diag::Result<void> {
  mir::Block holds;
  if (auto r = then(w.At(w.Frame().WithBlock(&holds))); !r) {
    return r;
  }
  mir::Block fails;
  if (auto r = otherwise(w.At(w.Frame().WithBlock(&fails))); !r) {
    return r;
  }
  mir::Builder block = w.Block();
  block.AppendStmt(
      mir::IfStmt{
          .condition = condition,
          .then_scope = block.AddScope(std::move(holds)),
          .else_scope = block.AddScope(std::move(fails))});
  return {};
}

// What `element` selects from `array` at `position`, a value of its index's
// type the description holds: `held`, written with the index standing for
// `position`, where the selected value holds that position, and `not_held`
// where it does not, which names no storage (LRM 7.4.5, 7.8.6, 7.8.7).
auto AtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartStatement& held,
    const PartStatement& not_held) -> diag::Result<void> {
  return WithBound(
      w, element.index.expr, position,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        mir::Builder block = at.Block();
        auto index =
            at.Lowerer().LowerExpr(HirExpr(w, element.index.expr), at.Frame());
        if (!index) return std::unexpected(std::move(index.error()));
        const mir::ExprId holds = BuildHoldsIndexExpr(
            w.Lowerer().Owner(), at.Frame(), HirExpr(w, element.from).type,
            NamedIn(at.Unit(), PathOf(array), block),
            block.Add(*std::move(index)));
        return WhereHolds(at, holds, held, not_held);
      });
}

// `state` written with the element `element` selects from `array` standing for
// what a read of it gives, as a constraint reads a part no storage holds (LRM
// 7.4.5, 7.8.6): the element is read through the array's place, at the index
// the frame holds.
auto WithElementRead(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& state) -> diag::Result<void> {
  auto index = w.Lowerer().LowerExpr(HirExpr(w, element.index.expr), w.Frame());
  if (!index) return std::unexpected(std::move(index.error()));
  mir::Builder block = w.Block();
  const Place part = ElementPlace(
      w, array, HirExpr(w, element.from).type, block.Add(*std::move(index)),
      MirTypeOf(w, element.select));
  return WithBound(
      w, element.select,
      PathValue(w.Unit(), block, NamedIn(w.Unit(), PathOf(part), block)),
      state);
}

// What is stated of the part `element` selects from `array` where the array
// holds no element at its position: `state` with the element standing for
// what a read of the select gives (LRM 7.4.5, 7.8.6) -- unless the call
// chooses the array's elements, whose values exist only for the elements it
// holds, so that what reads one past them cannot be evaluated, and `missing`
// is stated instead (LRM 18.5.12).
auto WithoutElement(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& state,
    const PartStatement& missing) -> diag::Result<void> {
  const PartStatement read = [&](const ConstraintWriter& at) {
    return WithElementRead(at, element, array, state);
  };
  return std::visit(
      Overloaded{
          [&](const VariablePlace& variable) -> diag::Result<void> {
            const mir::ExprId chosen = w.Call(
                BuiltinFn::kConstraintChoosesElementsOf,
                {w.Problem(), ReferenceTo(w, variable).Reference(w.Block())},
                w.Unit().builtins.machine_bool);
            return WhereHolds(w, chosen, missing, read);
          },
          [&](const ValuePlace&) { return read(w); }},
      array);
}

// The term `form` makes of the part reached through `element`, selected from
// `array`, at `position`, a value the description holds: of the part there
// where the selected value holds the position, and otherwise of what the
// array gives there.
auto TermAtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  const mir::LocalId result =
      w.Bind(w.Unit().builtins.machine_int64, w.Machine(0));
  const PartStatement assign = Assigning(result, form);
  const PartStatement not_held = [&](const ConstraintWriter& at) {
    return WithoutElement(
        at, element, array, assign,
        [&](const ConstraintWriter& in) -> diag::Result<void> {
          in.AssignTerm(result, NoElementTerm(in, element.select));
          return {};
        });
  };
  auto stated = AtHeldPosition(w, element, array, position, assign, not_held);
  if (!stated) return std::unexpected(std::move(stated.error()));
  return w.ReadTerm(result);
}

// What is written of a part at one position, handed the position as a value of
// the index's type.
using PositionStatement =
    std::function<diag::Result<void>(const ConstraintWriter&, mir::ExprId)>;

// The term of the index `element`, selected from `array`, is selected at,
// which a variable of the problem decides, held in a local.
auto IndexTerm(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::LocalId> {
  return InIndexFrame(
      w, element, array,
      [&](const ConstraintWriter& at) -> diag::Result<mir::LocalId> {
        auto index = Term(at, element.index.expr);
        if (!index) return std::unexpected(std::move(index.error()));
        return at.Bind(at.Unit().builtins.machine_int64, *index);
      });
}

// `chosen` written where the call chooses some bit of the index `element` is
// selected at, whose term `index_term` holds, and `held` where it chooses none,
// handed the one position the index then holds (LRM 18.4).
auto ByIndexChoice(
    const ConstraintWriter& w, const PositionedElement& element,
    mir::LocalId index_term, const PartStatement& chosen,
    const PositionStatement& held) -> diag::Result<void> {
  mir::CompilationUnit& unit = w.Unit();
  if (WidthOf(w, element.index.expr) > 64) {
    return Unsupported(
        HirExpr(w, element.index.expr).span,
        "a position wider than 64 bits a variable of the problem decides");
  }
  const PartStatement at_held_value = [&](const ConstraintWriter& in) {
    mir::Builder block = in.Block();
    const mir::ExprId held_value =
        in.Term(BuiltinFn::kConstraintHeldValue, {in.ReadTerm(index_term)});
    return held(
        in,
        block.Add(
            mir::MakeBuiltinCall(
                unit, block.Body(), BuiltinFn::kIntegralFromInt, std::nullopt,
                {held_value}, MirTypeOf(w, element.index.expr))));
  };
  return WhereHolds(
      w,
      w.Call(
          BuiltinFn::kConstraintChooses, {w.Problem(), w.ReadTerm(index_term)},
          unit.builtins.machine_bool),
      chosen, at_held_value);
}

// The loop over each index the array `settled` names, of `type`, holds, as a
// `foreach` over it visits them, each left in the local `index`, of
// `index_type`, while `body` runs.
auto EachIndexLoop(
    const ConstraintWriter& w, hir::TypeId type, const SettledPath& settled,
    mir::LocalId index, mir::TypeId index_type, mir::BlockId body)
    -> mir::Stmt {
  mir::CompilationUnit& unit = w.Unit();
  return BuildDimensionLoopStmt(
      w.Lowerer().Owner(), w.Frame(), type,
      [&](const WalkFrame& at) {
        mir::Builder named = at.Builder();
        return PathValue(unit, named, NamedIn(unit, settled, named));
      },
      [&](const WalkFrame& at) {
        return AccessPath{
            .owner = at.Builder().LocalPlace(index, index_type), .descent = {}};
      },
      body, std::nullopt);
}

// `each` written once for each position `array`, the value `element` selects
// from, holds, as a `foreach` over it visits them, with the index standing for
// the position. A position the index's type cannot hold is one the index never
// takes, and is skipped.
auto AtEachPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& each) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  const hir::TypeId base_type = HirExpr(w, element.from).type;
  const std::optional<mir::TypeId> position_type =
      IndexTypeOf(unit_lowerer, base_type);
  if (!position_type.has_value()) {
    return Unsupported(
        HirExpr(w, element.index.expr).span,
        "a position a variable of the problem decides in an array whose index "
        "is a wildcard");
  }
  const mir::TypeId index_type = MirTypeOf(w, element.index.expr);
  const mir::LocalId position = w.Bind(
      *position_type,
      block.Add(BuildDefaultValueExpr(unit, block, *position_type)));

  mir::Block pass;
  mir::Builder pass_block = block.Into(pass);
  const mir::ExprId fits = mir::BuildMachineIntComparison(
      unit, pass_block, mir::BinaryOp::kEquality,
      BuildToInt64Call(
          unit, pass_block,
          ConvertToType(
              unit, pass_block, pass_block.ReadLocal(position, *position_type),
              index_type)),
      BuildToInt64Call(
          unit, pass_block, pass_block.ReadLocal(position, *position_type)));
  mir::Block fitting;
  const ConstraintWriter in_fitting = w.At(w.Frame().WithBlock(&fitting));
  mir::Builder fitting_block = in_fitting.Block();
  if (auto r = WithBound(
          in_fitting, element.index.expr,
          ConvertToType(
              unit, fitting_block,
              fitting_block.ReadLocal(position, *position_type), index_type),
          each);
      !r) {
    return r;
  }
  pass_block.AppendIfThen(fits, std::move(fitting));

  block.AppendStmt(EachIndexLoop(
      w, base_type, PathOf(array), position, *position_type,
      block.AddScope(std::move(pass))));
  return {};
}

// What a construct states where an expression it reads cannot be evaluated,
// handed the term of the error it meets (LRM 18.5.12), written where the
// writer it is handed is.
using ErrorStatement =
    std::function<diag::Result<void>(const ConstraintWriter&, mir::ExprId)>;

// The statement writing the error it is handed over the term the local
// `result` holds.
auto AssigningError(mir::LocalId result) -> ErrorStatement {
  return
      [result](
          const ConstraintWriter& at, mir::ExprId error) -> diag::Result<void> {
        at.AssignTerm(result, error);
        return {};
      };
}

// The statement stating nothing of the error it is handed, for a construct
// whose error another construct reading the same expression meets.
auto StatesNoError() -> ErrorStatement {
  return [](const ConstraintWriter&, mir::ExprId) -> diag::Result<void> {
    return {};
  };
}

// The term of `condition` as a constraint under `guard`, where there is one:
// one that holds wherever the guard is false.
auto Guarded(
    const ConstraintWriter& w, std::optional<mir::LocalId> guard,
    mir::ExprId condition) -> mir::ExprId {
  if (!guard.has_value()) {
    return condition;
  }
  return w.Term(
      BuiltinFn::kConstraintLogicalOr,
      {w.Term(BuiltinFn::kConstraintLogicalNot, {w.ReadTerm(*guard)}),
       condition});
}

// The statement making the call fail with the error it is handed, where
// `guard`, if there is one, holds (LRM 18.5.12).
auto Failing(std::optional<mir::LocalId> guard) -> ErrorStatement {
  return
      [guard](
          const ConstraintWriter& at, mir::ExprId error) -> diag::Result<void> {
        at.Effect(BuiltinFn::kConstraintRequire, {Guarded(at, guard, error)});
        return {};
      };
}

// The expressions `id` evaluates where it stands, in the order it names them.
// What an array method's `with` clause holds is evaluated for each element in
// a body of its own (LRM 7.12), as a function's body is, and is not among
// them.
auto OperandsEvaluated(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  std::optional<hir::ExprId> per_element;
  if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* method =
            std::get_if<hir::ArrayIteratorMethodRef>(&call->callee);
        method != nullptr && method->with_clause.has_value()) {
      per_element = method->with_clause->expr;
    }
  }
  std::vector<hir::ExprId> out;
  const auto visit = [&](hir::ExprId operand) {
    if (operand != per_element) {
      out.push_back(operand);
    }
  };
  hir::ForEachOperand(
      expr.data, hir::EvaluatedOperands<decltype(visit)>{
                     .trees = w.Lowerer().HirBody().Trees(), .visit = &visit});
  return out;
}

// The handle `id` reads a property through or calls a method on, where the
// object it names may be none: `this` names the object the constraint is
// evaluated in, and the object a call of `randomize()` is made on is one (LRM
// 8.4, 18.7).
auto HandleReadThrough(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  std::optional<hir::ExprId> handle;
  if (const auto* e = std::get_if<hir::ClassPropertyAccessExpr>(&expr.data)) {
    handle = e->base_value;
  } else if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* method = std::get_if<hir::MethodCallRef>(&call->callee)) {
      handle = method->receiver;
    }
  }
  if (!handle.has_value()) {
    return std::nullopt;
  }
  const auto* primary =
      std::get_if<hir::PrimaryExpr>(&HirExpr(w, *handle).data);
  if (primary != nullptr &&
      (std::holds_alternative<hir::ThisHandle>(primary->data) ||
       std::holds_alternative<hir::RandomizedObject>(primary->data))) {
    return std::nullopt;
  }
  return handle;
}

// Whether evaluating `id` where it stands reads through a handle that may name
// no object, where the read cannot be carried out (LRM 8.4). A value the frame
// binds is evaluated already.
auto ReadsThroughHandle(const ConstraintWriter& w, hir::ExprId id) -> bool {
  if (w.Frame().Binds(id)) {
    return false;
  }
  if (HandleReadThrough(w, id).has_value()) {
    return true;
  }
  return std::ranges::any_of(
      OperandsEvaluated(w, id),
      [&](hir::ExprId operand) { return ReadsThroughHandle(w, operand); });
}

// Whether reaching the part `name` names evaluates something first: a handle
// read on the way, or a value computed where its selects begin, which is held
// before a part of it is read.
auto ReachingEvaluates(const ConstraintWriter& w, hir::ExprId name) -> bool {
  return ReadsThroughHandle(w, name) || TemporaryOf(w, name).has_value();
}

// `then` written where `id` can be evaluated as the source wrote it, and
// `cannot` where it cannot (LRM 18.5.12). Where a handle `id` reads a property
// through or calls a method on names no object, that read or call is not
// carried out (LRM 8.4), nor anything consuming what it would give. Each such
// handle is evaluated once and bound for `then`, so the handle tested is the
// one read through.
auto WhereEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then,
    const ErrorStatement& cannot) -> diag::Result<void>;

// `then` written where each of `ids` can be evaluated, and `cannot` where one
// cannot.
auto WhereEachEvaluable(
    const ConstraintWriter& w, std::span<const hir::ExprId> ids,
    const PartStatement& then, const ErrorStatement& cannot)
    -> diag::Result<void> {
  if (ids.empty()) {
    return then(w);
  }
  return WhereEvaluable(
      w, ids.front(),
      [&](const ConstraintWriter& at) {
        return WhereEachEvaluable(at, ids.subspan(1), then, cannot);
      },
      cannot);
}

// The value of `id` evaluated where `w` is; a value the frame binds is read
// from where it is held.
auto Evaluated(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, id), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Block().Add(*std::move(value));
}

// `then` written with `id` bound to its value, evaluated once where the frame
// does not bind it already.
auto WithHeld(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then)
    -> diag::Result<void> {
  if (w.Frame().Binds(id)) {
    return then(w);
  }
  auto value = Evaluated(w, id);
  if (!value) return std::unexpected(std::move(value.error()));
  return WithBound(w, id, *value, then);
}

// `then` written where the handle `handle` names an object, and `absent` where
// it names none (LRM 8.4). The handle is evaluated once and bound for `then`,
// so every read through it reaches the object tested.
auto WhereObjectIsNamed(
    const ConstraintWriter& w, hir::ExprId handle, const PartStatement& then,
    const PartStatement& absent) -> diag::Result<void> {
  return WithHeld(
      w, handle, [&](const ConstraintWriter& at) -> diag::Result<void> {
        auto held = Evaluated(at, handle);
        if (!held) return std::unexpected(std::move(held.error()));
        mir::CompilationUnit& unit = at.Unit();
        mir::Builder block = at.Block();
        const mir::ExprId is_null = ReduceToCondition(
            unit, block,
            BuildCaseEquality(
                unit, block, *held,
                block.Add(
                    mir::Expr{
                        .data = mir::NullLiteral{},
                        .type = MirTypeOf(at, handle)})));
        return WhereHolds(
            at, BuildConditionNot(unit, block, is_null), then, absent);
      });
}

// Whether `op` leaves its right operand unevaluated where its left one decides
// it (LRM 11.4.7).
auto SkipsAnOperand(hir::BinaryOp op) -> bool {
  switch (op) {
    case hir::BinaryOp::kLogicalAnd:
    case hir::BinaryOp::kLogicalOr:
    case hir::BinaryOp::kLogicalImplication:
      return true;
    case hir::BinaryOp::kAdd:
    case hir::BinaryOp::kSub:
    case hir::BinaryOp::kMul:
    case hir::BinaryOp::kDiv:
    case hir::BinaryOp::kMod:
    case hir::BinaryOp::kPower:
    case hir::BinaryOp::kBitwiseAnd:
    case hir::BinaryOp::kBitwiseOr:
    case hir::BinaryOp::kBitwiseXor:
    case hir::BinaryOp::kBitwiseXnor:
    case hir::BinaryOp::kEquality:
    case hir::BinaryOp::kInequality:
    case hir::BinaryOp::kCaseEquality:
    case hir::BinaryOp::kCaseInequality:
    case hir::BinaryOp::kWildcardEquality:
    case hir::BinaryOp::kWildcardInequality:
    case hir::BinaryOp::kGreaterEqual:
    case hir::BinaryOp::kGreaterThan:
    case hir::BinaryOp::kLessEqual:
    case hir::BinaryOp::kLessThan:
    case hir::BinaryOp::kLogicalEquivalence:
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kLogicalShiftRight:
    case hir::BinaryOp::kArithmeticShiftLeft:
    case hir::BinaryOp::kArithmeticShiftRight:
      return false;
  }
  std::unreachable();
}

// Whether `value` is known to be true, and known to be false, as a logical
// operator reads it (LRM 11.4.7): a truth that is unknown is neither.
auto KnownTrue(const ConstraintWriter& w, mir::ExprId value) -> mir::ExprId {
  return ReduceToCondition(
      w.Unit(), w.Block(), BuildTruth(w.Unit(), w.Block(), value));
}
auto KnownFalse(const ConstraintWriter& w, mir::ExprId value) -> mir::ExprId {
  return ReduceToCondition(
      w.Unit(), w.Block(),
      BuildLogicalNot(
          w.Unit(), w.Block(), BuildTruth(w.Unit(), w.Block(), value)));
}

// What the evaluation of an expression whose operands it may leave
// unevaluated has come to: the value it gives, of the expression's type, or,
// where it gives none, the term of the error it meets (LRM 18.5.12).
struct Outcome {
  mir::TypeId type;
  mir::LocalId value;
  mir::LocalId failed;
  mir::LocalId error;
};

// The outcome of evaluating `id`, held in locals of the body, before anything
// has been evaluated.
auto StartOutcome(const ConstraintWriter& w, hir::ExprId id) -> Outcome {
  mir::CompilationUnit& unit = w.Unit();
  const mir::TypeId type = MirTypeOf(w, id);
  return Outcome{
      .type = type,
      .value = w.Bind(
          type, w.Block().Add(BuildDefaultValueExpr(unit, w.Block(), type))),
      .failed = w.Bind(unit.builtins.machine_bool, w.Bool(false)),
      .error = w.Bind(unit.builtins.machine_int64, w.Machine(0))};
}

// The statement writing the error it is handed as what `outcome` meets.
auto AssigningOutcomeError(Outcome outcome) -> ErrorStatement {
  return [outcome](
             const ConstraintWriter& at,
             mir::ExprId error) -> diag::Result<void> {
    at.Assign(outcome.failed, at.Unit().builtins.machine_bool, at.Bool(true));
    at.AssignTerm(outcome.error, error);
    return {};
  };
}

// `then` written with `id` bound to the value `outcome` holds, and `cannot`
// handed its error where it meets one.
auto FinishOutcome(
    const ConstraintWriter& w, hir::ExprId id, const Outcome& outcome,
    const PartStatement& then, const ErrorStatement& cannot)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  return WhereHolds(
      w,
      ReduceToCondition(
          unit, block,
          block.ReadLocal(outcome.failed, unit.builtins.machine_bool)),
      [&](const ConstraintWriter& at) {
        return cannot(at, at.ReadTerm(outcome.error));
      },
      [&](const ConstraintWriter& at) {
        return WithBound(
            at, id, at.Block().ReadLocal(outcome.value, outcome.type), then);
      });
}

// `then` written with `id`, a `&&`, `||` or `->`, bound to the value it gives,
// and `cannot` where it gives none. An operand whose value decides the
// operation decides it whatever the other gives, an evaluation error included,
// and one that cannot be evaluated otherwise leaves it none (LRM 18.5.12,
// Figure 18-3). The right operand is evaluated only where the left does not
// decide the operation (LRM 11.4.7).
auto WhereLogicalEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const hir::BinaryExpr& e,
    const PartStatement& then, const ErrorStatement& cannot)
    -> diag::Result<void> {
  const Outcome outcome = StartOutcome(w, id);
  const ErrorStatement fail = AssigningOutcomeError(outcome);
  // What an operand that decides the operation makes it: false for `&&`, and
  // true for `||` and `->`.
  const bool decided_true = e.op != hir::BinaryOp::kLogicalAnd;
  const PartStatement give_decided =
      [&](const ConstraintWriter& at) -> diag::Result<void> {
    mir::Builder block = at.Block();
    at.Assign(
        outcome.value, outcome.type,
        block.Add(
            mir::MakeIntegralConversion(
                at.Unit(), block.Body(),
                mir::BuildBit1Literal(at.Unit(), block, decided_true),
                outcome.type)));
    return {};
  };
  // The decided value written where the value of `operand`, which the frame
  // binds, decides the operation, and `otherwise` where it does not. A false
  // operand decides `&&`, a true one `||`, and of `->` a false left operand or
  // a true right one.
  const auto by_operand =
      [&](const ConstraintWriter& at, hir::ExprId operand,
          const PartStatement& otherwise) -> diag::Result<void> {
    auto value = Evaluated(at, operand);
    if (!value) return std::unexpected(std::move(value.error()));
    const bool by_false =
        e.op == hir::BinaryOp::kLogicalAnd ||
        (e.op == hir::BinaryOp::kLogicalImplication && operand == e.lhs);
    return WhereHolds(
        at, by_false ? KnownFalse(at, *value) : KnownTrue(at, *value),
        give_decided, otherwise);
  };
  const PartStatement give_whole =
      [&](const ConstraintWriter& at) -> diag::Result<void> {
    auto whole = Evaluated(at, id);
    if (!whole) return std::unexpected(std::move(whole.error()));
    at.Assign(outcome.value, outcome.type, *whole);
    return {};
  };
  // The right operand where the left one could be evaluated and does not
  // decide the operation: the operation gives what it gives of the two, and
  // nothing where the right one cannot be evaluated.
  const PartStatement right_after_left = [&](const ConstraintWriter& at) {
    return WhereEvaluable(at, e.rhs, give_whole, fail);
  };
  // The right operand where the left one cannot be evaluated: it gives the
  // operation a value only where it decides it.
  const ErrorStatement right_alone =
      [&](const ConstraintWriter& at,
          mir::ExprId left_error) -> diag::Result<void> {
    const mir::LocalId left =
        at.Bind(at.Unit().builtins.machine_int64, left_error);
    const PartStatement left_fails = [&](const ConstraintWriter& in) {
      return fail(in, in.ReadTerm(left));
    };
    return WhereEvaluable(
        at, e.rhs,
        [&](const ConstraintWriter& in) {
          return WithHeld(in, e.rhs, [&](const ConstraintWriter& held) {
            return by_operand(held, e.rhs, left_fails);
          });
        },
        [&](const ConstraintWriter& in, mir::ExprId) {
          return left_fails(in);
        });
  };
  auto stated = WhereEvaluable(
      w, e.lhs,
      [&](const ConstraintWriter& at) {
        return WithHeld(at, e.lhs, [&](const ConstraintWriter& held) {
          return by_operand(held, e.lhs, right_after_left);
        });
      },
      right_alone);
  if (!stated) return stated;
  return FinishOutcome(w, id, outcome, then, cannot);
}

// `then` written with `id`, a `?:`, bound to the value it gives, and `cannot`
// where it gives none: where its condition is known, only the operand it
// selects is evaluated, and where the condition is unknown both are and the
// value combines them (LRM 11.4.11). A condition that cannot be evaluated, and
// is reached, leaves it no value (LRM 18.5.12).
auto WhereSelectedEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const hir::ConditionalExpr& e,
    const PartStatement& then, const ErrorStatement& cannot)
    -> diag::Result<void> {
  std::vector<hir::ExprId> conditions;
  for (const hir::ConditionClause& clause : e.conditions) {
    if (clause.pattern.has_value()) {
      return Unsupported(HirExpr(w, id).span, "a pattern-matching condition");
    }
    conditions.push_back(clause.expr);
  }
  const Outcome outcome = StartOutcome(w, id);
  const ErrorStatement fail = AssigningOutcomeError(outcome);
  // What `id` gives where it is evaluated with `operands` evaluable first.
  const auto giving = [&](std::span<const hir::ExprId> operands,
                          hir::ExprId value) -> PartStatement {
    return [&, operands, value](const ConstraintWriter& at) {
      return WhereEachEvaluable(
          at, operands,
          [&, value](const ConstraintWriter& in) -> diag::Result<void> {
            auto given = Evaluated(in, value);
            if (!given) return std::unexpected(std::move(given.error()));
            in.Assign(
                outcome.value, outcome.type,
                ConvertToType(in.Unit(), in.Block(), *given, outcome.type));
            return {};
          },
          fail);
    };
  };
  const std::array<hir::ExprId, 1> then_operand{e.then_value};
  const std::array<hir::ExprId, 1> else_operand{e.else_value};
  const std::array<hir::ExprId, 2> both_operands{e.then_value, e.else_value};
  // The selection from the `i`th condition on, each condition evaluated once
  // and only where every one before it is true. Where every one is, the first
  // operand is selected; otherwise the first that is not true is the answer,
  // and selects the second operand where it is false and combines the two
  // where it is unknown (LRM 11.4.11, 12.6.2).
  std::function<diag::Result<void>(const ConstraintWriter&, std::size_t)> from =
      [&](const ConstraintWriter& at, std::size_t i) -> diag::Result<void> {
    if (i == conditions.size()) {
      return giving(then_operand, e.then_value)(at);
    }
    const hir::ExprId condition = conditions[i];
    return WhereEvaluable(
        at, condition,
        [&, i, condition](const ConstraintWriter& in) {
          return WithHeld(
              in, condition,
              [&, i,
               condition](const ConstraintWriter& held) -> diag::Result<void> {
                auto value = Evaluated(held, condition);
                if (!value) return std::unexpected(std::move(value.error()));
                return WhereHolds(
                    held, KnownTrue(held, *value),
                    [&, i](const ConstraintWriter& next) {
                      return from(next, i + 1);
                    },
                    [&, condition](
                        const ConstraintWriter& rest) -> diag::Result<void> {
                      auto again = Evaluated(rest, condition);
                      if (!again) {
                        return std::unexpected(std::move(again.error()));
                      }
                      return WhereHolds(
                          rest, KnownFalse(rest, *again),
                          giving(else_operand, e.else_value),
                          giving(both_operands, id));
                    });
              });
        },
        fail);
  };
  if (auto stated = from(w, 0); !stated) return stated;
  return FinishOutcome(w, id, outcome, then, cannot);
}

auto WhereEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then,
    const ErrorStatement& cannot) -> diag::Result<void> {
  if (!ReadsThroughHandle(w, id)) {
    return then(w);
  }
  const hir::Expr& expr = HirExpr(w, id);
  if (const auto* e = std::get_if<hir::BinaryExpr>(&expr.data);
      e != nullptr && SkipsAnOperand(e->op)) {
    return WhereLogicalEvaluable(w, id, *e, then, cannot);
  }
  if (const auto* e = std::get_if<hir::ConditionalExpr>(&expr.data)) {
    return WhereSelectedEvaluable(w, id, *e, then, cannot);
  }
  const std::optional<hir::ExprId> handle = HandleReadThrough(w, id);
  return WhereEachEvaluable(
      w, OperandsEvaluated(w, id),
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        if (!handle.has_value()) {
          return then(at);
        }
        return WhereObjectIsNamed(
            at, *handle, then, [&](const ConstraintWriter& in) {
              return cannot(in, NoObjectTerm(in, id));
            });
      },
      cannot);
}

// Each variable of the problem the operands of `id` name or read, wanted ahead
// of the constraints `id` enters (LRM 18.5.11).
auto WantVariables(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void>;

// `then` written where each handle the name `name` is reached through names an
// object, `missing` where one names none (LRM 8.4), and `cannot` where a
// position it is selected at, or the value a static member is named through,
// cannot be evaluated (LRM 18.5.12). The way is taken from where it begins
// outward, each handle on it evaluated once and bound for what follows, and a
// part the frame binds is reached already.
auto WhereHandlesNamed(
    const ConstraintWriter& w, hir::ExprId name, const PartStatement& then,
    const PartStatement& missing, const ErrorStatement& cannot)
    -> diag::Result<void> {
  if (!ReadsThroughHandle(w, name)) {
    return then(w);
  }
  const Reach reach = ReachOf(w, name);
  const std::span<const hir::Projection> steps = reach.projections;
  // `then` written past the `taken` selects nearest where the way begins.
  std::function<diag::Result<void>(const ConstraintWriter&, std::size_t)> past =
      [&](const ConstraintWriter& at, std::size_t taken) -> diag::Result<void> {
    if (taken == steps.size()) {
      return then(at);
    }
    const hir::Projection& step = steps[steps.size() - 1 - taken];
    std::vector<hir::ExprId> positions;
    for (const Position& position : PositionsOf(w, step)) {
      positions.push_back(position.expr);
    }
    const std::optional<hir::ExprId> handle = HandleReadThrough(w, step.select);
    const PartStatement next = [&, taken](const ConstraintWriter& in) {
      return past(in, taken + 1);
    };
    return WhereEachEvaluable(
        at, positions,
        [&](const ConstraintWriter& in) {
          if (!handle.has_value()) {
            return next(in);
          }
          return WhereObjectIsNamed(in, *handle, next, missing);
        },
        cannot);
  };
  const PartStatement walk = [&](const ConstraintWriter& at) {
    return past(at, 0);
  };
  if (!reach.ignored.has_value()) {
    return walk(w);
  }
  return WhereEvaluable(w, *reach.ignored, walk, cannot);
}

// `then` written where the name `name` reaches storage, `missing` where a
// handle it is reached through names no object, so that it names no storage
// (LRM 8.4), and `cannot` where a position it is selected at, or a value it
// begins from, cannot be evaluated (LRM 18.5.12). A value the selects begin
// from that is computed rather than named is evaluated once and held for
// `then`, so every part of it `then` reads is a part of that one value. It is
// no part of what the solver solves, so, as a function's answer, it has the
// random variables it reads chosen first (LRM 18.3, 18.5.11).
auto WhereNamed(
    const ConstraintWriter& w, hir::ExprId name, const PartStatement& then,
    const PartStatement& missing, const ErrorStatement& cannot)
    -> diag::Result<void> {
  const std::optional<hir::ExprId> computed = TemporaryOf(w, name);
  if (!computed.has_value()) {
    return WhereHandlesNamed(w, name, then, missing, cannot);
  }
  return WhereEvaluable(
      w, *computed,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        if (auto r = WantVariables(at, *computed); !r) return r;
        return WithHeld(at, *computed, [&](const ConstraintWriter& held) {
          return WhereHandlesNamed(held, name, then, missing, cannot);
        });
      },
      cannot);
}

// `then` written where the name `name` can be reached up to the element
// nearest its variable whose position the call may choose or the description
// may not hold, where there is one: that element's array is reached and its
// index can be evaluated. What lies past the element depends on the position,
// and is left to `then`. A name with no such element is reached whole.
auto WhereReachable(
    const ConstraintWriter& w, hir::ExprId name, const PartStatement& then,
    const PartStatement& missing, const ErrorStatement& cannot)
    -> diag::Result<void> {
  const std::optional<PositionedElement> element = PositionedElementOf(w, name);
  if (!element.has_value()) {
    return WhereNamed(w, name, then, missing, cannot);
  }
  return WhereNamed(
      w, element->from,
      [&](const ConstraintWriter& at) {
        return WhereEvaluable(at, element->index.expr, then, cannot);
      },
      missing, cannot);
}

// The term `stating` writes over the local it is handed, read once the
// statements it writes have run.
auto TermStated(
    const ConstraintWriter& w,
    const std::function<diag::Result<void>(mir::LocalId)>& stating)
    -> diag::Result<mir::ExprId> {
  const mir::LocalId result =
      w.Bind(w.Unit().builtins.machine_int64, w.Machine(0));
  if (auto r = stating(result); !r) {
    return std::unexpected(std::move(r.error()));
  }
  return w.ReadTerm(result);
}

auto EvaluatedTerm(
    const ConstraintWriter& w, hir::ExprId id, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  if (!ReadsThroughHandle(w, id)) {
    return form(w);
  }
  return TermStated(w, [&](mir::LocalId result) {
    return WhereEvaluable(
        w, id, Assigning(result, form), AssigningError(result));
  });
}

auto ReachedTerm(
    const ConstraintWriter& w, hir::ExprId name, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  if (!ReachingEvaluates(w, name)) {
    return form(w);
  }
  const PartForm absent =
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
    return NoObjectTerm(at, name);
  };
  return TermStated(w, [&](mir::LocalId result) {
    return WhereReachable(
        w, name, Assigning(result, form), Assigning(result, absent),
        AssigningError(result));
  });
}

// Whether the description holds the term `term` at the truth `truth`, as a
// condition of the body.
auto HeldAs(const ConstraintWriter& w, mir::ExprId term, bool truth)
    -> mir::ExprId {
  return w.Call(
      BuiltinFn::kConstraintHeldAs, {w.Problem(), term, w.Bool(truth)},
      w.Unit().builtins.machine_bool);
}

// Whether the condition whose term is `condition` leaves out what it selects
// where it holds `truth`, as a condition of the body: where the description
// holds it at the other truth, or where it has no value, which selects nothing
// (LRM 11.4.11, 18.5.12).
auto Unselected(const ConstraintWriter& w, mir::ExprId condition, bool truth)
    -> mir::ExprId {
  return w.Call(
      BuiltinFn::kConstraintUnselected, {w.Problem(), condition, w.Bool(truth)},
      w.Unit().builtins.machine_bool);
}

// The term `form` makes of an operand evaluated only where `decided`, a
// condition of the body, does not hold. Where it holds, the operand before
// this one, whose term is `decider`, gives the operation its answer, which
// reads this operand no further, so this one is never evaluated and its term
// is `decider`'s (LRM 11.3.5, 11.4.11, 18.5.12).
auto TermUnlessDecided(
    const ConstraintWriter& w, mir::ExprId decided, mir::ExprId decider,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  const mir::LocalId result = w.Bind(w.Unit().builtins.machine_int64, decider);
  if (auto r = WhereHolds(w, decided, StatesNothing(), Assigning(result, form));
      !r) {
    return std::unexpected(std::move(r.error()));
  }
  return w.ReadTerm(result);
}

// The term `form` makes of the part the name `name` reaches through `element`,
// selected from `array`, whose index a variable of the problem decides,
// `width` bits wide. Where the call chooses some bit of the index, the part is
// whichever one the answer's index reaches (LRM 18.4): the term at each
// position the selected value holds, `form` written with the index standing
// for that position, chosen by the index's term, and at a position the value
// does not hold, the term `form` makes of what a read there gives (LRM 7.4.5,
// 7.8.6, 7.9.11). A member reached through a null handle there holds zero (LRM
// 8.4), and a position past the element that cannot be evaluated there is the
// error it meets (LRM 18.5.12). Where the call chooses none of the index's
// bits, the index holds one value, and the term is the one at that position.
auto ChoiceTerm(
    const ConstraintWriter& w, hir::ExprId name,
    const PositionedElement& element, const Place& array, std::int64_t width,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  mir::CompilationUnit& unit = w.Unit();
  const mir::TypeId term_type = unit.builtins.machine_int64;
  const PartForm zero =
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
    return ZeroTerm(at, width);
  };
  // The term of the part, written where the frame binds the element's index to
  // a position, or the element to what a read past the array gives.
  const PartForm reached =
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
    if (!ReadsThroughHandle(at, name)) {
      return form(at);
    }
    return TermStated(at, [&](mir::LocalId result) {
      return WhereNamed(
          at, name, Assigning(result, form), Assigning(result, zero),
          AssigningError(result));
    });
  };
  auto index_term = IndexTerm(w, element, array);
  if (!index_term) return std::unexpected(std::move(index_term.error()));
  const mir::LocalId result = w.Bind(term_type, w.Machine(0));
  auto stated = ByIndexChoice(
      w, element, *index_term,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        auto past_end = WithBound(
            at, element.select,
            BuildAbsentElementExpr(
                unit_lowerer, at.Frame(), HirExpr(at, element.from).type,
                NamedIn(unit, PathOf(array), at.Block()),
                MirTypeOf(at, element.select)),
            reached);
        if (!past_end) return std::unexpected(std::move(past_end.error()));
        const mir::LocalId so_far = at.Bind(term_type, *past_end);
        auto each = AtEachPosition(
            at, element, array,
            [&](const ConstraintWriter& in) -> diag::Result<void> {
              auto arm = reached(in);
              if (!arm) return std::unexpected(std::move(arm.error()));
              auto position = Term(in, element.index.expr);
              if (!position) {
                return std::unexpected(std::move(position.error()));
              }
              const mir::ExprId taken = in.Term(
                  BuiltinFn::kConstraintEqual,
                  {in.ReadTerm(*index_term), *position});
              in.AssignTerm(
                  so_far, in.Term(
                              BuiltinFn::kConstraintSelect,
                              {taken, *arm, in.ReadTerm(so_far)}));
              return {};
            });
        if (!each) return each;
        at.AssignTerm(result, at.ReadTerm(so_far));
        return {};
      },
      [&](const ConstraintWriter& at,
          mir::ExprId position) -> diag::Result<void> {
        auto term = TermAtHeldPosition(at, element, array, position, form);
        if (!term) return std::unexpected(std::move(term.error()));
        at.AssignTerm(result, *term);
        return {};
      });
  if (!stated) return std::unexpected(std::move(stated.error()));
  return w.ReadTerm(result);
}

// The array `array` names, of the HIR type `type`, where the call may choose
// its size: only a dynamic array's or a queue's that is a variable of the
// problem (LRM 18.4, 18.5.7.1).
auto SizeChosenIn(
    const ConstraintWriter& w, const Place& array, hir::TypeId type)
    -> const VariablePlace* {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  if (!held.Is<hir::DynamicArrayType>() && !held.Is<hir::QueueType>()) {
    return nullptr;
  }
  return std::get_if<VariablePlace>(&array);
}

// `held` written where the size of the array `array`, of the HIR type `type`,
// is settled, and `waits` where the call still chooses it: a size is settled
// before any constraint over the elements is solved (LRM 18.5.7.1), and
// whether the call chooses it is known only as the call runs. An array whose
// size the call cannot choose holds it.
auto WhereSizeIsSettled(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    const PartStatement& waits, const PartStatement& held)
    -> diag::Result<void> {
  const VariablePlace* chosen = SizeChosenIn(w, array, type);
  if (chosen == nullptr) {
    return held(w);
  }
  const mir::ExprId open = w.Call(
      BuiltinFn::kConstraintSizeOpen,
      {w.Problem(), ReferenceTo(w, *chosen).Reference(w.Block())},
      w.Unit().builtins.machine_bool);
  return WhereHolds(w, open, waits, held);
}

// The term of a constraint over the elements of an array whose size the call
// still chooses, which is stated once the size is settled (LRM 18.5.7.1).
auto AfterSizesTerm(const ConstraintWriter& w) -> mir::ExprId {
  return w.Term(BuiltinFn::kConstraintAfterSizes, {});
}

// The term `form` makes of what reads the elements of the array `array`, of
// the HIR type `type`, once its size is settled.
auto WhereSizeIsHeld(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  if (SizeChosenIn(w, array, type) == nullptr) {
    return form(w);
  }
  const PartForm waits = [](const ConstraintWriter& at) {
    return diag::Result<mir::ExprId>{AfterSizesTerm(at)};
  };
  return TermStated(w, [&](mir::LocalId result) {
    return WhereSizeIsSettled(
        w, array, type, Assigning(result, waits), Assigning(result, form));
  });
}

// The term `form` makes of the part the name `name` reaches through `element`,
// selected from `array`, `width` bits wide: by the choice among positions
// where the call may choose the index, and otherwise at the position the
// description reads now.
auto PositionedTerm(
    const ConstraintWriter& w, hir::ExprId name,
    const PositionedElement& element, const Place& array, std::int64_t width,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  if (element.index.chosen) {
    return ChoiceTerm(w, name, element, array, width, form);
  }
  auto position = PositionReadNow(w, element, array);
  if (!position) return position;
  return TermAtHeldPosition(w, element, array, *position, form);
}

// The term `form` makes of the part the name `name` reaches through `element`,
// `width` bits wide, where the name is reached and the size of the array the
// element lies in is settled (LRM 18.5.7.1). Where a handle on the way names no
// object, the term is the error of reading through it (LRM 8.4, 18.5.12).
auto ReachedPositionedTerm(
    const ConstraintWriter& w, hir::ExprId name,
    const PositionedElement& element, std::int64_t width, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  return ReachedTerm(
      w, name, [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto array = PlaceOf(at, element.from);
        if (!array) return std::unexpected(std::move(array.error()));
        return WhereSizeIsHeld(
            at, *array, HirExpr(at, element.from).type,
            [&](const ConstraintWriter& in) {
              return PositionedTerm(in, name, element, *array, width, form);
            });
      });
}

// Each variable of the problem the part `id`, or the array whose size `id`
// asks, may name, wanted ahead of the constraints it enters (LRM 18.5.11): the
// variables an index it is reached at reads, and the part at each position the
// index may take. A position the selected value does not hold, a part reached
// through a handle that is null, and one reached at a position that cannot be
// evaluated name no variable.
auto WantNamed(const ConstraintWriter& w, hir::ExprId id) -> diag::Result<void>;

// Each variable of the problem `id` names or reads, wanted ahead of the
// constraints it enters (LRM 18.5.11).
auto WantVariablesIn(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void>;

// Each variable of the problem the operands of `id` name or read, wanted ahead
// of the constraints `id` enters (LRM 18.5.11).
auto WantVariables(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void> {
  for (const hir::ExprId operand : Operands(w, id)) {
    if (auto r = WantVariablesIn(w, operand); !r) return r;
  }
  return {};
}

// The variables are found by the text, so one written in a value the frame
// binds is wanted all the same (LRM 18.5.11).
auto WantVariablesIn(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void> {
  if (NamesVariable(w, id) || SizedArray(w, id).has_value()) {
    return WantNamed(w, id);
  }
  return WantVariables(w, id);
}

auto WantNamed(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void> {
  const std::optional<hir::ExprId> sized = SizedArray(w, id);
  // A value the call never chooses is never wanted, nor reached; only the
  // variables the positions it is selected at are written with are.
  if (!sized.has_value() && !MayHoldChosenValue(w, HirExpr(w, id).type)) {
    return WantVariables(w, id);
  }
  const hir::ExprId name = sized.value_or(id);
  if (const std::optional<PositionedElement> element =
          PositionedElementOf(w, name)) {
    if (auto r = WantVariablesIn(w, element->index.expr); !r) return r;
    const PartStatement want = [&](const ConstraintWriter& at) {
      return WantNamed(at, id);
    };
    const PartStatement reached =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto array = PlaceOf(at, element->from);
      if (!array) return std::unexpected(std::move(array.error()));
      const PositionStatement at_position = [&](const ConstraintWriter& in,
                                                mir::ExprId position) {
        return AtHeldPosition(
            in, *element, *array, position, want, StatesNothing());
      };
      if (element->index.chosen) {
        auto index_term = IndexTerm(at, *element, *array);
        if (!index_term) return std::unexpected(std::move(index_term.error()));
        return ByIndexChoice(
            at, *element, *index_term,
            [&](const ConstraintWriter& in) {
              return AtEachPosition(in, *element, *array, want);
            },
            at_position);
      }
      auto position = PositionReadNow(at, *element, *array);
      if (!position) return std::unexpected(std::move(position.error()));
      return at_position(at, *position);
    };
    // What the name cannot reach is not wanted; the constraint reading it
    // meets the error.
    return WhereReachable(w, name, reached, StatesNothing(), StatesNoError());
  }
  // A size is chosen ahead of every other variable (LRM 18.5.7.1).
  if (sized.has_value()) {
    return {};
  }
  // A name that cannot be reached has the term of the error, which names no
  // variable and so is not wanted; the constraint reading it meets the error.
  auto term = VariableTerm(w, id);
  if (!term) return std::unexpected(std::move(term.error()));
  w.Effect(BuiltinFn::kConstraintWant, {*term});
  return {};
}

// What the name `id` reaches, settled: the path, the storage of its own it
// lies in (LRM 18.4), and, where it selects bits of that storage, the run it
// selects, or an unnumbered part where those lie at no position.
struct StorageNamed {
  AccessPath settled;
  AccessPath storage;
  std::optional<std::expected<PositionsOfPart, UnnumberedPart>> bits;
};

auto NameStorage(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<StorageNamed> {
  auto place = PlaceOf(w, id);
  if (!place) return std::unexpected(std::move(place.error()));
  AccessPath settled = NamedIn(w.Unit(), PathOf(*place), w.Block());
  AccessPath storage = StorageOf(settled);
  std::optional<std::expected<PositionsOfPart, UnnumberedPart>> bits;
  if (!settled.descent.WithinValue().empty()) {
    bits = PositionsWithinStorage(w.Unit(), w.Frame(), settled);
  }
  return StorageNamed{
      .settled = std::move(settled),
      .storage = std::move(storage),
      .bits = std::move(bits)};
}

// Whether anything under the expression is an element or an index a `with`
// clause around it binds (LRM 7.12.4, 18.5.7.2). One a clause within it binds
// is that clause's own, as a closure's parameter is no variable it captures,
// so `opened` holds the clauses entered on the way down.
auto ReadsIterationAround(
    const ConstraintWriter& w, hir::ExprId id,
    std::vector<hir::WithClauseDepth>& opened) -> bool {
  const hir::Expr& expr = HirExpr(w, id);
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    const auto* bound = std::get_if<hir::IterationBindingRef>(&primary->data);
    return bound != nullptr && !std::ranges::contains(opened, bound->clause);
  }
  const hir::WithClause* clause = nullptr;
  if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* method =
            std::get_if<hir::ArrayIteratorMethodRef>(&call->callee);
        method != nullptr && method->with_clause.has_value()) {
      clause = &*method->with_clause;
    }
  }
  return std::ranges::any_of(Operands(w, id), [&](hir::ExprId operand) {
    if (clause == nullptr || operand != clause->expr) {
      return ReadsIterationAround(w, operand, opened);
    }
    opened.push_back(clause->depth);
    const bool reads = ReadsIterationAround(w, operand, opened);
    opened.pop_back();
    return reads;
  });
}

auto ReadsIteration(const ConstraintWriter& w, hir::ExprId id) -> bool {
  std::vector<hir::WithClauseDepth> opened;
  return ReadsIterationAround(w, id, opened);
}

// The value the selects reaching `id` select from at a position a reduction's
// `with` clause binds, the innermost such select's, where one does: the part
// they reach is a different one for each element, and lies in that value.
auto SelectedPerElement(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  std::optional<hir::ExprId> found;
  for (const hir::Projection& projection : ReachOf(w, id).projections) {
    if (std::ranges::any_of(
            PositionsOf(w, projection), [&](const Position& position) {
              return ReadsIteration(w, position.expr);
            })) {
      found = projection.from;
    }
  }
  return found;
}

// The primaries the name `id` stands for in an ordering, a `disable soft` or a
// soft constraint's own text (LRM 18.5.9, 18.5.13.2), each held in a local:
// the size of an array, which an ordering may name as a variable (LRM 18.5.9);
// the bits of integral storage of its own the name reaches, within the
// variable the source declares; for a whole dynamic array or queue of integral
// or real values, its size and each element it holds, however many the call
// makes it hold; and otherwise every part of each declared variable it
// reaches -- a whole array, each member of a structure -- or of the one it
// lies in. Where a position a select reaches bits or an array by is one a
// variable of the problem decides, the problem is told of it, since the part
// is settled only once the call's answer is; a value that is not integral is
// never chosen (LRM 18.4). A name reached through a handle that is null
// names no part, and where a position it is reached at cannot be evaluated,
// `cannot` is handed the error (LRM 18.5.12).
auto PrimariesOf(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out,
    const ErrorStatement& cannot) -> diag::Result<void>;

// Each primary `reached` holds, made where `at` is, copied into a local of
// `w`'s block, which holds the primary `otherwise` holds where `at`'s block
// does not run.
void HoistPrimaries(
    const ConstraintWriter& w, const ConstraintWriter& at,
    std::span<const mir::LocalId> reached, mir::LocalId otherwise,
    std::vector<mir::LocalId>& out) {
  for (const mir::LocalId primary : reached) {
    out.push_back(
        w.Bind(w.Unit().builtins.machine_int64, w.ReadTerm(otherwise)));
    at.AssignTerm(out.back(), at.ReadTerm(primary));
  }
}

// The primaries `id` stands for where the name it reaches its part by is
// reached through `element`, at the position its index holds as the
// description is stated: those of the part there, where the selected value
// holds the position, and otherwise a run of no bits of the variable the value
// lies in, which overlaps only that variable whole, since a position the value
// does not hold names no storage (LRM 7.4.5, 7.8.7). Where the call may choose
// the index, each is placed by it.
auto PrimariesAtPosition(
    const ConstraintWriter& w, hir::ExprId id, const PositionedElement& element,
    std::vector<mir::LocalId>& out, const ErrorStatement& cannot)
    -> diag::Result<void> {
  const mir::TypeId term_type = w.Unit().builtins.machine_int64;
  auto array = PlaceOf(w, element.from);
  if (!array) return std::unexpected(std::move(array.error()));
  // A value no variable is holds no part a primary names.
  const mir::LocalId none = w.Bind(
      term_type,
      std::visit(
          Overloaded{
              [&](const VariablePlace& variable) {
                const NamedReference declared = ReferenceBound(
                    w, DeclaredVariableOf(
                           NamedIn(w.Unit(), variable.path, w.Block())));
                return w.Term(
                    BuiltinFn::kConstraintPrimaryBits,
                    {w.Machine(0), w.Machine(0), declared.Reference(w.Block()),
                     declared.Reference(w.Block())});
              },
              [&](const ValuePlace&) {
                return w.Term(BuiltinFn::kConstraintPrimaryNoPart, {});
              }},
          *array));
  auto position = PositionReadNow(w, element, *array);
  if (!position) return std::unexpected(std::move(position.error()));
  const std::size_t first = out.size();
  auto stated = AtHeldPosition(
      w, element, *array, *position,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        std::vector<mir::LocalId> held;
        if (auto r = PrimariesOf(at, id, held, cannot); !r) return r;
        HoistPrimaries(w, at, held, none, out);
        return {};
      },
      StatesNothing());
  if (!stated) return stated;
  if (!element.index.chosen) {
    return {};
  }
  auto placing = IndexTerm(w, element, *array);
  if (!placing) return std::unexpected(std::move(placing.error()));
  for (std::size_t i = first; i < out.size(); ++i) {
    w.Effect(
        BuiltinFn::kConstraintPrimaryPlacedBy,
        {w.ReadTerm(out[i]), w.ReadTerm(*placing)});
  }
  return {};
}

// The primaries `id` stands for, where the name reaching its part is reached
// up to the element whose position may vary; what lies past that element is
// reached at each position, `cannot` handed the error where it cannot be.
auto PrimariesReached(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out,
    const ErrorStatement& cannot) -> diag::Result<void> {
  const hir::ExprId name = SizedArray(w, id).value_or(id);
  if (const std::optional<PositionedElement> element =
          PositionedElementOf(w, name)) {
    return PrimariesAtPosition(w, id, *element, out, cannot);
  }
  mir::CompilationUnit& unit = w.Unit();
  const auto bind = [&](const AccessPath& at) {
    return ReferenceBound(w, at).Reference(w.Block());
  };
  const auto add = [&](BuiltinFn fn, std::vector<mir::ExprId> operands) {
    out.push_back(
        w.Bind(unit.builtins.machine_int64, w.Term(fn, std::move(operands))));
    return out.back();
  };
  const auto every_part = [&](const AccessPath& at) {
    add(BuiltinFn::kConstraintPrimaryEveryPart, {bind(DeclaredVariableOf(at))});
  };
  const auto placed_by = [&](mir::LocalId primary,
                             hir::ExprId reached) -> diag::Result<void> {
    for (const Position& position : PositionsOf(w, ReachOf(w, reached))) {
      if (!position.chosen) {
        continue;
      }
      auto term = Term(w, position.expr);
      if (!term) return std::unexpected(std::move(term.error()));
      w.Effect(
          BuiltinFn::kConstraintPrimaryPlacedBy, {w.ReadTerm(primary), *term});
    }
    return {};
  };
  // A member of a tagged union lies under the union's tag, not in storage of
  // its own, so no reference names it (LRM 7.3.2, 13.5.2).
  const auto lent = [](const AccessPath& storage) {
    return LendableSteps(storage) == storage.descent.size();
  };
  // The part `part` of the array `array` names, placed by the positions the
  // name `reached` is reached at.
  const auto array_part = [&](const StorageNamed& array, hir::ExprId reached,
                              BuiltinFn part) {
    return placed_by(
        add(part,
            {bind(DeclaredVariableOf(array.settled)), bind(array.settled)}),
        reached);
  };
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    auto named = NameStorage(w, *array);
    if (!named) return std::unexpected(std::move(named.error()));
    if (!lent(named->storage)) {
      every_part(named->settled);
      return {};
    }
    return array_part(*named, *array, BuiltinFn::kConstraintPrimarySize);
  }
  auto named = NameStorage(w, id);
  if (!named) return std::unexpected(std::move(named.error()));
  if (lent(named->storage) &&
      IsDynamicArrayOrQueueOfNumbers(w, HirExpr(w, id).type)) {
    if (auto size = array_part(*named, id, BuiltinFn::kConstraintPrimarySize);
        !size) {
      return size;
    }
    return array_part(*named, id, BuiltinFn::kConstraintPrimaryElements);
  }
  if (!IsIntegral(w, id)) {
    for (const AccessPath& at :
         VariablesNamed(w, named->settled, HirExpr(w, id).type)) {
      every_part(at);
    }
    return {};
  }
  const mir::Type& stored =
      unit.types.Get(PathValueType(unit, w.Block().Body(), named->storage));
  const bool numbered = !named->bits.has_value() || named->bits->has_value();
  if (!stored.IsIntegral() || !numbered || !lent(named->storage)) {
    every_part(named->settled);
    return {};
  }
  mir::ExprId first = w.Machine(0);
  mir::ExprId count =
      w.Machine(static_cast<std::int64_t>(stored.Integral().bit_width));
  if (named->bits.has_value()) {
    first = (*named->bits)->reached_first;
    count = (*named->bits)->reached_count;
  }
  return placed_by(
      add(BuiltinFn::kConstraintPrimaryBits,
          {first, count, bind(DeclaredVariableOf(named->settled)),
           bind(named->storage)}),
      id);
}

auto PrimariesOf(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out,
    const ErrorStatement& cannot) -> diag::Result<void> {
  const hir::ExprId name = SizedArray(w, id).value_or(id);
  if (!ReachingEvaluates(w, name)) {
    return PrimariesReached(w, id, out, cannot);
  }
  const mir::LocalId none = w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(BuiltinFn::kConstraintPrimaryNoPart, {}));
  return WhereReachable(
      w, name,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        std::vector<mir::LocalId> reached;
        if (auto r = PrimariesReached(at, id, reached, cannot); !r) return r;
        HoistPrimaries(w, at, reached, none, out);
        return {};
      },
      StatesNothing(), cannot);
}

// The primaries the expression `id` names directly (LRM 18.5.13.2): each
// variable of the problem it reads or part of one it selects; an array's
// size; and every part of an array it reduces, with what the reduction's
// `with` clause reads, where a part selected at a position the clause binds
// stands for the value it is selected from. Each also names what the
// positions it is reached at read.
// An error met in reaching one is the constraint's own, met where its value
// is, so none is stated here.
auto NamedDirectly(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out)
    -> diag::Result<void> {
  const auto at_positions = [&](hir::ExprId reached) -> diag::Result<void> {
    for (const Position& position : PositionsOf(w, ReachOf(w, reached))) {
      if (auto r = NamedDirectly(w, position.expr, out); !r) return r;
    }
    return {};
  };
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    if (auto r = PrimariesOf(w, id, out, StatesNoError()); !r) return r;
    return at_positions(*array);
  }
  if (const std::optional<Reduction> reduction = ReducedArray(w, id)) {
    if (auto r = PrimariesOf(w, reduction->array, out, StatesNoError()); !r) {
      return r;
    }
    if (auto r = at_positions(reduction->array); !r) return r;
    for (const hir::ExprId operand : Operands(w, id)) {
      if (operand == reduction->array) {
        continue;
      }
      if (auto r = NamedDirectly(w, operand, out); !r) return r;
    }
    return {};
  }
  if (!NamesPartOfVariable(w, id)) {
    for (const hir::ExprId operand : Operands(w, id)) {
      if (!MentionsVariable(w, operand)) {
        continue;
      }
      if (auto r = NamedDirectly(w, operand, out); !r) return r;
    }
    return {};
  }
  if (const std::optional<hir::ExprId> whole = SelectedPerElement(w, id)) {
    if (auto r = NamedDirectly(w, *whole, out); !r) return r;
  } else if (auto r = PrimariesOf(w, id, out, StatesNoError()); !r) {
    return r;
  }
  return at_positions(id);
}

// The primaries `primaries` hold, as the list a soft constraint names.
auto PrimaryList(
    const ConstraintWriter& w, std::span<const mir::LocalId> primaries)
    -> mir::ExprId {
  std::vector<mir::ExprId> parts;
  for (const mir::LocalId primary : primaries) {
    parts.push_back(w.ReadTerm(primary));
  }
  return mir::BuildMachineIntArray(w.Unit(), w.Block(), std::move(parts));
}

// The part of an integral value at `position` bits from its least significant
// end, `width` bits wide.
auto PartTerm(
    const ConstraintWriter& w, mir::ExprId whole, mir::ExprId position,
    std::int64_t width) -> mir::ExprId {
  const mir::ExprId shifted = w.Term(
      BuiltinFn::kConstraintShiftRight, {whole, position, w.Bool(false)});
  return w.Term(
      BuiltinFn::kConstraintResize, {shifted, w.Machine(width), w.Bool(false)});
}

// The position, as a term, the index term `index` names under `map`, moved by
// `shift` positions: the mapping a select's receiver states for every lowering
// of a select, applied in the solver's arithmetic, as a select's own lowering
// applies it in MIR's.
auto PositionUnder(
    const ConstraintWriter& w, const PositionMap& map, mir::ExprId index,
    std::int64_t shift) -> mir::ExprId {
  mir::ExprId position = index;
  if (map.reversed) {
    position = w.Term(
        BuiltinFn::kConstraintSubtract, {NumberTerm(w, map.origin), position});
  } else if (map.origin != 0) {
    position = w.Term(
        BuiltinFn::kConstraintSubtract, {position, NumberTerm(w, map.origin)});
  }
  if (map.step != 1) {
    position = w.Term(
        BuiltinFn::kConstraintMultiply, {position, NumberTerm(w, map.step)});
  }
  if (shift != 0) {
    position =
        w.Term(BuiltinFn::kConstraintAdd, {position, NumberTerm(w, shift)});
  }
  return position;
}

// The receiver a select of `base` numbers its parts by.
auto MapOfSelected(const ConstraintWriter& w, hir::ExprId base) -> PositionMap {
  return PositionMapOf(w.Lowerer().Owner(), HirExpr(w, base).type);
}

auto SelectTerm(
    const ConstraintWriter& w, hir::ExprId id, const hir::RangeSelectExpr& sel)
    -> diag::Result<mir::ExprId> {
  auto whole = Term(w, sel.base_value);
  if (!whole) return whole;
  const PositionMap map = MapOfSelected(w, sel.base_value);
  const SliceStart<hir::ExprId> start =
      SliceStartOf(sel.bounds, map, SliceCount(w.Unit(), MirTypeOf(w, id)));
  auto index = PositionTerm(w, start.index);
  if (!index) return index;
  return PartTerm(
      w, *whole, PositionUnder(w, map, *index, start.shift), WidthOf(w, id));
}

auto UnaryTerm(const ConstraintWriter& w, const hir::UnaryExpr& e)
    -> diag::Result<mir::ExprId> {
  auto a = Term(w, e.operand);
  if (!a) return a;
  switch (e.op) {
    case hir::UnaryOp::kPlus:
      return *a;
    case hir::UnaryOp::kMinus:
      return w.Term(BuiltinFn::kConstraintNegate, {*a});
    case hir::UnaryOp::kBitwiseNot:
      return w.Term(BuiltinFn::kConstraintBitwiseNot, {*a});
    case hir::UnaryOp::kLogicalNot:
      return w.Term(BuiltinFn::kConstraintLogicalNot, {*a});
    case hir::UnaryOp::kReductionAnd:
      return w.Term(BuiltinFn::kConstraintReduceAnd, {*a});
    case hir::UnaryOp::kReductionOr:
      return w.Term(BuiltinFn::kConstraintReduceOr, {*a});
    case hir::UnaryOp::kReductionXor:
      return w.Term(BuiltinFn::kConstraintReduceXor, {*a});
    case hir::UnaryOp::kReductionNand:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {w.Term(BuiltinFn::kConstraintReduceAnd, {*a})});
    case hir::UnaryOp::kReductionNor:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {w.Term(BuiltinFn::kConstraintReduceOr, {*a})});
    case hir::UnaryOp::kReductionXnor:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {w.Term(BuiltinFn::kConstraintReduceXor, {*a})});
  }
  std::unreachable();
}

// `base ** exponent` by squaring: each bit of the exponent multiplies in the
// square it stands for where it is set.
auto PowerTerm(
    const ConstraintWriter& w, mir::ExprId base, mir::ExprId exponent,
    std::int64_t width, std::int64_t exponent_width) -> mir::ExprId {
  const mir::LocalId result = w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(
          BuiltinFn::kConstraintResize,
          {NumberTerm(w, 1), w.Machine(width), w.Bool(false)}));
  mir::LocalId square = w.Bind(w.Unit().builtins.machine_int64, base);
  const mir::LocalId bits = w.Bind(w.Unit().builtins.machine_int64, exponent);
  for (std::int64_t k = 0; k < exponent_width; ++k) {
    const mir::ExprId bit = w.Term(
        BuiltinFn::kConstraintSlice,
        {w.ReadTerm(bits), w.Machine(k), w.Machine(1)});
    const mir::ExprId times = w.Term(
        BuiltinFn::kConstraintMultiply,
        {w.ReadTerm(result), w.ReadTerm(square)});
    w.AssignTerm(
        result,
        w.Term(BuiltinFn::kConstraintSelect, {bit, times, w.ReadTerm(result)}));
    square = w.Bind(
        w.Unit().builtins.machine_int64,
        w.Term(
            BuiltinFn::kConstraintMultiply,
            {w.ReadTerm(square), w.ReadTerm(square)}));
  }
  return w.ReadTerm(result);
}

auto BinaryTerm(
    const ConstraintWriter& w, hir::ExprId id, const hir::BinaryExpr& e)
    -> diag::Result<mir::ExprId> {
  auto a = Term(w, e.lhs);
  if (!a) return a;
  // The right operand of `&&` and `->` is evaluated where the left one is not
  // held false, and of `||` where it is not held true, whatever else the left
  // one is, an evaluation error included, which the right one may yet decide
  // (LRM 11.3.5, 18.5.12, Figure 18-3). The left one is read more than once,
  // so it is kept in a local.
  std::optional<mir::LocalId> left;
  if (SkipsAnOperand(e.op)) {
    left = w.Bind(w.Unit().builtins.machine_int64, *a);
    a = w.ReadTerm(*left);
  }
  auto b =
      left.has_value()
          ? TermUnlessDecided(
                w,
                HeldAs(w, w.ReadTerm(*left), e.op == hir::BinaryOp::kLogicalOr),
                w.ReadTerm(*left),
                [&](const ConstraintWriter& at) { return Term(at, e.rhs); })
          : Term(w, e.rhs);
  if (!b) return b;
  const bool is_signed = IsSigned(w, e.lhs) && IsSigned(w, e.rhs);
  const auto two = [&](BuiltinFn fn, mir::ExprId x, mir::ExprId y) {
    return w.Term(fn, {x, y});
  };
  const auto signed_two = [&](BuiltinFn fn, mir::ExprId x, mir::ExprId y) {
    return w.Term(fn, {x, y, w.Bool(is_signed)});
  };
  const auto negate = [&](mir::ExprId x) {
    return w.Term(BuiltinFn::kConstraintLogicalNot, {x});
  };
  switch (e.op) {
    case hir::BinaryOp::kAdd:
      return two(BuiltinFn::kConstraintAdd, *a, *b);
    case hir::BinaryOp::kSub:
      return two(BuiltinFn::kConstraintSubtract, *a, *b);
    case hir::BinaryOp::kMul:
      return two(BuiltinFn::kConstraintMultiply, *a, *b);
    case hir::BinaryOp::kDiv:
      return signed_two(BuiltinFn::kConstraintDivide, *a, *b);
    case hir::BinaryOp::kMod:
      return signed_two(BuiltinFn::kConstraintRemainder, *a, *b);
    case hir::BinaryOp::kPower: {
      const std::int64_t width = WidthOf(w, id);
      const std::int64_t exponent_width = WidthOf(w, e.rhs);
      return PowerTerm(w, *a, *b, width, exponent_width);
    }
    case hir::BinaryOp::kBitwiseAnd:
      return two(BuiltinFn::kConstraintBitwiseAnd, *a, *b);
    case hir::BinaryOp::kBitwiseOr:
      return two(BuiltinFn::kConstraintBitwiseOr, *a, *b);
    case hir::BinaryOp::kBitwiseXor:
      return two(BuiltinFn::kConstraintBitwiseXor, *a, *b);
    case hir::BinaryOp::kBitwiseXnor:
      return w.Term(
          BuiltinFn::kConstraintBitwiseNot,
          {two(BuiltinFn::kConstraintBitwiseXor, *a, *b)});
    // Constraints are two-state (LRM 18.3), where the case and wildcard
    // equalities are the equality.
    case hir::BinaryOp::kEquality:
    case hir::BinaryOp::kCaseEquality:
    case hir::BinaryOp::kWildcardEquality:
      return two(BuiltinFn::kConstraintEqual, *a, *b);
    case hir::BinaryOp::kInequality:
    case hir::BinaryOp::kCaseInequality:
    case hir::BinaryOp::kWildcardInequality:
      return negate(two(BuiltinFn::kConstraintEqual, *a, *b));
    case hir::BinaryOp::kLessThan:
      return signed_two(BuiltinFn::kConstraintLess, *a, *b);
    case hir::BinaryOp::kGreaterThan:
      return signed_two(BuiltinFn::kConstraintLess, *b, *a);
    case hir::BinaryOp::kLessEqual:
      return negate(signed_two(BuiltinFn::kConstraintLess, *b, *a));
    case hir::BinaryOp::kGreaterEqual:
      return negate(signed_two(BuiltinFn::kConstraintLess, *a, *b));
    case hir::BinaryOp::kLogicalAnd:
      return two(BuiltinFn::kConstraintLogicalAnd, *a, *b);
    case hir::BinaryOp::kLogicalOr:
      return two(BuiltinFn::kConstraintLogicalOr, *a, *b);
    case hir::BinaryOp::kLogicalImplication:
      return two(BuiltinFn::kConstraintLogicalOr, negate(*a), *b);
    case hir::BinaryOp::kLogicalEquivalence: {
      const mir::ExprId lhs = w.Term(BuiltinFn::kConstraintReduceOr, {*a});
      const mir::ExprId rhs = w.Term(BuiltinFn::kConstraintReduceOr, {*b});
      return two(BuiltinFn::kConstraintEqual, lhs, rhs);
    }
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kArithmeticShiftLeft:
      return two(BuiltinFn::kConstraintShiftLeft, *a, *b);
    case hir::BinaryOp::kLogicalShiftRight:
      return w.Term(BuiltinFn::kConstraintShiftRight, {*a, *b, w.Bool(false)});
    case hir::BinaryOp::kArithmeticShiftRight:
      return w.Term(
          BuiltinFn::kConstraintShiftRight,
          {*a, *b, w.Bool(IsSigned(w, e.lhs))});
  }
  std::unreachable();
}

// The term of `id` at `width` bits, extended as its own type is signed.
auto AtWidth(const ConstraintWriter& w, hir::ExprId id, std::int64_t width)
    -> diag::Result<mir::ExprId> {
  auto term = Term(w, id);
  if (!term) return term;
  return w.Term(
      BuiltinFn::kConstraintResize,
      {*term, w.Machine(width), w.Bool(IsSigned(w, id))});
}

// The terms of the bounds a value range holds the values between, the lower
// first, at the width its set membership or distribution compares at; a side
// the range leaves open has none (LRM 11.4.13).
struct RangeBoundTerms {
  std::optional<mir::ExprId> lo;
  std::optional<mir::ExprId> hi;
};

// The bounds of `range`, which no random variable decides, evaluated where `w`
// is, each a constant term at `width` bits.
auto EvaluatedBoundTerms(
    const ConstraintWriter& w, const hir::ValueRangeExpr& range,
    diag::SourceSpan span, std::int64_t width)
    -> diag::Result<RangeBoundTerms> {
  auto bounds = LowerValueRange(w.Lowerer(), w.Frame(), range);
  if (!bounds) return std::unexpected(std::move(bounds.error()));
  const auto term = [&](const std::optional<mir::ExprId>& bound)
      -> diag::Result<std::optional<mir::ExprId>> {
    if (!bound.has_value()) return std::nullopt;
    const mir::Type& type = w.Unit().types.Get(w.Block().Get(*bound).type);
    if (!type.IsIntegral()) {
      return Unsupported(span, "a value that is not integral");
    }
    return w.Term(
        BuiltinFn::kConstraintResize,
        {w.Term(BuiltinFn::kConstraintConstant, {*bound}), w.Machine(width),
         w.Bool(type.Integral().signedness == mir::Signedness::kSigned)});
  };
  auto lo = term(bounds->lo);
  if (!lo) return std::unexpected(std::move(lo.error()));
  auto hi = term(bounds->hi);
  if (!hi) return std::unexpected(std::move(hi.error()));
  return RangeBoundTerms{.lo = *lo, .hi = *hi};
}

// The bounds of `[center +/- tolerance]` where a random variable decides the
// center or the tolerance, as terms the description states (LRM 11.4.13): the
// center less and plus the tolerance at the center's width, the two swapped
// where the upper comes out below the lower, then taken to `width` bits.
auto ToleranceBoundTerms(
    const ConstraintWriter& w, const hir::AbsoluteToleranceRange& range,
    std::int64_t width) -> diag::Result<RangeBoundTerms> {
  const std::int64_t center_width = WidthOf(w, range.center);
  const bool center_signed = IsSigned(w, range.center);
  auto center = Term(w, range.center);
  if (!center) return std::unexpected(std::move(center.error()));
  const mir::LocalId held_center =
      w.Bind(w.Unit().builtins.machine_int64, *center);
  auto tolerance =
      MentionsVariable(w, range.tolerance)
          ? AtWidth(w, range.tolerance, center_width)
          : EvaluatedTerm(
                w, range.tolerance,
                [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
                  auto value = Evaluated(at, range.tolerance);
                  if (!value) return value;
                  return at.Term(
                      BuiltinFn::kConstraintConstant,
                      {ToleranceAtCenterType(
                          at.Unit(), at.Frame(), MirTypeOf(at, range.center),
                          *value)});
                });
  if (!tolerance) return std::unexpected(std::move(tolerance.error()));
  const mir::LocalId held_tolerance =
      w.Bind(w.Unit().builtins.machine_int64, *tolerance);
  const mir::LocalId lower = w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(
          BuiltinFn::kConstraintSubtract,
          {w.ReadTerm(held_center), w.ReadTerm(held_tolerance)}));
  const mir::LocalId upper = w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(
          BuiltinFn::kConstraintAdd,
          {w.ReadTerm(held_center), w.ReadTerm(held_tolerance)}));
  const mir::LocalId reversed = w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(
          BuiltinFn::kConstraintLess,
          {w.ReadTerm(upper), w.ReadTerm(lower), w.Bool(center_signed)}));
  const auto chosen = [&](mir::LocalId if_reversed, mir::LocalId otherwise) {
    return w.Term(
        BuiltinFn::kConstraintResize,
        {w.Term(
             BuiltinFn::kConstraintSelect,
             {w.ReadTerm(reversed), w.ReadTerm(if_reversed),
              w.ReadTerm(otherwise)}),
         w.Machine(width), w.Bool(center_signed)});
  };
  return RangeBoundTerms{
      .lo = chosen(upper, lower), .hi = chosen(lower, upper)};
}

// The terms of the bounds of the value range `id` at `width` bits. A range no
// random variable decides is evaluated where the constraint is, where it can
// be (LRM 18.5.12); one a random variable decides states its bounds as terms.
auto BoundTerms(const ConstraintWriter& w, hir::ExprId id, std::int64_t width)
    -> diag::Result<RangeBoundTerms> {
  const hir::Expr& expr = HirExpr(w, id);
  const auto& range = std::get<hir::ValueRangeExpr>(expr.data);
  if (!MentionsVariable(w, id)) {
    if (!ReadsThroughHandle(w, id)) {
      return EvaluatedBoundTerms(w, range, expr.span, width);
    }
    const auto held = [&](bool present) -> std::optional<mir::LocalId> {
      if (!present) return std::nullopt;
      return w.Bind(w.Unit().builtins.machine_int64, w.Machine(0));
    };
    const auto* bounded = std::get_if<hir::SimpleValueRange>(&range.form);
    const std::optional<mir::LocalId> lo =
        held(bounded == nullptr || bounded->lo.has_value());
    const std::optional<mir::LocalId> hi =
        held(bounded == nullptr || bounded->hi.has_value());
    const auto assign = [&](const ConstraintWriter& at,
                            const std::optional<mir::LocalId>& local,
                            mir::ExprId term) {
      if (local.has_value()) at.AssignTerm(*local, term);
    };
    auto stated = WhereEvaluable(
        w, id,
        [&](const ConstraintWriter& at) -> diag::Result<void> {
          auto bounds = EvaluatedBoundTerms(at, range, expr.span, width);
          if (!bounds) return std::unexpected(std::move(bounds.error()));
          if (bounds->lo.has_value()) assign(at, lo, *bounds->lo);
          if (bounds->hi.has_value()) assign(at, hi, *bounds->hi);
          return {};
        },
        [&](const ConstraintWriter& at,
            mir::ExprId error) -> diag::Result<void> {
          assign(at, lo, error);
          assign(at, hi, error);
          return {};
        });
    if (!stated) return std::unexpected(std::move(stated.error()));
    const auto read = [&](const std::optional<mir::LocalId>& local)
        -> std::optional<mir::ExprId> {
      if (!local.has_value()) return std::nullopt;
      return w.ReadTerm(*local);
    };
    return RangeBoundTerms{.lo = read(lo), .hi = read(hi)};
  }
  return std::visit(
      Overloaded{
          [&](const hir::SimpleValueRange& r) -> diag::Result<RangeBoundTerms> {
            const auto bound = [&](const std::optional<hir::ExprId>& written)
                -> diag::Result<std::optional<mir::ExprId>> {
              if (!written.has_value()) return std::nullopt;
              return AtWidth(w, *written, width);
            };
            auto lo = bound(r.lo);
            if (!lo) return std::unexpected(std::move(lo.error()));
            auto hi = bound(r.hi);
            if (!hi) return std::unexpected(std::move(hi.error()));
            return RangeBoundTerms{.lo = *lo, .hi = *hi};
          },
          [&](const hir::AbsoluteToleranceRange& r)
              -> diag::Result<RangeBoundTerms> {
            return ToleranceBoundTerms(w, r, width);
          },
          [&](const hir::RelativeToleranceRange&)
              -> diag::Result<RangeBoundTerms> {
            return Unsupported(
                expr.span,
                "a relative tolerance range a random variable decides");
          }},
      range.form);
}

// The term of the least or the greatest value the subject `subject` of a
// distribution takes, which a side of an item's range left open with `$`
// stands for (LRM 11.4.13, 18.5.3), at the width and in the order the
// distribution compares at: an extreme of the type the subject is written
// with, taken to that width, except where a signed subject is compared
// unsigned, whose values then reach from zero to all ones.
auto SubjectExtremeTerm(
    const ConstraintWriter& w, hir::ExprId subject, bool greatest)
    -> mir::ExprId {
  const std::int64_t width = WidthOf(w, subject);
  const hir::ExprId written =
      hir::IgnoreImplicitConversions(w.Lowerer().HirExprs(), subject);
  const bool written_signed = IsSigned(w, written);
  if (written_signed && !IsSigned(w, subject)) {
    return w.Term(
        BuiltinFn::kConstraintResize,
        {NumberTerm(w, greatest ? -1 : 0), w.Machine(width), w.Bool(true)});
  }
  const auto written_width = static_cast<std::size_t>(WidthOf(w, written));
  // Each bit of a magnitude is set in the greatest value and clear in the
  // least, and a sign bit the other way round.
  const std::size_t magnitude =
      written_signed ? written_width - 1 : written_width;
  std::vector<std::uint64_t> words((written_width + 63) / 64, 0);
  for (std::size_t bit = 0; bit < written_width; ++bit) {
    if ((bit < magnitude) == greatest) {
      words[bit / 64] |= std::uint64_t{1} << (bit % 64);
    }
  }
  const mir::TypeId type = w.Unit().types.Intern(
      mir::Type{mir::IntegralType{
          .bit_width = written_width,
          .signedness = written_signed ? mir::Signedness::kSigned
                                       : mir::Signedness::kUnsigned,
          .state_kind = mir::IntegralStateKind::kTwoState}});
  const mir::ExprId literal = mir::BuildIntegralLiteral(
      w.Unit(), w.Block(), type,
      mir::IntegralConstant{
          .value_words = std::move(words), .state_words = {}});
  return w.Term(
      BuiltinFn::kConstraintResize,
      {w.Term(BuiltinFn::kConstraintConstant, {literal}), w.Machine(width),
       w.Bool(written_signed)});
}

// The terms of the least and the greatest value the distribution item `value`
// of a distribution over `subject` holds, at the width the distribution
// compares at (LRM 18.5.3): a single value is both, and a range's open side is
// the subject's own extreme, so an item counts the values the subject can take.
auto DistItemBounds(
    const ConstraintWriter& w, hir::ExprId subject, hir::ExprId value)
    -> diag::Result<std::pair<mir::ExprId, mir::ExprId>> {
  const std::int64_t width = WidthOf(w, subject);
  if (!std::holds_alternative<hir::ValueRangeExpr>(HirExpr(w, value).data)) {
    auto single = AtWidth(w, value, width);
    if (!single) return std::unexpected(std::move(single.error()));
    const mir::LocalId held = w.Bind(w.Unit().builtins.machine_int64, *single);
    return std::pair{w.ReadTerm(held), w.ReadTerm(held)};
  }
  auto bounds = BoundTerms(w, value, width);
  if (!bounds) return std::unexpected(std::move(bounds.error()));
  const mir::ExprId lo = bounds->lo.has_value()
                             ? *bounds->lo
                             : SubjectExtremeTerm(w, subject, false);
  const mir::ExprId hi = bounds->hi.has_value()
                             ? *bounds->hi
                             : SubjectExtremeTerm(w, subject, true);
  return std::pair{lo, hi};
}

// One element of an array a walk visits, as a `foreach` visits it, written
// where `writer` is: its place, of the HIR type `element_type`, and its index,
// of `index_type` -- a position in the coordinates the array was declared
// with, or a key, which is what `item.index` is (LRM 7.12.4, 12.7.3).
struct WalkedElement {
  const ConstraintWriter* writer = nullptr;
  Place element;
  hir::TypeId element_type;
  mir::LocalId index;
  mir::TypeId index_type;
};
using ElementStatement =
    std::function<diag::Result<void>(const WalkedElement&)>;

// `each` written once for each element the array `array`, of the HIR type
// `type`, holds where `w` is; `span` is where the source names the array.
auto AtEachElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    diag::SourceSpan span, const ElementStatement& each) -> diag::Result<void>;

// A walk over the elements of an array, writing a statement for each it
// visits: those at one level, or the singular ones at any depth.
using ElementWalk = auto (*)(
    const ConstraintWriter&, const Place&, hir::TypeId, diag::SourceSpan,
    const ElementStatement&) -> diag::Result<void>;

using ElementFold = std::function<diag::Result<mir::ExprId>(
    const WalkedElement&, mir::ExprId so_far)>;

// The elements `walk` visits of the array `array_id` names, folded into one
// term from `start`: `fold` answers the term after one more element, given the
// element and the term so far. The elements are those the array holds where
// the description is stated, so a size a constraint chose is the one walked
// (LRM 18.5.7.1).
auto FoldElements(
    const ConstraintWriter& w, hir::ExprId array_id, mir::ExprId start,
    const ElementFold& fold, ElementWalk walk) -> diag::Result<mir::ExprId>;

// The fold over each element `walk` visits of the array `array`, of the HIR
// type `type`, where `w` is, the array reached and its size held (LRM
// 18.5.7.1).
auto FoldEachElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    diag::SourceSpan span, mir::ExprId start, const ElementFold& fold,
    ElementWalk walk) -> diag::Result<mir::ExprId> {
  const mir::LocalId acc = w.Bind(w.Unit().builtins.machine_int64, start);
  auto walked = walk(
      w, array, type, span, [&](const WalkedElement& e) -> diag::Result<void> {
        auto next = fold(e, e.writer->ReadTerm(acc));
        if (!next) return std::unexpected(std::move(next.error()));
        e.writer->AssignTerm(acc, *next);
        return {};
      });
  if (!walked) return std::unexpected(std::move(walked.error()));
  return w.ReadTerm(acc);
}

// The type of one element of an array of the type `array_type`, where it is an
// unpacked array of a kind whose elements a constraint walks.
auto WalkedElementType(const ConstraintWriter& w, hir::TypeId array_type)
    -> std::optional<hir::TypeId> {
  const hir::Type& type = w.Lowerer().Owner().Hir().types.Get(array_type);
  if (const auto* array = type.As<hir::UnpackedArrayType>()) {
    return array->element_type;
  }
  if (const auto* array = type.As<hir::DynamicArrayType>()) {
    return array->element_type;
  }
  if (const auto* queue = type.As<hir::QueueType>()) {
    return queue->element_type;
  }
  if (const auto* array = type.As<hir::AssociativeArrayType>()) {
    return array->element_type;
  }
  return std::nullopt;
}

// `each` written once for each singular element the array `array`, of the HIR
// type `type`, holds where `w` is: an element that is itself an unpacked array
// stands for each of its own, at any depth, as an array in a set does (LRM
// 11.4.13) and one a uniqueness constraint names (LRM 18.5.4).
auto AtEachSingularElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    diag::SourceSpan span, const ElementStatement& each) -> diag::Result<void> {
  return AtEachElement(
      w, array, type, span, [&](const WalkedElement& e) -> diag::Result<void> {
        const ConstraintWriter& at = *e.writer;
        if (WalkedElementType(at, e.element_type).has_value()) {
          return AtEachSingularElement(
              at, e.element, e.element_type, span, each);
        }
        if (!at.Unit()
                 .types.Get(at.Lowerer().Owner().TranslateType(e.element_type))
                 .IsIntegral()) {
          return Unsupported(span, "an array whose elements are not integral");
        }
        return each(e);
      });
}

auto InsideTerm(const ConstraintWriter& w, const hir::InsideExpr& e)
    -> diag::Result<mir::ExprId> {
  auto subject = Term(w, e.lhs);
  if (!subject) return subject;
  const mir::LocalId held = w.Bind(w.Unit().builtins.machine_int64, *subject);
  const std::int64_t width = WidthOf(w, e.lhs);
  const bool is_signed = IsSigned(w, e.lhs);
  std::optional<mir::ExprId> any;
  for (const hir::ExprId item : e.items) {
    mir::ExprId matches{};
    if (std::holds_alternative<hir::ValueRangeExpr>(HirExpr(w, item).data)) {
      auto bounds = BoundTerms(w, item, width);
      if (!bounds) return std::unexpected(std::move(bounds.error()));
      std::vector<mir::ExprId> holds;
      if (bounds->lo.has_value()) {
        holds.push_back(w.Term(
            BuiltinFn::kConstraintLogicalNot,
            {w.Term(
                BuiltinFn::kConstraintLess,
                {w.ReadTerm(held), *bounds->lo, w.Bool(is_signed)})}));
      }
      if (bounds->hi.has_value()) {
        holds.push_back(w.Term(
            BuiltinFn::kConstraintLogicalNot,
            {w.Term(
                BuiltinFn::kConstraintLess,
                {*bounds->hi, w.ReadTerm(held), w.Bool(is_signed)})}));
      }
      matches = holds.empty() ? NumberTerm(w, 1) : holds.front();
      for (std::size_t i = 1; i < holds.size(); ++i) {
        matches = w.Term(BuiltinFn::kConstraintLogicalAnd, {matches, holds[i]});
      }
    } else if (WalkedElementType(w, HirExpr(w, item).type).has_value()) {
      const ElementFold equal_to =
          [&](const WalkedElement& e,
              mir::ExprId so_far) -> diag::Result<mir::ExprId> {
        const ConstraintWriter& at = *e.writer;
        const mir::Type& element = at.Unit().types.Get(
            at.Lowerer().Owner().TranslateType(e.element_type));
        const mir::ExprId value = at.Term(
            BuiltinFn::kConstraintResize,
            {PlaceTerm(at, e.element), at.Machine(width),
             at.Bool(
                 element.Integral().signedness == mir::Signedness::kSigned)});
        return at.Term(
            BuiltinFn::kConstraintLogicalOr,
            {so_far,
             at.Term(BuiltinFn::kConstraintEqual, {at.ReadTerm(held), value})});
      };
      const PartForm found_in = [&](const ConstraintWriter& at) {
        return FoldElements(
            at, item, ZeroTerm(at, 1), equal_to, AtEachSingularElement);
      };
      const std::optional<PositionedElement> element =
          PositionedElementOf(w, item);
      auto found = element.has_value()
                       ? ReachedPositionedTerm(w, item, *element, 1, found_in)
                       : found_in(w);
      if (!found) return found;
      matches = *found;
    } else {
      auto value = AtWidth(w, item, width);
      if (!value) return value;
      matches = w.Term(BuiltinFn::kConstraintEqual, {w.ReadTerm(held), *value});
    }
    any = any.has_value()
              ? w.Term(BuiltinFn::kConstraintLogicalOr, {*any, matches})
              : matches;
  }
  return any.has_value() ? *any : ZeroTerm(w, 1);
}

// What a term of `id` is made of where a name's selects reach it: storage a
// variable of the problem is, the size of an array that is one (LRM
// 18.5.7.1), a reduction of an array's elements (LRM 18.5.7.2), or a part of a
// value no random variable lies in.
struct ProblemVariable {};
struct ArraySize {
  hir::ExprId array;
};
struct ReducedElements {
  Reduction reduction;
};
struct HeldPart {};
using ReachedPart =
    std::variant<ProblemVariable, ArraySize, ReducedElements, HeldPart>;

auto ReachedPartOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<ReachedPart> {
  if (NamesVariable(w, id)) {
    return ProblemVariable{};
  }
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    return ArraySize{.array = *array};
  }
  if (const std::optional<Reduction> reduction = ReducedArray(w, id)) {
    return ReducedElements{.reduction = *reduction};
  }
  const std::optional<hir::Projection> projection =
      hir::ProjectionOf(w.Lowerer().HirExprs(), id);
  if (projection.has_value() && SelectsPart(w, *projection)) {
    return HeldPart{};
  }
  return std::nullopt;
}

// The name whose selects reach `part`, the part a term of `id` is made of.
auto ReachedNameOf(const ReachedPart& part, hir::ExprId id) -> hir::ExprId {
  return std::visit(
      Overloaded{
          [&](const ProblemVariable&) { return id; },
          [](const ArraySize& p) { return p.array; },
          [](const ReducedElements& p) { return p.reduction.array; },
          [&](const HeldPart&) { return id; }},
      part);
}

// The term of the size of `array`, an array a variable of the problem is
// (LRM 18.5.7.1).
auto ArraySizeTerm(const ConstraintWriter& w, hir::ExprId array)
    -> diag::Result<mir::ExprId> {
  return ReachedTerm(
      w, array, [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto place = VariablePlaceOf(at, array);
        if (!place) return std::unexpected(std::move(place.error()));
        const NamedReference named = ReferenceTo(at, *place);
        return at.Term(
            BuiltinFn::kConstraintArraySize,
            {named.Reference(at.Block()), CountOf(at, named)});
      });
}

// The term of the part `id` selects of a value no random variable lies in --
// of a parameter or what a function returns, within a union (LRM 18.4), a
// character of a string -- read as the description is stated: the value is
// reached, what a function returns held once the random variables its
// arguments read are chosen (LRM 18.5.11), and the part read there. A position
// a variable of the problem decides cannot yet select such a part.
auto HeldPartTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  if (std::ranges::any_of(
          PositionsOf(w, ReachOf(w, id)),
          [](const Position& position) { return position.chosen; })) {
    return Unsupported(
        HirExpr(w, id).span,
        "reaching a part of a value no random variable lies in at a position "
        "a variable of the problem decides");
  }
  return ReachedTerm(
      w, id, [&](const ConstraintWriter& at) { return ValueTerm(at, id); });
}

auto Term(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  // An expression no variable of the problem stands in is read as the
  // description is stated (LRM 18.3).
  if (!MentionsVariable(w, id)) {
    return ConstantTerm(w, id);
  }
  if (const std::optional<ReachedPart> part = ReachedPartOf(w, id)) {
    // Where the way to the part selects an element at a position the call
    // may choose or the value may not hold, the term is the one at each
    // position it may take.
    const hir::ExprId name = ReachedNameOf(*part, id);
    if (IsIntegral(w, id)) {
      if (const std::optional<PositionedElement> element =
              PositionedElementOf(w, name)) {
        return ReachedPositionedTerm(
            w, name, *element, WidthOf(w, id),
            [&](const ConstraintWriter& at) { return Term(at, id); });
      }
    }
    return std::visit(
        Overloaded{
            [&](const ProblemVariable&) { return VariableTerm(w, id); },
            [&](const ArraySize& p) { return ArraySizeTerm(w, p.array); },
            [&](const ReducedElements& p) {
              return ReductionTerm(w, id, p.reduction);
            },
            [&](const HeldPart&) { return HeldPartTerm(w, id); }},
        *part);
  }
  const hir::Expr& expr = HirExpr(w, id);
  return std::visit(
      Overloaded{
          [&](const hir::UnaryExpr& e) { return UnaryTerm(w, e); },
          [&](const hir::BinaryExpr& e) { return BinaryTerm(w, id, e); },
          // A condition after another is evaluated only where those before it
          // may all be true, so the first that is not true, an evaluation
          // error included, is the answer; and an operand only where the
          // condition may select it, so neither is where the condition has
          // no value (LRM 11.4.11, 12.6.2, 18.5.12).
          [&](const hir::ConditionalExpr& e) -> diag::Result<mir::ExprId> {
            std::optional<mir::LocalId> condition;
            for (const hir::ConditionClause& clause : e.conditions) {
              if (clause.pattern.has_value()) {
                return Unsupported(expr.span, "a pattern-matching condition");
              }
              const PartForm truth = [&](const ConstraintWriter& at) {
                return Term(at, clause.expr);
              };
              auto held =
                  condition.has_value()
                      ? TermUnlessDecided(
                            w, Unselected(w, w.ReadTerm(*condition), true),
                            w.ReadTerm(*condition), truth)
                      : truth(w);
              if (!held) return held;
              condition = w.Bind(
                  w.Unit().builtins.machine_int64,
                  condition.has_value() ? w.Term(
                                              BuiltinFn::kConstraintLogicalAnd,
                                              {w.ReadTerm(*condition), *held})
                                        : *held);
            }
            auto then_term = TermUnlessDecided(
                w, Unselected(w, w.ReadTerm(*condition), true),
                w.ReadTerm(*condition), [&](const ConstraintWriter& at) {
                  return Term(at, e.then_value);
                });
            if (!then_term) return then_term;
            auto else_term = TermUnlessDecided(
                w, Unselected(w, w.ReadTerm(*condition), false),
                w.ReadTerm(*condition), [&](const ConstraintWriter& at) {
                  return Term(at, e.else_value);
                });
            if (!else_term) return else_term;
            return w.Term(
                BuiltinFn::kConstraintSelect,
                {w.ReadTerm(*condition), *then_term, *else_term});
          },
          [&](const hir::ConversionExpr& e) -> diag::Result<mir::ExprId> {
            if (!IsIntegral(w, e.operand) || !IsIntegral(w, id)) {
              return Unsupported(
                  expr.span, "a conversion that is not integral");
            }
            auto operand = Term(w, e.operand);
            if (!operand) return operand;
            return w.Term(
                BuiltinFn::kConstraintResize,
                {*operand, w.Machine(WidthOf(w, id)),
                 w.Bool(IsSigned(w, e.operand))});
          },
          [&](const hir::InsideExpr& e) { return InsideTerm(w, e); },
          [&](const hir::ConcatExpr& e) -> diag::Result<mir::ExprId> {
            std::optional<mir::ExprId> joined;
            for (const hir::ExprId operand : e.operands) {
              auto part = Term(w, operand);
              if (!part) return part;
              joined =
                  joined.has_value()
                      ? w.Term(
                            BuiltinFn::kConstraintConcatenate, {*joined, *part})
                      : *part;
            }
            return *joined;
          },
          [&](const hir::ElementSelectExpr& e) -> diag::Result<mir::ExprId> {
            auto whole = Term(w, e.base_value);
            if (!whole) return whole;
            auto index = PositionTerm(w, e.index);
            if (!index) return index;
            return PartTerm(
                w, *whole,
                PositionUnder(w, MapOfSelected(w, e.base_value), *index, 0),
                WidthOf(w, id));
          },
          [&](const hir::RangeSelectExpr& e) -> diag::Result<mir::ExprId> {
            return SelectTerm(w, id, e);
          },
          // LRM 18.5.11: a function is called before the constraints its
          // answer enters are solved, and the answer is a value they read;
          // the random variables its arguments are written with are chosen
          // first, so the call reads them as chosen. They are wanted where
          // the call is evaluated, so a handle an argument reads through is
          // the one the call reads through.
          [&](const hir::CallExpr&) -> diag::Result<mir::ExprId> {
            return EvaluatedTerm(
                w, id,
                [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
                  if (auto r = WantVariables(at, id); !r) {
                    return std::unexpected(std::move(r.error()));
                  }
                  return ValueTerm(at, id);
                });
          },
          [&](const hir::MemberAccessExpr& e) -> diag::Result<mir::ExprId> {
            // A member lies where the packed aggregate's projection puts it
            // (LRM 7.2.1, 7.3.1). A tagged union's member is reached through a
            // check of its tag where the tag has bits (LRM 11.9), which no
            // constraint carries out yet.
            const PackedProjection projection = ProjectPackedAggregate(
                w.Lowerer().Owner(), w.Lowerer().Owner().Hir().types.Get(
                                         HirExpr(w, e.base_value).type));
            if (projection.tag_bits != 0) {
              return Unsupported(expr.span, "a member of a tagged union");
            }
            auto whole = Term(w, e.base_value);
            if (!whole) return whole;
            return PartTerm(
                w, *whole,
                NumberTerm(
                    w,
                    static_cast<std::int64_t>(
                        projection.members.at(e.field_index.value).bit_offset)),
                WidthOf(w, id));
          },
          // A name, a constant and a property are either a variable of the
          // problem or a value the constraint reads, which are answered above.
          [](const hir::PrimaryExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [&](const hir::AssignExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment");
          },
          [&](const hir::IncDecExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an increment or a decrement");
          },
          [](const hir::CalleeDefaultExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: an omitted argument's default stands only in the call "
                "omitting it -- please report this as a bug");
          },
          [](const hir::ConstantExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [](const hir::ElaborationConstantExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [&](const hir::ValueRangeExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(
                expr.span, "a value range outside a set membership");
          },
          [](const hir::ClassPropertyAccessExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          // A static property or method is the one the value's type fixes,
          // and the value is evaluated only for the error it may meet (LRM
          // 18.5.12); it may be a null handle, since only a member that is not
          // static needs an object (LRM 8.4).
          [&](const hir::StaticMemberAccessExpr& e) {
            return EvaluatedTerm(
                w, e.base_value,
                [&](const ConstraintWriter& at) { return Term(at, e.member); });
          },
          [&](const hir::InterfaceMemberAccessExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a member of an interface");
          },
          [&](const hir::InterfaceInstanceAccessExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an interface instance");
          },
          [&](const hir::StreamingConcatExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a streaming concatenation");
          },
          [&](const hir::ReplicationExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a replication");
          },
          [&](const hir::AssignmentPatternExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::AssignmentPatternReplicationExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::DynamicArrayNewExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a new[] expression");
          },
          [&](const hir::ClassNewExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a new expression");
          },
          [&](const hir::CopyClassExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a new expression");
          },
          [&](const hir::AssociativeAssignmentPatternExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::AssignmentPatternKeyedExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "an assignment pattern");
          },
          [&](const hir::TaggedUnionExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a tagged union expression");
          },
          [&](const hir::DynamicCastExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a dynamic cast");
          },
          [&](const hir::CovergroupNewExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a covergroup construction");
          },
          [&](const hir::CovergroupMethodCallExpr&)
              -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a covergroup method call");
          },
          [&](const hir::CovergroupOptionsExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a covergroup's options");
          },
          [&](const hir::RandomizeExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "a call of randomize()");
          },
          [&](const hir::RandModeSetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "rand_mode()");
          },
          [&](const hir::RandModeGetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "rand_mode()");
          },
          [&](const hir::ConstraintModeSetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "constraint_mode()");
          },
          [&](const hir::ConstraintModeGetExpr&) -> diag::Result<mir::ExprId> {
            return Unsupported(expr.span, "constraint_mode()");
          }},
      expr.data);
}

auto FoldElements(
    const ConstraintWriter& w, hir::ExprId array_id, mir::ExprId start,
    const ElementFold& fold, ElementWalk walk) -> diag::Result<mir::ExprId> {
  const hir::Expr& array = HirExpr(w, array_id);
  if (IsArraySlice(w, array_id)) {
    return Unsupported(array.span, "a slice of an unpacked array");
  }
  const mir::LocalId first = w.Bind(w.Unit().builtins.machine_int64, start);
  return ReachedTerm(
      w, array_id,
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto place = PlaceOf(at, array_id);
        if (!place) return std::unexpected(std::move(place.error()));
        return WhereSizeIsHeld(
            at, *place, array.type, [&](const ConstraintWriter& in) {
              return FoldEachElement(
                  in, *place, array.type, array.span, in.ReadTerm(first), fold,
                  walk);
            });
      });
}

auto AtEachElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    diag::SourceSpan span, const ElementStatement& each) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  const std::optional<hir::TypeId> element = WalkedElementType(w, type);
  if (!element.has_value()) {
    return Unsupported(span, "this kind of array");
  }
  const std::optional<mir::TypeId> held_index = IndexTypeOf(unit_lowerer, type);
  if (!held_index.has_value()) {
    return Unsupported(span, "an array whose index is a wildcard");
  }
  const mir::TypeId index_type = *held_index;
  const mir::LocalId index_local = w.Bind(
      index_type, block.Add(BuildDefaultValueExpr(unit, block, index_type)));

  mir::Block pass;
  const WalkFrame at = w.Frame().WithBlock(&pass);
  const ConstraintWriter in_pass = w.At(at);
  if (auto r = each(
          WalkedElement{
              .writer = &in_pass,
              .element = ElementPlace(
                  in_pass, array, type,
                  in_pass.Block().ReadLocal(index_local, index_type),
                  unit_lowerer.TranslateType(*element)),
              .element_type = *element,
              .index = index_local,
              .index_type = index_type});
      !r) {
    return r;
  }
  block.AppendStmt(EachIndexLoop(
      w, type, PathOf(array), index_local, index_type,
      block.AddScope(std::move(pass))));
  return {};
}

// The writer for the `with` clause `clause` at the element `e` (LRM 7.12.4):
// the clause's element is the array's own element there. The element and the
// index are also declared as the variables the clause names, as the closure a
// `with` clause makes elsewhere declares them, so what the constraint reads as
// a value -- the index, an element of an array no variable lies in, an
// argument of a function it calls -- reads them as they are when the
// description is stated.
auto BindIteration(
    const ConstraintWriter& w, const hir::WithClause& clause,
    const WalkedElement& e) -> ConstraintWriter {
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  CallableBindings& bindings = *w.Frame().bindings;
  const mir::LocalId element = bindings.DeclareNamed(
      IteratorOrigin{
          .clause = clause.depth, .role = hir::IterationBindingRole::kElement},
      clause.element_name, w.Lowerer().Owner().TranslateType(e.element_type));
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = element,
          .init =
              PathValue(unit, block, NamedIn(unit, PathOf(e.element), block))});
  const mir::LocalId index = bindings.Declare(
      IteratorOrigin{
          .clause = clause.depth, .role = hir::IterationBindingRole::kIndex},
      e.index_type);
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = index, .init = block.ReadLocal(e.index, e.index_type)});
  return w.Iterating(
      ConstraintWriter::Iteration{
          .clause = clause.depth, .element = e.element});
}

// `array.sum()` and its kin (LRM 18.5.7.2): the operation folded over a term
// per element, starting from what it leaves a value as, each element's term
// the element itself or what the `with` clause makes of it, at the width of
// the call's own type.
auto ReductionTerm(
    const ConstraintWriter& w, hir::ExprId id, const Reduction& reduction)
    -> diag::Result<mir::ExprId> {
  const std::int64_t width = WidthOf(w, id);
  const auto at_width = [&](mir::ExprId term, bool is_signed) {
    return w.Term(
        BuiltinFn::kConstraintResize,
        {term, w.Machine(width), w.Bool(is_signed)});
  };
  const mir::ExprId zero = ZeroTerm(w, width);
  BuiltinFn fold{};
  mir::ExprId start{};
  switch (reduction.method->method) {
    case hir::ArrayIteratorMethod::kSum:
      fold = BuiltinFn::kConstraintAdd;
      start = zero;
      break;
    case hir::ArrayIteratorMethod::kProduct:
      fold = BuiltinFn::kConstraintMultiply;
      start = at_width(NumberTerm(w, 1), false);
      break;
    case hir::ArrayIteratorMethod::kAnd:
      fold = BuiltinFn::kConstraintBitwiseAnd;
      start = w.Term(BuiltinFn::kConstraintBitwiseNot, {zero});
      break;
    case hir::ArrayIteratorMethod::kOr:
      fold = BuiltinFn::kConstraintBitwiseOr;
      start = zero;
      break;
    case hir::ArrayIteratorMethod::kXor:
      fold = BuiltinFn::kConstraintBitwiseXor;
      start = zero;
      break;
    case hir::ArrayIteratorMethod::kSort:
    case hir::ArrayIteratorMethod::kRsort:
    case hir::ArrayIteratorMethod::kFind:
    case hir::ArrayIteratorMethod::kFindIndex:
    case hir::ArrayIteratorMethod::kFindFirst:
    case hir::ArrayIteratorMethod::kFindFirstIndex:
    case hir::ArrayIteratorMethod::kFindLast:
    case hir::ArrayIteratorMethod::kFindLastIndex:
    case hir::ArrayIteratorMethod::kMin:
    case hir::ArrayIteratorMethod::kMax:
    case hir::ArrayIteratorMethod::kUnique:
    case hir::ArrayIteratorMethod::kUniqueIndex:
    case hir::ArrayIteratorMethod::kMap:
      throw InternalError("ReductionTerm: a method that reduces nothing");
  }
  return FoldElements(
      w, reduction.array, start,
      [&](const WalkedElement& e,
          mir::ExprId so_far) -> diag::Result<mir::ExprId> {
        const ConstraintWriter& at = *e.writer;
        if (!reduction.method->with_clause.has_value()) {
          return at.Term(
              fold, {so_far, at.Term(
                                 BuiltinFn::kConstraintResize,
                                 {PlaceTerm(at, e.element), at.Machine(width),
                                  at.Bool(false)})});
        }
        const hir::WithClause& clause = *reduction.method->with_clause;
        if (!at.Unit().types.Get(e.index_type).IsIntegral()) {
          return Unsupported(
              HirExpr(w, reduction.array).span,
              "a reduction with a 'with' clause over an array whose index is "
              "not integral");
        }
        const ConstraintWriter bound = BindIteration(at, clause, e);
        auto term = Term(bound, clause.expr);
        if (!term) return term;
        return at.Term(
            fold, {so_far, at.Term(
                               BuiltinFn::kConstraintResize,
                               {*term, at.Machine(width),
                                at.Bool(IsSigned(bound, clause.expr))})});
      },
      AtEachElement);
}

// A constraint (LRM 18.5, 18.7) is stated to the problem of the call of
// `randomize()` that reaches it, as the calls describing it: each operand that
// names storage is a variable of the problem, each operator one of its
// operations, and each constraint a requirement or a preference. A value the
// constraint reads that names no storage is evaluated where the constraint is
// and handed over as a constant. The constraints under `id` are appended to
// the writer's block, each holding where `guard` does where one is: a
// constraint under an implication or a condition holds where that condition
// does.
auto LowerConstraintInto(
    const ConstraintWriter& w, hir::ConstraintId id,
    std::optional<mir::LocalId> guard) -> diag::Result<void>;

// The same for `constraint`, written where `w` is, which is where the source
// wrote it.
auto LowerConstraintInto(
    const ConstraintWriter& w, const hir::Constraint& constraint,
    std::optional<mir::LocalId> guard) -> diag::Result<void>;

auto Within(
    const ConstraintWriter& w, std::optional<mir::LocalId> guard,
    mir::ExprId condition) -> mir::LocalId {
  const mir::ExprId truth = w.Term(BuiltinFn::kConstraintReduceOr, {condition});
  return w.Bind(
      w.Unit().builtins.machine_int64,
      guard.has_value()
          ? w.Term(
                BuiltinFn::kConstraintLogicalAnd, {w.ReadTerm(*guard), truth})
          : truth);
}

// The constraints under `body`, written where the problem admits `guard`, a
// term held in a local: where the guard can be evaluated and is not false
// (LRM 18.5.12). Where it is false, the constraints under it are eliminated,
// and none of them is evaluated.
auto LowerGuardedInto(
    const ConstraintWriter& w, hir::ConstraintId body, mir::LocalId guard)
    -> diag::Result<void> {
  mir::Block admitted;
  if (auto r = LowerConstraintInto(
          w.At(w.Frame().WithBlock(&admitted)), body, guard);
      !r) {
    return r;
  }
  mir::Builder block = w.Block();
  block.AppendIfThen(
      w.Call(
          BuiltinFn::kConstraintAdmits, {w.Problem(), w.ReadTerm(guard)},
          w.Unit().builtins.machine_bool),
      std::move(admitted));
  return {};
}

// The expressions a constraint `id` states is the conjunction of, each a
// constraint of its own (LRM 18.5): `a && b` holds exactly where both do, so a
// size it states is one the call settles before the elements another reads
// (LRM 18.5.7.1).
void Conjuncts(
    const ConstraintWriter& w, hir::ExprId id, std::vector<hir::ExprId>& out) {
  const auto* e = std::get_if<hir::BinaryExpr>(&HirExpr(w, id).data);
  if (w.Frame().Binds(id) || e == nullptr) {
    out.push_back(id);
    return;
  }
  switch (e->op) {
    case hir::BinaryOp::kLogicalAnd:
      Conjuncts(w, e->lhs, out);
      Conjuncts(w, e->rhs, out);
      return;
    case hir::BinaryOp::kAdd:
    case hir::BinaryOp::kSub:
    case hir::BinaryOp::kMul:
    case hir::BinaryOp::kDiv:
    case hir::BinaryOp::kMod:
    case hir::BinaryOp::kPower:
    case hir::BinaryOp::kBitwiseAnd:
    case hir::BinaryOp::kBitwiseOr:
    case hir::BinaryOp::kBitwiseXor:
    case hir::BinaryOp::kBitwiseXnor:
    case hir::BinaryOp::kEquality:
    case hir::BinaryOp::kInequality:
    case hir::BinaryOp::kCaseEquality:
    case hir::BinaryOp::kCaseInequality:
    case hir::BinaryOp::kWildcardEquality:
    case hir::BinaryOp::kWildcardInequality:
    case hir::BinaryOp::kGreaterEqual:
    case hir::BinaryOp::kGreaterThan:
    case hir::BinaryOp::kLessEqual:
    case hir::BinaryOp::kLessThan:
    case hir::BinaryOp::kLogicalOr:
    case hir::BinaryOp::kLogicalImplication:
    case hir::BinaryOp::kLogicalEquivalence:
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kLogicalShiftRight:
    case hir::BinaryOp::kArithmeticShiftLeft:
    case hir::BinaryOp::kArithmeticShiftRight:
      out.push_back(id);
      return;
  }
  std::unreachable();
}

auto LowerConstraintInto(
    const ConstraintWriter& w, hir::ConstraintId id,
    std::optional<mir::LocalId> guard) -> diag::Result<void> {
  const hir::Constraint& constraint = w.Lowerer().HirBody().constraints.Get(id);
  return LowerConstraintInto(
      w.Within(w.Frame().WithSpan(constraint.span), {}), constraint, guard);
}

auto LowerConstraintInto(
    const ConstraintWriter& w, const hir::Constraint& constraint,
    std::optional<mir::LocalId> guard) -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [&](const hir::ConstraintList& c) -> diag::Result<void> {
            for (const hir::ConstraintId item : c.items) {
              if (auto r = LowerConstraintInto(w, item, guard); !r) return r;
            }
            return {};
          },
          // LRM 18.5.13.2: a soft constraint names what its own expression
          // reads, never the condition it is under. One whose expression is
          // false is never kept, and one that cannot be evaluated fails the
          // call (LRM 18.5.12), so either is stated no further.
          [&](const hir::ExpressionConstraint& c) -> diag::Result<void> {
            // Each conjunct is evaluated where none before it is held false,
            // and where one is, the conjunction is false whatever the others
            // give, an evaluation error included, as `&&` is (LRM 18.5.12,
            // Figure 18-3); otherwise each is a constraint of its own.
            if (!c.is_soft) {
              std::vector<hir::ExprId> conjuncts;
              Conjuncts(w, c.condition, conjuncts);
              const mir::TypeId term_type = w.Unit().builtins.machine_int64;
              std::vector<mir::LocalId> stated;
              std::optional<mir::LocalId> all;
              for (const hir::ExprId conjunct : conjuncts) {
                const PartForm form = [&](const ConstraintWriter& at) {
                  return Term(at, conjunct);
                };
                auto term = all.has_value()
                                ? TermUnlessDecided(
                                      w, HeldAs(w, w.ReadTerm(*all), false),
                                      w.ReadTerm(*all), form)
                                : form(w);
                if (!term) return std::unexpected(std::move(term.error()));
                stated.push_back(w.Bind(term_type, *term));
                all = w.Bind(
                    term_type,
                    all.has_value()
                        ? w.Term(
                              BuiltinFn::kConstraintLogicalAnd,
                              {w.ReadTerm(*all), w.ReadTerm(stated.back())})
                        : w.ReadTerm(stated.back()));
              }
              const auto require = [&](std::span<const mir::LocalId> terms) {
                return [&, terms](
                           const ConstraintWriter& at) -> diag::Result<void> {
                  for (const mir::LocalId term : terms) {
                    at.Effect(
                        BuiltinFn::kConstraintRequire,
                        {Guarded(at, guard, at.ReadTerm(term))});
                  }
                  return {};
                };
              };
              return WhereHolds(
                  w, HeldAs(w, w.ReadTerm(*all), false),
                  require(std::span(&*all, 1)), require(stated));
            }
            auto term = Term(w, c.condition);
            if (!term) return std::unexpected(std::move(term.error()));
            const mir::LocalId held =
                w.Bind(w.Unit().builtins.machine_int64, *term);
            mir::Block evaluated;
            const ConstraintWriter in_evaluated =
                w.At(w.Frame().WithBlock(&evaluated));
            std::vector<mir::LocalId> named;
            if (auto r = NamedDirectly(in_evaluated, c.condition, named); !r) {
              return r;
            }
            in_evaluated.Effect(
                BuiltinFn::kConstraintPrefer,
                {Guarded(in_evaluated, guard, in_evaluated.ReadTerm(held)),
                 PrimaryList(in_evaluated, named)});
            w.Block().AppendIfThen(
                w.Call(
                    BuiltinFn::kConstraintAdmits,
                    {w.Problem(), w.ReadTerm(held)},
                    w.Unit().builtins.machine_bool),
                std::move(evaluated));
            return {};
          },
          // LRM 18.5.3: each item's bounds at the subject's width, compared
          // as the subject is, and its weight as the value it reads. A soft
          // one names its subject and what its items read (LRM 18.5.13.2).
          [&](const hir::DistConstraint& c) -> diag::Result<void> {
            auto subject = Term(w, c.subject);
            if (!subject) return std::unexpected(std::move(subject.error()));
            std::vector<mir::ExprId> operands{
                *subject,
                guard.has_value() ? w.ReadTerm(*guard) : NumberTerm(w, 1),
                w.Bool(IsSigned(w, c.subject))};
            if (c.is_soft) {
              std::vector<hir::ExprId> read{c.subject};
              for (const hir::DistItem& item : c.items) {
                read.push_back(item.value);
                if (item.weight.has_value()) read.push_back(*item.weight);
              }
              if (c.default_weight.has_value()) {
                read.push_back(*c.default_weight);
              }
              std::vector<mir::LocalId> named;
              for (const hir::ExprId expr : read) {
                if (auto r = NamedDirectly(w, expr, named); !r) {
                  return r;
                }
              }
              operands.push_back(PrimaryList(w, named));
            }
            const mir::LocalId distribution = w.Bind(
                w.Unit().builtins.machine_int64,
                w.Term(
                    c.is_soft ? BuiltinFn::kConstraintSoftDistribution
                              : BuiltinFn::kConstraintDistribution,
                    std::move(operands)));
            const auto weight_of = [&](std::optional<hir::ExprId> weight)
                -> diag::Result<mir::ExprId> {
              return weight.has_value()
                         ? Term(w, *weight)
                         : diag::Result<mir::ExprId>{NumberTerm(w, 1)};
            };
            for (const hir::DistItem& item : c.items) {
              auto bounds = DistItemBounds(w, c.subject, item.value);
              if (!bounds) return std::unexpected(std::move(bounds.error()));
              auto weight = weight_of(item.weight);
              if (!weight) return std::unexpected(std::move(weight.error()));
              w.Effect(
                  BuiltinFn::kConstraintDistributionItem,
                  {w.ReadTerm(distribution), bounds->first, bounds->second,
                   *weight, w.Bool(!item.weight_per_range)});
            }
            if (c.default_weight.has_value()) {
              auto weight = weight_of(c.default_weight);
              if (!weight) return std::unexpected(std::move(weight.error()));
              w.Effect(
                  BuiltinFn::kConstraintDistributionDefault,
                  {w.ReadTerm(distribution), *weight});
            }
            return {};
          },
          [&](const hir::ImplicationConstraint& c) -> diag::Result<void> {
            auto predicate = Term(w, c.predicate);
            if (!predicate)
              return std::unexpected(std::move(predicate.error()));
            return LowerGuardedInto(w, c.body, Within(w, guard, *predicate));
          },
          [&](const hir::ConditionalConstraint& c) -> diag::Result<void> {
            auto predicate = Term(w, c.predicate);
            if (!predicate)
              return std::unexpected(std::move(predicate.error()));
            const mir::LocalId held =
                w.Bind(w.Unit().builtins.machine_int64, *predicate);
            if (auto r = LowerGuardedInto(
                    w, c.then_body, Within(w, guard, w.ReadTerm(held)));
                !r) {
              return r;
            }
            if (!c.else_body.has_value()) {
              return {};
            }
            return LowerGuardedInto(
                w, *c.else_body,
                Within(
                    w, guard,
                    w.Term(
                        BuiltinFn::kConstraintLogicalNot, {w.ReadTerm(held)})));
          },
          // LRM 18.5.4: an array stands for each of its elements, which
          // only the running program counts.
          [&](const hir::UniquenessConstraint& c) -> diag::Result<void> {
            const mir::LocalId set = w.Bind(
                w.Unit().builtins.machine_int64,
                w.Term(BuiltinFn::kConstraintUniqueSet, {}));
            for (const hir::ExprId item : c.items) {
              if (IsIntegral(w, item)) {
                auto term = Term(w, item);
                if (!term) return std::unexpected(std::move(term.error()));
                w.Effect(
                    BuiltinFn::kConstraintUniqueMember,
                    {w.ReadTerm(set), *term});
                continue;
              }
              // An array that cannot be reached, or one past the elements the
              // call chooses, cannot be evaluated (LRM 18.5.12), which the set
              // is told as a member of it.
              const ErrorStatement member_error =
                  [&](const ConstraintWriter& at,
                      mir::ExprId error) -> diag::Result<void> {
                at.Effect(
                    BuiltinFn::kConstraintUniqueMember,
                    {at.ReadTerm(set), error});
                return {};
              };
              const PartStatement walk =
                  [&](const ConstraintWriter& at) -> diag::Result<void> {
                const std::optional<PositionedElement> element =
                    PositionedElementOf(at, item);
                if (!element.has_value()) {
                  if (IsArraySlice(at, item)) {
                    return Unsupported(
                        HirExpr(at, item).span, "a slice of an unpacked array");
                  }
                  // Each leaf element of the array is a member (LRM 18.5.4).
                  // A row past the array's elements is bound to the value a
                  // read of it gives, so its leaves are values.
                  auto array = PlaceOf(at, item);
                  if (!array) return std::unexpected(std::move(array.error()));
                  const hir::Expr& named = HirExpr(at, item);
                  const PartStatement members =
                      [&](const ConstraintWriter& in) -> diag::Result<void> {
                    return AtEachSingularElement(
                        in, *array, named.type, named.span,
                        [&](const WalkedElement& e) -> diag::Result<void> {
                          e.writer->Effect(
                              BuiltinFn::kConstraintUniqueMember,
                              {e.writer->ReadTerm(set),
                               PlaceTerm(*e.writer, e.element)});
                          return {};
                        });
                  };
                  // The elements are those the array holds once its size is
                  // settled (LRM 18.5.7.1).
                  return WhereSizeIsSettled(
                      at, *array, named.type,
                      [&](const ConstraintWriter& in) -> diag::Result<void> {
                        in.Effect(
                            BuiltinFn::kConstraintUniqueMember,
                            {in.ReadTerm(set), AfterSizesTerm(in)});
                        return {};
                      },
                      members);
                }
                if (element->index.chosen) {
                  return Unsupported(
                      HirExpr(at, item).span,
                      "a unique array at a position a variable of the problem "
                      "decides");
                }
                auto array = PlaceOf(at, element->from);
                if (!array) return std::unexpected(std::move(array.error()));
                auto position = PositionReadNow(at, *element, *array);
                if (!position) {
                  return std::unexpected(std::move(position.error()));
                }
                return AtHeldPosition(
                    at, *element, *array, *position, walk,
                    [&](const ConstraintWriter& in) {
                      return WithoutElement(
                          in, *element, *array, walk,
                          [&](const ConstraintWriter& x) {
                            return member_error(
                                x, NoElementTerm(x, element->select));
                          });
                    });
              };
              if (auto r = WhereNamed(
                      w, item, walk,
                      [&](const ConstraintWriter& at) {
                        return member_error(at, NoObjectTerm(at, item));
                      },
                      member_error);
                  !r) {
                return r;
              }
            }
            w.Effect(
                BuiltinFn::kConstraintUniqueRequire,
                {w.ReadTerm(set),
                 guard.has_value() ? w.ReadTerm(*guard) : NumberTerm(w, 1)});
            return {};
          },
          // LRM 18.5.7: the body once for each tuple of indices, in the loops
          // a `foreach` statement over the array has, over the elements the
          // array holds once its size is settled (LRM 18.5.7.1). An array
          // that cannot be reached cannot be iterated, which fails the call
          // where the constraint applies (LRM 18.5.12).
          [&](const hir::ForeachConstraint& c) -> diag::Result<void> {
            const PartStatement each =
                [&](const ConstraintWriter& at) -> diag::Result<void> {
              auto loops = LowerForeachLoops(
                  at.Lowerer(), at.Frame(), std::nullopt, c.array, c.loop_vars,
                  [&](const WalkFrame& in,
                      BreakTarget&) -> diag::Result<mir::Block> {
                    mir::Block pass;
                    if (auto r = LowerConstraintInto(
                            at.Within(in.WithBlock(&pass), c.loop_vars), c.body,
                            guard);
                        !r) {
                      return std::unexpected(std::move(r.error()));
                    }
                    return pass;
                  });
              if (!loops) return std::unexpected(std::move(loops.error()));
              at.Block().AppendStmt(*std::move(loops));
              return {};
            };
            const PartStatement once_sized =
                [&](const ConstraintWriter& at) -> diag::Result<void> {
              auto array = PlaceOf(at, c.array);
              if (!array) return std::unexpected(std::move(array.error()));
              return WhereSizeIsSettled(
                  at, *array, HirExpr(at, c.array).type,
                  [](const ConstraintWriter& in) -> diag::Result<void> {
                    in.Effect(
                        BuiltinFn::kConstraintRequire, {AfterSizesTerm(in)});
                    return {};
                  },
                  each);
            };
            const ErrorStatement fails = Failing(guard);
            return WhereNamed(
                w, c.array, once_sized,
                [&](const ConstraintWriter& at) {
                  return fails(at, NoObjectTerm(at, c.array));
                },
                fails);
          },
          // LRM 18.5.9: every item of the first list before every item of
          // the second. An item reached through a null handle names no part,
          // and one whose position cannot be evaluated fails the call (LRM
          // 8.4, 18.5.12).
          [&](const hir::SolveBeforeConstraint& c) -> diag::Result<void> {
            const ErrorStatement fails = Failing(guard);
            const auto primaries = [&](std::span<const hir::ExprId> items)
                -> diag::Result<std::vector<mir::LocalId>> {
              std::vector<mir::LocalId> out;
              for (const hir::ExprId item : items) {
                if (auto r = PrimariesOf(w, item, out, fails); !r) {
                  return std::unexpected(std::move(r.error()));
                }
              }
              return out;
            };
            auto before = primaries(c.solve);
            if (!before) return std::unexpected(std::move(before.error()));
            auto after = primaries(c.after);
            if (!after) return std::unexpected(std::move(after.error()));
            for (const mir::LocalId b : *before) {
              for (const mir::LocalId a : *after) {
                w.Effect(
                    BuiltinFn::kConstraintSolveBefore,
                    {w.ReadTerm(b), w.ReadTerm(a)});
              }
            }
            return {};
          },
          // LRM 18.5.13.2: a whole array or structure names every part of
          // it. An element that is a dynamic array or queue of integral or
          // real values is its size and the elements it holds; any other that
          // is not integral lies at positions no primary keeps apart from the
          // rest of its array. A disable under a condition drops only where
          // the condition holds. A part reached through a null handle names
          // nothing, and one whose position cannot be evaluated fails the
          // call there (LRM 8.4, 18.5.12).
          [&](const hir::DisableSoftConstraint& c) -> diag::Result<void> {
            if (!IsIntegral(w, c.target) &&
                !IsDynamicArrayOrQueueOfNumbers(w, HirExpr(w, c.target).type) &&
                !PositionsOf(w, ReachOf(w, c.target)).empty()) {
              return diag::Fail(
                  HirExpr(w, c.target).span,
                  diag::DiagCode::kUnsupportedExpressionForm,
                  "'disable soft' naming an element that is neither integral "
                  "nor a dynamic array or queue of integral or real values is "
                  "not yet supported");
            }
            std::vector<mir::LocalId> targets;
            if (auto r = PrimariesOf(w, c.target, targets, Failing(guard));
                !r) {
              return r;
            }
            for (const mir::LocalId target : targets) {
              w.Effect(
                  BuiltinFn::kConstraintDisableSoft,
                  {w.ReadTerm(target),
                   guard.has_value() ? w.ReadTerm(*guard) : NumberTerm(w, 1)});
            }
            return {};
          }},
      constraint.data);
}

// What a random variable of type `type` is made of, each of which the call
// chooses: the variable itself, or each element of an array, at any depth
// (LRM 18.4).
auto ChosenValueType(const hir::TypePool& types, hir::TypeId type)
    -> hir::TypeId {
  const hir::Type& held = types.Get(type);
  if (const auto* array = held.As<hir::UnpackedArrayType>()) {
    return ChosenValueType(types, array->element_type);
  }
  if (const auto* array = held.As<hir::DynamicArrayType>()) {
    return ChosenValueType(types, array->element_type);
  }
  if (const auto* queue = held.As<hir::QueueType>()) {
    return ChosenValueType(types, queue->element_type);
  }
  return type;
}

// What a listed variable the call cannot yet choose is made of, in the
// standard's words, so a refusal names what it met.
auto ListedKindText(const hir::TypePool& types, hir::TypeId chosen)
    -> std::string_view {
  return types.Get(chosen).Visit(
      Overloaded{
          [](const hir::ScalarBitType&) { return "integral variable"; },
          [](const hir::PackedArrayType&) { return "integral variable"; },
          [](const hir::PackedStructType&) { return "integral variable"; },
          [](const hir::PackedUnionType&) { return "integral variable"; },
          [](const hir::EnumType&) { return "enumerated variable"; },
          [](const hir::UnpackedStructType&) { return "unpacked structure"; },
          [](const hir::UnpackedUnionType&) { return "unpacked union"; },
          [](const hir::UnpackedArrayType&) { return "unpacked array"; },
          [](const hir::DynamicArrayType&) { return "dynamic array"; },
          [](const hir::QueueType&) { return "queue"; },
          [](const hir::AssociativeArrayType&) { return "associative array"; },
          [](const hir::WildcardIndexType&) { return "associative array"; },
          [](const hir::StringType&) { return "'string' variable"; },
          [](const hir::EventType&) { return "'event' variable"; },
          [](const hir::RealType&) { return "'real' variable"; },
          [](const hir::ShortRealType&) { return "'shortreal' variable"; },
          [](const hir::RealTimeType&) { return "'realtime' variable"; },
          [](const hir::ChandleType&) { return "'chandle' variable"; },
          [](const hir::ClassHandleType&) { return "class handle"; },
          [](const hir::ImportedClassHandleType&) { return "class handle"; },
          [](const hir::WeakHandleType&) { return "class handle"; },
          [](const hir::CovergroupHandleType&) { return "covergroup"; },
          [](const hir::UnitObjectType&) { return "instance"; },
          [](const hir::UnitObjectsType&) { return "instance"; },
          [](const hir::VirtualInterfaceType&) { return "virtual interface"; },
          [](const hir::NullType&) { return "'null'"; },
          [](const hir::DynamicType&) { return "variable of this type"; },
          [](const hir::VoidType&) { return "'void'"; }});
}

// The property what a call lists lies in: the class declaring it, whether it
// is static, and its position among that class's properties of its kind.
struct ListedProperty {
  hir::ClassId owner;
  bool is_static;
  std::uint32_t position;
};

// The declared variable what a call lists is part of, and how that part is
// declared random.
struct ListedDeclaration {
  std::optional<ListedProperty> property;
  support::RandomQualifier random = support::RandomQualifier::kNone;
};

// The variable a listed place lies in is the property its outermost property
// select names, since that select leads through a handle into an object's own
// storage, or else the variable its selects begin from: a property, as its
// class declares it, or a variable of a scope, which declares nothing random.
// Within it, the outermost member select of an unpacked
// structure names a part declared by its own qualifier (LRM 18.4); every other
// select -- an element, a bit, a member of a packed structure, which is an
// integral value -- names what lies in the part around it, declared as that
// part is.
auto ListedDeclarationOf(const ConstraintWriter& w, hir::ExprId variable)
    -> ListedDeclaration {
  const hir::CompilationUnit& hir = w.Lowerer().Owner().Hir();
  std::optional<support::RandomQualifier> member_random;
  const auto declared = [&](std::optional<ListedProperty> property,
                            support::RandomQualifier random) {
    return ListedDeclaration{
        .property = property, .random = member_random.value_or(random)};
  };
  const auto instance = [&](const hir::ClassPropertyTarget& property) {
    return declared(
        ListedProperty{
            .owner = property.owner,
            .is_static = false,
            .position = property.field.value},
        hir.classes.Declaration(property.owner)
            .properties.Get(property.field)
            .random);
  };
  const hir::Place place = hir::PlaceOf(w.Lowerer().HirExprs(), variable);
  for (const hir::Projection& projection : place.projections) {
    if (const auto* property =
            std::get_if<hir::PropertyProjection>(&projection.kind)) {
      return instance(property->property);
    }
    const auto* member = std::get_if<hir::FieldProjection>(&projection.kind);
    const auto* structure = hir.types.Get(HirExpr(w, projection.from).type)
                                .As<hir::UnpackedStructType>();
    if (member != nullptr && structure != nullptr &&
        !member_random.has_value()) {
      member_random =
          hir.DefinitionOf(*structure).fields[member->field.value].random;
    }
  }
  const auto* primary =
      std::get_if<hir::PrimaryExpr>(&HirExpr(w, place.base).data);
  if (primary != nullptr) {
    if (const auto* property =
            std::get_if<hir::ClassPropertyRef>(&primary->data)) {
      return instance(property->target);
    }
    if (const auto* property =
            std::get_if<hir::StaticPropertyRef>(&primary->data)) {
      const hir::ClassStaticPropertyTarget target = std::visit(
          Overloaded{
              [](const hir::RunTimeClassStaticTarget& t) { return t.property; },
              [](const hir::ClassStaticPropertyTarget& t) { return t; }},
          property->target);
      return declared(
          ListedProperty{
              .owner = target.owner,
              .is_static = true,
              .position = target.prop.value},
          hir.classes.Declaration(target.owner)
              .static_properties.Get(target.prop)
              .random);
    }
  }
  return declared(std::nullopt, support::RandomQualifier::kNone);
}

// Where the calling object's class declares a variable the call lists, as its
// hooks reach a random handle: the class it extends first, and in each class
// its properties in declaration order, then its static ones (LRM 18.5.13.1).
// A class's call lists only its properties.
auto DeclaredRank(const ConstraintWriter& w, hir::ExprId variable)
    -> std::tuple<std::size_t, bool, std::uint32_t> {
  const std::optional<ListedProperty> property =
      ListedDeclarationOf(w, variable).property;
  if (!property.has_value()) {
    throw InternalError(
        "DeclaredRank: a class's call lists a name that is no property of its "
        "class -- please report this as a bug");
  }
  const hir::ClassRegistry& classes = w.Lowerer().Owner().Hir().classes;
  std::size_t bases = 0;
  for (std::optional<hir::ClassId> at = classes.BaseOf(property->owner);
       at.has_value(); at = classes.BaseOf(*at)) {
    ++bases;
  }
  return {bases, property->is_static, property->position};
}

// The parts of a variable the call lists, each chosen as it would be were the
// variable declared random with its mode on: a value declared `randc` stays
// cyclic, and every other is chosen as `rand` is (LRM 18.11).
auto ListedPartsOf(const ConstraintWriter& w, hir::ExprId variable)
    -> std::vector<RandomPart> {
  return RandomPartsOf(
      w.Lowerer().Owner().Hir(), HirExpr(w, variable).type,
      ListedDeclarationOf(w, variable).random ==
              support::RandomQualifier::kRandc
          ? support::RandomQualifier::kRandc
          : support::RandomQualifier::kRand);
}

// The parts of what a call lists that hold handles, each bringing every
// object it names whatever its mode, as a declared random handle whose mode is
// on does (LRM 18.4), in the order `ranked` holds them, so the objects they
// bring rank in it (LRM 18.5.13.1). Named once, before any object the call
// joins reaches what its own handles name.
auto ListHandles(const ConstraintWriter& w, std::span<const hir::ExprId> ranked)
    -> diag::Result<void> {
  const hir::TypePool& types = w.Lowerer().Owner().Hir().types;
  for (const hir::ExprId variable : ranked) {
    std::vector<RandomPart> handles = ListedPartsOf(w, variable);
    std::erase_if(handles, [&](const RandomPart& part) {
      return !HoldsHandles(types, part.type);
    });
    if (handles.empty()) {
      continue;
    }
    auto reached = NameStorage(w, variable);
    if (!reached) return std::unexpected(std::move(reached.error()));
    for (const RandomPart& part : handles) {
      AppendRandomWalk(
          w.Unit(), w.Block(), [&] { return w.Problem(); },
          BuiltinFn::kRandomizeListNested, {},
          ReferenceBound(
              w, PathToPart(
                     w.Lowerer().Owner(), w.Block(), reached->storage,
                     HirExpr(w, variable).type, part)));
    }
  }
  return {};
}

// The part `part` of the listed variable `variable`, which `reached` names.
// Where the select names bits of the variable, which the front end accepts as
// an extension, only those bits are chosen.
auto ListValue(
    const ConstraintWriter& w, hir::ExprId variable,
    const StorageNamed& reached, const RandomPart& part) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::TypePool& types = unit_lowerer.Hir().types;
  const hir::TypeId chosen = ChosenValueType(types, part.type);
  if (!w.Unit().types.Get(unit_lowerer.TranslateType(chosen)).IsIntegral()) {
    return diag::Fail(
        HirExpr(w, variable).span, diag::DiagCode::kUnsupportedExpressionForm,
        "randomizing a listed {} is not yet supported",
        ListedKindText(types, chosen));
  }
  const NamedReference named = ReferenceBound(
      w, PathToPart(
             unit_lowerer, w.Block(), reached.storage,
             HirExpr(w, variable).type, part));
  const bool cyclic = part.random == support::RandomQualifier::kRandc;
  BuiltinFn listed =
      cyclic ? BuiltinFn::kRandomizeListRandc : BuiltinFn::kRandomizeList;
  std::vector<mir::ExprId> chosen_bits;
  const std::optional<mir::ExprId> members =
      ChosenMembers(unit_lowerer, w.Block(), part.type);
  if (reached.bits.has_value()) {
    // A select naming bits that lie at no position -- an index with an
    // unknown bit, or past the vector (LRM 11.5.1) -- names none, and the call
    // chooses none of them.
    const std::expected<PositionsOfPart, UnnumberedPart>& bits = *reached.bits;
    if (!bits.has_value() || members.has_value()) {
      return diag::Fail(
          HirExpr(w, variable).span, diag::DiagCode::kUnsupportedExpressionForm,
          "randomizing a listed part of a variable other than its bits, or "
          "bits of an enumerated type, is not yet supported");
    }
    listed = cyclic ? BuiltinFn::kRandomizeListBitsRandc
                    : BuiltinFn::kRandomizeListBits;
    chosen_bits = {bits->reached_first, bits->reached_count};
  }
  if (members.has_value()) {
    w.Effect(
        BuiltinFn::kConstraintMembers, {named.Reference(w.Block()), *members});
  }
  AppendRandomWalk(
      w.Unit(), w.Block(), [&] { return w.Problem(); }, listed,
      std::move(chosen_bits), named);
  return {};
}

// The other parts of what a call lists, chosen whether or not they are
// declared random (LRM 18.11).
auto ListValues(const ConstraintWriter& w, std::span<const hir::ExprId> listed)
    -> diag::Result<void> {
  const hir::TypePool& types = w.Lowerer().Owner().Hir().types;
  for (const hir::ExprId variable : listed) {
    std::vector<RandomPart> values = ListedPartsOf(w, variable);
    std::erase_if(values, [&](const RandomPart& part) {
      return HoldsHandles(types, part.type);
    });
    if (values.empty()) {
      continue;
    }
    // A variable is named by the storage of its own the select reaches.
    auto reached = NameStorage(w, variable);
    if (!reached) return std::unexpected(std::move(reached.error()));
    for (const RandomPart& part : values) {
      if (auto r = ListValue(w, variable, *reached, part); !r) {
        return r;
      }
    }
  }
  return {};
}

auto OnArgument(const ConstraintWriter& w, hir::ExprId on)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, on), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return ReduceToCondition(
      w.Unit(), w.Block(), w.Block().Add(*std::move(value)));
}

// The object a call acts on, as the value reaching it, read where a variable
// holds it.
auto ObjectArgument(const ConstraintWriter& w, hir::ExprId object)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, object), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Block().AsValue(w.Unit().types, w.Block().Add(*std::move(value)));
}

auto StringArgument(const ConstraintWriter& w, const std::string& text)
    -> mir::ExprId {
  return BuildStringValueExpr(w.Unit(), w.Block(), text);
}

auto StaticKey(
    const ConstraintWriter& w, const hir::StaticConstraintBlockMode& mode)
    -> std::string {
  return StaticConstraintModeKey(
      w.Lowerer().Owner().Hir(), mode.introducer, mode.block);
}

}  // namespace

auto LowerConstraintStmt(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    std::optional<std::string> label, const hir::ConstraintStmt& stmt)
    -> diag::Result<mir::Stmt> {
  mir::Block body;
  if (auto r = LowerConstraintInto(
          ConstraintWriter(lowerer, frame.WithBlock(&body)), stmt.constraints,
          std::nullopt);
      !r) {
    return std::unexpected(std::move(r.error()));
  }
  const mir::BlockId scope = frame.Builder().AddScope(std::move(body));
  return mir::Stmt{
      .label = std::move(label), .data = mir::BlockStmt{.scope = scope}};
}

auto LowerRandomizeExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandomizeExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter outer(lowerer, steps.Frame());
  mir::CompilationUnit& unit = outer.Unit();
  std::optional<mir::LocalId> object;
  std::optional<mir::LocalId> problem;
  std::vector<hir::ExprId> listed;
  // What the call lists, in the order the objects its handles bring rank: a
  // class's call by where its class declares each, and a scope's call, whose
  // variables no class or structure declares, as it writes them (LRM
  // 18.5.13.1).
  std::vector<hir::ExprId> ranked;
  auto begun = std::visit(
      Overloaded{
          [&](const hir::RandomizedClassObject& target) -> diag::Result<void> {
            auto handle = ObjectArgument(outer, target.object);
            if (!handle) return std::unexpected(std::move(handle.error()));
            const mir::TypeId handle_type = outer.Block().Get(*handle).type;
            object = outer.Bind(handle_type, *handle);
            const BuiltinFn begin = std::visit(
                Overloaded{
                    [](const hir::DeclaredRandomVariables&) {
                      return BuiltinFn::kRandomizeObject;
                    },
                    [&](const hir::ListedRandomVariables& l) {
                      listed = l.variables;
                      ranked = listed;
                      std::ranges::stable_sort(ranked, {}, [&](hir::ExprId v) {
                        return DeclaredRank(outer, v);
                      });
                      return BuiltinFn::kRandomizeObjectListed;
                    }},
                target.variables);
            problem = outer.Bind(
                unit.builtins.constraint_problem,
                outer.Call(
                    begin,
                    {outer.Block().ReadLocal(*object, handle_type),
                     outer.Block().Add(
                         BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()))},
                    unit.builtins.constraint_problem));
            return {};
          },
          [&](const hir::RandomizedScopeVariables& target)
              -> diag::Result<void> {
            listed = target.variables;
            ranked = listed;
            problem = outer.Bind(
                unit.builtins.constraint_problem,
                outer.Call(
                    BuiltinFn::kRandomizeScope,
                    {outer.Block().Add(
                        BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()))},
                    unit.builtins.constraint_problem));
            return {};
          }},
      call.target);
  if (!begun) return std::unexpected(std::move(begun.error()));

  WalkFrame within = steps.Frame().WithConstraintProblem(*problem);
  if (object.has_value()) {
    within = within.WithRandomizedObject(*object);
  }
  // The objects the call joins are fixed before the description is stated:
  // those the handles it lists name, and then what every object it has joined
  // reaches by its own handles.
  const ConstraintWriter joining(lowerer, within);
  if (auto r = ListHandles(joining, ranked); !r) {
    return std::unexpected(std::move(r.error()));
  }
  joining.Effect(BuiltinFn::kRandomizeReachObjects, {});
  // The description is stated again once what is chosen first is settled --
  // the sizes a constraint chose (LRM 18.5.7.1), the variables a function is
  // handed (LRM 18.5.11) -- with those held; a call choosing neither states it
  // once.
  mir::Block pass;
  const ConstraintWriter w(lowerer, within.WithBlock(&pass));
  if (auto r = ListValues(w, listed); !r) {
    return std::unexpected(std::move(r.error()));
  }
  w.Effect(BuiltinFn::kRandomizeConstrain, {});
  if (call.with.has_value()) {
    if (auto r = LowerConstraintInto(w, *call.with, std::nullopt); !r) {
      return std::unexpected(std::move(r.error()));
    }
  }
  const ConstraintWriter after(lowerer, within);
  after.Block().AppendStmt(
      mir::DoWhileStmt{
          .condition = after.Call(
              BuiltinFn::kRandomizeSettleFirst, {after.Problem()},
              unit.builtins.machine_bool),
          .scope = after.Block().AddScope(std::move(pass))});
  const mir::ExprId answer =
      after.Call(BuiltinFn::kRandomizeFinish, {after.Problem()}, result_type);
  return steps.Build(answer);
}

auto LowerRandModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeSetExpr& call) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto done = std::visit(
      Overloaded{
          [&](const hir::RandomVariableMode& m) -> diag::Result<mir::ExprId> {
            auto named = NameModeVariables(w, m.variable);
            if (!named) return std::unexpected(std::move(named.error()));
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            const mir::TypeId on_type = w.Block().Get(*on).type;
            const mir::LocalId held = w.Bind(on_type, *on);
            // Each call but the last is a statement; the last is the value
            // the call expression answers.
            std::optional<mir::ExprId> set;
            for (const NamedModeVariable& variable : *named) {
              if (set.has_value()) {
                w.Block().AppendStmt(mir::ExprStmt{.expr = *set});
              }
              set = w.Call(
                  BuiltinFn::kRandModeSet,
                  {variable.declared, variable.positions,
                   w.Block().ReadLocal(held, on_type)},
                  w.Unit().builtins.void_type);
            }
            return *set;
          },
          [&](const hir::ObjectModes& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kObjectRandModeSet, {*object, *on},
                w.Unit().builtins.void_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

auto LowerRandModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto named = NameModeVariables(w, call.target.variable);
  if (!named) return std::unexpected(std::move(named.error()));
  // The value form names one variable (LRM 18.8), which the front end checks.
  const NamedModeVariable& variable = named->front();
  return steps.Build(w.Call(
      BuiltinFn::kRandModeGet, {variable.declared, variable.positions},
      result_type));
}

auto RandomPartsOf(
    const hir::CompilationUnit& hir, hir::TypeId type,
    support::RandomQualifier random) -> std::vector<RandomPart> {
  std::vector<RandomPart> parts;
  const auto walk = [&](const auto& self, RandomPart part) -> void {
    const auto* structure_type =
        hir.types.Get(part.type).As<hir::UnpackedStructType>();
    if (structure_type == nullptr) {
      parts.push_back(std::move(part));
      return;
    }
    const hir::UnpackedStructDefinition& structure =
        hir.DefinitionOf(*structure_type);
    for (std::uint32_t i = 0; i < structure.fields.size(); ++i) {
      const hir::UnpackedAggregateField& member = structure.fields[i];
      if (!support::IsRandom(member.random)) {
        continue;
      }
      RandomPart inner{
          .members = part.members,
          .type = member.type,
          .random = member.random};
      inner.members.push_back(base::ComponentIndex{.value = i});
      self(self, std::move(inner));
    }
  };
  walk(walk, RandomPart{.members = {}, .type = type, .random = random});
  return parts;
}

auto PathToPart(
    UnitLowerer& unit_lowerer, mir::Builder block, AccessPath variable,
    hir::TypeId type, const RandomPart& part) -> AccessPath {
  const hir::CompilationUnit& hir = unit_lowerer.Hir();
  for (const base::ComponentIndex member : part.members) {
    const hir::Type& structure = hir.types.Get(type);
    type = hir.DefinitionOf(structure.Get<hir::UnpackedStructType>())
               .fields[member.value]
               .type;
    variable = DescendInto(
        std::move(variable), MemberStep(
                                 unit_lowerer, block, structure, member,
                                 unit_lowerer.TranslateType(type)));
  }
  return variable;
}

auto HoldsHandles(const hir::TypePool& types, hir::TypeId type) -> bool {
  const hir::Type& chosen = types.Get(ChosenValueType(types, type));
  return chosen.Is<hir::ClassHandleType>() ||
         chosen.Is<hir::ImportedClassHandleType>();
}

void AppendRandomWalk(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::function<mir::ExprId()>& problem, support::BuiltinFn begin,
    std::vector<mir::ExprId> begin_operands, const NamedReference& variable) {
  begin_operands.insert(begin_operands.begin(), problem());
  begin_operands.push_back(variable.Reference(block));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = begin}, std::move(begin_operands),
                  unit.builtins.void_type))});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(RandomWalkStep(
              unit, block, variable.Reference(block), problem(),
              variable.type))});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeBuiltinCall(
                  unit, block.Body(), support::BuiltinFn::kRandomWalkEnd,
                  std::nullopt, {problem()}, unit.builtins.void_type))});
}

auto ChosenMembers(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type)
    -> std::optional<mir::ExprId> {
  const mir::TypeId value = unit_lowerer.TranslateType(
      ChosenValueType(unit_lowerer.Hir().types, type));
  if (!unit_lowerer.Unit().types.Get(value).Is<mir::EnumType>()) {
    return std::nullopt;
  }
  return mir::BuildEnumMemberTable(unit_lowerer.Unit(), block, value);
}

auto StaticConstraintModeKey(
    const hir::CompilationUnit& unit, hir::ClassId introducer,
    std::string_view block) -> std::string {
  const hir::ClassKey& key = unit.classes.KeyOf(introducer);
  return std::format(
      "{}::{}::{}", key.unit_name, support::DisplayOf(key.class_path), block);
}

auto LowerConstraintModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeSetExpr& call) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  const mir::TypeId void_type = w.Unit().builtins.void_type;
  auto done = std::visit(
      Overloaded{
          [&](const hir::ConstraintBlockMode& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kConstraintModeSet,
                {*object, StringArgument(w, m.name), *on}, void_type);
          },
          [&](const hir::StaticConstraintBlockMode& m)
              -> diag::Result<mir::ExprId> {
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kStaticConstraintModeSet,
                {StringArgument(w, StaticKey(w, m)), *on}, void_type);
          },
          [&](const hir::ObjectModes& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kObjectConstraintModeSet, {*object, *on}, void_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

auto LowerConstraintModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto done = std::visit(
      Overloaded{
          [&](const hir::ConstraintBlockMode& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            return w.Call(
                BuiltinFn::kConstraintModeGet,
                {*object, StringArgument(w, m.name)}, result_type);
          },
          [&](const hir::StaticConstraintBlockMode& m)
              -> diag::Result<mir::ExprId> {
            return w.Call(
                BuiltinFn::kStaticConstraintModeGet,
                {StringArgument(w, StaticKey(w, m))}, result_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

}  // namespace lyra::lowering::hir_to_mir
