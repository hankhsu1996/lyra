#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/loop_preheader.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/flow.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A dimension whose indices its declaration fixes (LRM 7.4): they run from
// `left` to `right`, in whichever direction that is.
struct DeclaredRange {
  std::int64_t left = 0;
  std::int64_t right = 0;
};

// A dimension whose indices are 0 up to a count the running program holds: a
// dynamic array's or a queue's size (LRM 7.5, 7.10), a string's length (LRM
// 6.16). `count_entry` is what answers with it.
struct CountedWhileRunning {
  support::BuiltinFn count_entry;
};

// A dimension whose indices are the keys an associative array holds (LRM 7.8),
// visited in the order its index type keeps them.
struct KeysHeld {};

using IndexSet = std::variant<DeclaredRange, CountedWhileRunning, KeysHeld>;

// One dimension of an iterated type: the indices it has, and the type of one
// element of it, absent where the type names none -- a character of a string,
// a bit of an integral type that is no array.
struct Dimension {
  IndexSet indices;
  std::optional<hir::TypeId> element;
};

// The outermost dimension of `type` as a `foreach` iterates it (LRM 12.7.3).
// An integral type that is no array is iterated as the vector of bits it is
// (LRM 6.11.1), numbered from its most significant bit down to 0.
auto DimensionOf(const UnitLowerer& unit_lowerer, hir::TypeId type)
    -> Dimension {
  const auto whole_vector = [&] -> Dimension {
    const std::uint64_t width = unit_lowerer.Unit()
                                    .types.Get(unit_lowerer.TranslateType(type))
                                    .Integral()
                                    .bit_width;
    return Dimension{
        .indices =
            DeclaredRange{
                .left = static_cast<std::int64_t>(width) - 1, .right = 0},
        .element = std::nullopt};
  };
  const auto none = [] -> Dimension {
    throw InternalError(
        "DimensionOf: a foreach names a variable for a dimension its array "
        "does not have, which the front end rejects (LRM 12.7.3)");
  };
  return unit_lowerer.Hir().types.Get(type).Visit(
      Overloaded{
          [&](const hir::PackedArrayType& t) {
            return Dimension{
                .indices =
                    DeclaredRange{.left = t.dim.left, .right = t.dim.right},
                .element = t.element_type};
          },
          [&](const hir::UnpackedArrayType& t) {
            return Dimension{
                .indices =
                    DeclaredRange{.left = t.dim.left, .right = t.dim.right},
                .element = t.element_type};
          },
          [&](const hir::DynamicArrayType& t) {
            return Dimension{
                .indices =
                    CountedWhileRunning{
                        .count_entry = support::BuiltinFn::kSize},
                .element = t.element_type};
          },
          [&](const hir::QueueType& t) {
            return Dimension{
                .indices =
                    CountedWhileRunning{
                        .count_entry = support::BuiltinFn::kSize},
                .element = t.element_type};
          },
          [&](const hir::AssociativeArrayType& t) {
            return Dimension{.indices = KeysHeld{}, .element = t.element_type};
          },
          [&](const hir::StringType&) {
            return Dimension{
                .indices =
                    CountedWhileRunning{
                        .count_entry = support::BuiltinFn::kLen},
                .element = std::nullopt};
          },
          [&](const hir::PackedStructType&) { return whole_vector(); },
          [&](const hir::PackedUnionType&) { return whole_vector(); },
          [&](const hir::EnumType&) { return whole_vector(); },
          [&](const hir::ScalarBitType&) { return none(); },
          [&](const hir::UnpackedStructType&) { return none(); },
          [&](const hir::UnpackedUnionType&) { return none(); },
          [&](const hir::WildcardIndexType&) { return none(); },
          [&](const hir::EventType&) { return none(); },
          [&](const hir::RealType&) { return none(); },
          [&](const hir::ShortRealType&) { return none(); },
          [&](const hir::RealTimeType&) { return none(); },
          [&](const hir::ChandleType&) { return none(); },
          [&](const hir::ClassHandleType&) { return none(); },
          [&](const hir::ImportedClassHandleType&) { return none(); },
          [&](const hir::WeakHandleType&) { return none(); },
          [&](const hir::CovergroupHandleType&) { return none(); },
          [&](const hir::UnitObjectType&) { return none(); },
          [&](const hir::UnitObjectsType&) { return none(); },
          [&](const hir::VirtualInterfaceType&) { return none(); },
          [&](const hir::NullType&) { return none(); },
          [&](const hir::DynamicType&) { return none(); },
          [&](const hir::VoidType&) { return none(); }});
}

// Whether iterating the dimension reads the array while the program runs.
auto ReadsTheArray(const IndexSet& indices) -> bool {
  return std::visit(
      Overloaded{
          [](const DeclaredRange&) { return false; },
          [](const CountedWhileRunning&) { return true; },
          [](const KeysHeld&) { return true; }},
      indices);
}

// One iterated dimension: how many dimensions of the array lie above it,
// iterated or not, the type it is the outermost dimension of, and its loop
// variable. `element_type` is the type of one element of the dimension, absent
// where the iterated type names none.
struct Level {
  std::size_t position = 0;
  hir::TypeId container;
  std::optional<mir::TypeId> element_type;
  hir::ProceduralVarId var;
};

// A `foreach` while its loops are built: the iterated dimensions outermost
// first, and the array as a path settled in the implicit block around the
// loops (LRM 12.7.3), absent where no dimension reads the array while the
// program runs. `leaves` is the outermost loop, which a `break` in the body
// names to leave every dimension (LRM 12.8).
struct Nest {
  ExprLowerer* lowerer = nullptr;
  const ForeachPass* pass = nullptr;
  std::vector<Level> levels;
  std::optional<SettledPath> array;
  BreakTarget* leaves = nullptr;
};

// What one pass runs, lowered into a scope of its own.
auto LowerBody(const Nest& nest, const WalkFrame& frame)
    -> diag::Result<mir::Block> {
  return (*nest.pass)(frame, *nest.leaves);
}

// The loop variable of `level`, as the path to the storage its declaration gave
// it, named in the frame's block. The path evaluates nothing.
auto IndexPath(const Nest& nest, const WalkFrame& frame, const Level& level)
    -> AccessPath {
  return AccessPath{
      .owner = frame.Builder().Add(
          LowerProceduralVarRefExpr(*nest.lowerer, frame, level.var)),
      .descent = {}};
}

// The value the level at `depth` iterates, read in the frame's block: the array
// itself for the outermost dimension, and for one inside it the element the
// enclosing loop variables select. It is read where the level's loop stands,
// inside every enclosing loop, which is what gives each row of a jagged array
// its own bound.
auto IteratedValue(const Nest& nest, const WalkFrame& frame, std::size_t depth)
    -> mir::ExprId {
  UnitLowerer& unit_lowerer = nest.lowerer->Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  if (!nest.array.has_value() || nest.levels[depth].position != depth) {
    throw InternalError(
        "IteratedValue: a dimension read while the program runs lies under a "
        "dimension the foreach skips, which leaves no index to reach it by "
        "and which the front end rejects (LRM 12.7.3)");
  }
  AccessPath reached = NamedIn(unit, *nest.array, block);
  for (std::size_t outer = 0; outer < depth; ++outer) {
    const Level& enclosing = nest.levels[outer];
    if (!enclosing.element_type.has_value()) {
      throw InternalError(
          "IteratedValue: a dimension with another inside it has elements");
    }
    const mir::ExprId index =
        PathValue(unit, block, IndexPath(nest, frame, enclosing));
    reached = DescendInto(
        std::move(reached), ElementStep(
                                unit_lowerer, block, enclosing.container, index,
                                *enclosing.element_type));
  }
  return PathValue(unit, block, reached);
}

// The loop of the level at `depth`, standing in the frame's block: its body is
// the loop of the level inside it, and the innermost level's body is the
// source's own. A count the loop samples ahead of itself is appended to that
// block, whose statements therefore run before the returned loop. Only the
// outermost loop is one a break may name.
auto BuildLevelLoopStmt(
    const Nest& nest, const WalkFrame& frame, std::size_t depth)
    -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();

  mir::Block pass;
  mir::Builder pass_builder = block.Into(pass);
  if (depth + 1 == nest.levels.size()) {
    auto body = LowerBody(nest, frame);
    if (!body) return std::unexpected(std::move(body.error()));
    pass = *std::move(body);
  } else {
    auto inner = BuildLevelLoopStmt(nest, frame.WithBlock(&pass), depth + 1);
    if (!inner) return std::unexpected(std::move(inner.error()));
    pass_builder.AppendStmt(*std::move(inner));
  }
  const mir::BlockId body_scope = block.AddScope(std::move(pass));
  const std::optional<mir::LabelId> break_label =
      depth == 0 ? nest.leaves->Label() : std::nullopt;

  const Level& level = nest.levels[depth];
  return BuildDimensionLoopStmt(
      nest.lowerer->Owner(), frame, level.container,
      [&](const WalkFrame& at) { return IteratedValue(nest, at, depth); },
      [&](const WalkFrame& at) { return IndexPath(nest, at, level); },
      body_scope, break_label);
}

}  // namespace

auto ForeachReadsArray(
    const UnitLowerer& unit_lowerer, hir::TypeId type,
    std::span<const std::optional<hir::ProceduralVarId>> loop_vars) -> bool {
  std::optional<hir::TypeId> iterated = type;
  for (const std::optional<hir::ProceduralVarId>& var : loop_vars) {
    if (!iterated.has_value()) {
      return false;
    }
    const Dimension dimension = DimensionOf(unit_lowerer, *iterated);
    if (var.has_value() && ReadsTheArray(dimension.indices)) {
      return true;
    }
    iterated = dimension.element;
  }
  return false;
}

auto IndexTypeOf(const UnitLowerer& unit_lowerer, hir::TypeId type)
    -> std::optional<mir::TypeId> {
  const auto* associative =
      unit_lowerer.Hir().types.Get(type).As<hir::AssociativeArrayType>();
  if (associative == nullptr) {
    return unit_lowerer.Unit().builtins.int_type;
  }
  if (unit_lowerer.Hir()
          .types.Get(associative->key_type)
          .Is<hir::WildcardIndexType>()) {
    return std::nullopt;
  }
  return unit_lowerer.TranslateType(associative->key_type);
}

auto BuildDimensionLoopStmt(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::TypeId type,
    const std::function<mir::ExprId(const WalkFrame&)>& value,
    const std::function<AccessPath(const WalkFrame&)>& index,
    mir::BlockId body_scope, std::optional<mir::LabelId> break_label)
    -> mir::Stmt {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const DeclaredRange& range) {
            return BuildRangeLoopStmt(
                unit, block, index(frame), range.left, range.right, body_scope,
                break_label);
          },
          [&](const CountedWhileRunning& counted) {
            // The bound is read once, on entry to the dimension, the way a
            // repeat-loop's count is (LRM 12.7.3).
            const mir::ExprId count = block.Add(BuildBuiltinMethodCall(
                unit, block, counted.count_entry, value(frame), {},
                unit.builtins.int_type));
            return BuildCountingLoopStmt(
                unit, frame, block, count, index(frame), body_scope,
                break_label);
          },
          // The key each step visits is left where `index` names, which the
          // traversal writes (LRM 7.9.4).
          [&](const KeysHeld&) {
            const std::optional<mir::TypeId> key_type =
                IndexTypeOf(unit_lowerer, type);
            if (!key_type.has_value()) {
              throw InternalError(
                  "BuildDimensionLoopStmt: an array whose index is a wildcard "
                  "has no indices a loop visits (LRM 7.8.1)");
            }
            return BuildKeyLoopStmt(
                unit, frame, value, index, *key_type, body_scope, break_label);
          }},
      DimensionOf(unit_lowerer, type).indices);
}

auto BuildHoldsIndexExpr(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::TypeId type,
    const AccessPath& array, mir::ExprId index) -> mir::ExprId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const auto literal = [&](std::int64_t value) {
    return mir::BuildMachineIntLiteral(unit, block, value);
  };
  return std::visit(
      Overloaded{
          [&](const DeclaredRange& range) {
            return BuildPositionWithin(
                unit, block, index, literal(std::min(range.left, range.right)),
                literal(std::max(range.left, range.right) + 1));
          },
          [&](const CountedWhileRunning& counted) {
            return BuildPositionWithin(
                unit, block, index, literal(0),
                BuildToInt64Call(
                    unit, block,
                    block.Add(BuildBuiltinMethodCall(
                        unit, block, counted.count_entry,
                        PathValue(unit, block, array), {},
                        unit.builtins.int_type))));
          },
          // The key asked is the index as an element select hands it, so one
          // holding x or z names no entry (LRM 7.8.4).
          [&](const KeysHeld&) {
            const mir::ExprId held = PathValue(unit, block, array);
            const mir::TypeId key =
                unit.types.Get(block.Get(held).type).IndexType().value();
            return ReduceToCondition(
                unit, block,
                block.Add(BuildBuiltinMethodCall(
                    unit, block, support::BuiltinFn::kExists, held,
                    {AsIndexExpression(unit, block, index, key)},
                    unit.builtins.int_type)));
          }},
      DimensionOf(unit_lowerer, type).indices);
}

auto BuildAbsentElementExpr(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::TypeId type,
    const AccessPath& array, mir::TypeId element) -> mir::ExprId {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId element_default =
      block.Add(BuildDefaultValueExpr(unit, block, element));
  return std::visit(
      Overloaded{
          [&](const DeclaredRange&) { return element_default; },
          [&](const CountedWhileRunning&) { return element_default; },
          [&](const KeysHeld&) {
            const mir::TypeId pointer = mir::BorrowedPointerTo(
                unit.types, element, support::Mutability::kReadOnly);
            std::optional<mir::Expr> asked = mir::ContainerOperationCall(
                unit, block, support::BuiltinFn::kAssocStatedDefault,
                PathAsPlace(unit, block, array), {}, pointer);
            if (!asked.has_value()) {
              throw InternalError(
                  "BuildAbsentElementExpr: an associative array without the "
                  "default a `default:` clause gives it");
            }
            const mir::ExprId stated =
                EvaluatedOnce(frame, block.Add(*std::move(asked)));
            const std::array given{mir::SelectedValue{
                .selected = BuildConditionNot(
                    unit, block, BuildIsNull(unit, block, stated)),
                .value = block.AsValue(
                    unit.types, block.Deref(unit.types, stated, element))}};
            return BuildSelectionChain(block, given, element_default, element);
          }},
      DimensionOf(unit_lowerer, type).indices);
}

auto LowerForeachStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::ForeachStmt& f)
    -> diag::Result<mir::Stmt> {
  const auto pass = [&](const WalkFrame& at, BreakTarget& leaves) {
    LoopPreheader preheader(at.Builder().Body());
    return LowerStmtIntoChildScope(
        process, at.WithLoop(leaves, preheader), f.body);
  };
  return LowerForeachLoops(
      process, std::move(frame), f.array, f.loop_vars, pass);
}

auto LowerForeachLoops(
    ExprLowerer& lowerer, WalkFrame frame, hir::ExprId array_id,
    std::span<const std::optional<hir::ProceduralVarId>> loop_vars_listed,
    const ForeachPass& pass) -> diag::Result<mir::Stmt> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::Expr& array = lowerer.HirExprs().Get(array_id);

  std::vector<Level> levels;
  std::optional<hir::TypeId> iterated = array.type;
  for (std::size_t position = 0; position < loop_vars_listed.size();
       ++position) {
    if (!iterated.has_value()) {
      throw InternalError(
          "LowerForeachLoops: a foreach lists more dimensions than its array "
          "has, which the front end rejects (LRM 12.7.3)");
    }
    const hir::TypeId container = *iterated;
    const Dimension dimension = DimensionOf(unit_lowerer, container);
    iterated = dimension.element;
    if (!loop_vars_listed[position].has_value()) {
      continue;
    }
    const hir::ProceduralVarId var = *loop_vars_listed[position];
    levels.push_back(
        Level{
            .position = position,
            .container = container,
            .element_type = dimension.element.has_value()
                                ? std::optional{unit_lowerer.TranslateType(
                                      *dimension.element)}
                                : std::nullopt,
            .var = var});
  }

  mir::Block wrapper;
  mir::Builder wrapper_builder(wrapper, frame.span);
  const WalkFrame wrapper_frame = frame.WithBlock(&wrapper);

  // LRM 12.7.3 makes each loop variable a variable of the implicit block around
  // the loop, so each is declared where that block is entered, ahead of every
  // loop, the way any variable a block declares is. One a detached fork branch
  // still reads after the loop ends is promoted as any such variable is (LRM
  // 6.21).
  std::vector<hir::ProceduralVarId> loop_vars;
  loop_vars.reserve(levels.size());
  for (const Level& level : levels) {
    loop_vars.push_back(level.var);
  }
  OpenActivationScope(lowerer, wrapper_frame, loop_vars);
  for (const hir::ProceduralVarId var : loop_vars) {
    auto declared = LowerVarDeclaration(lowerer, wrapper_frame, var);
    if (!declared) return std::unexpected(std::move(declared.error()));
    wrapper_builder.AppendStmt(*std::move(declared));
  }

  // The source names the array once, so what reaching it computes is evaluated
  // once, ahead of every loop, and each dimension that reads it names the
  // result.
  std::optional<SettledPath> settled_array;
  if (ForeachReadsArray(unit_lowerer, array.type, loop_vars_listed)) {
    auto base = EvaluateSelectedBase(lowerer, wrapper_frame, array_id);
    if (!base) return std::unexpected(std::move(base.error()));
    settled_array = std::move(base->path);
  }

  BreakTarget leaves(*frame.bindings);
  const Nest nest{
      .lowerer = &lowerer,
      .pass = &pass,
      .levels = std::move(levels),
      .array = std::move(settled_array),
      .leaves = &leaves};

  if (nest.levels.empty()) {
    // A list naming no variable iterates no dimension, so the body runs once.
    // It is still the body of a loop, which is what a `break` or a `continue`
    // written in it binds to (LRM 12.8).
    auto body = LowerBody(nest, wrapper_frame);
    if (!body) return std::unexpected(std::move(body.error()));
    const mir::BlockId body_scope = wrapper_builder.AddScope(*std::move(body));
    wrapper_builder.AppendStmt(BuildCountingLoopStmt(
        unit, wrapper_frame, wrapper_builder,
        mir::BuildIntLiteral(unit, wrapper_builder, 1),
        wrapper_frame.bindings->DeclareAnonymous(unit.builtins.int_type),
        body_scope, leaves.Label()));
  } else {
    auto outermost = BuildLevelLoopStmt(nest, wrapper_frame, 0);
    if (!outermost) return std::unexpected(std::move(outermost.error()));
    wrapper_builder.AppendStmt(*std::move(outermost));
  }

  const mir::BlockId scope = frame.Builder().AddScope(std::move(wrapper));
  return mir::Stmt{.data = mir::BlockStmt{.scope = scope}};
}

}  // namespace lyra::lowering::hir_to_mir
