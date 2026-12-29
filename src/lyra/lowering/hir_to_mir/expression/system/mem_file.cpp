#include "lyra/lowering/hir_to_mir/expression/system/mem_file.hpp"

#include <expected>
#include <format>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/operand.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The ranges of a fixed-size memory's dimensions `dims`, highest first.
auto RangesOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const hir::UnpackedRange> dims,
    const std::optional<SliceIndices>& slice) -> mir::ExprId {
  const auto range = [&](const hir::UnpackedRange& dim) {
    return mir::DimensionRange{
        .left = mir::BuildMachineIntLiteral(unit, block, dim.left),
        .right = mir::BuildMachineIntLiteral(unit, block, dim.right),
        .direction = dim.Direction()};
  };
  const hir::UnpackedRange& highest = dims.front();
  // A slice runs the way the array it is taken from does, which its zero-based
  // type keeps (LRM 7.4.5); a slice of one element reads the same either way.
  std::vector<mir::DimensionRange> ranges{
      slice.has_value() ? mir::DimensionRange{
                              .left = slice->left,
                              .right = slice->right,
                              .direction = highest.Direction()}
                        : range(highest)};
  for (const hir::UnpackedRange& below : dims.subspan(1)) {
    ranges.push_back(range(below));
  }
  return mir::BuildDimensionRanges(unit, block, ranges);
}

}  // namespace

auto DescribeMemory(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type,
    const std::optional<SliceIndices>& slice, std::string_view task,
    source::SpanId span) -> diag::Result<MemoryDescription> {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const auto not_a_memory = [&]() -> diag::Result<MemoryDescription> {
    throw InternalError(
        std::format(
            "{} reached lowering with a target that is no memory", task));
  };
  const auto of_no_declared_range = [&](hir::TypeId element) {
    return MemoryDescription{
        .element = element,
        .dimensions = 1,
        .ranges = mir::BuildDimensionRanges(unit, block, {}),
        .index_width = std::nullopt};
  };
  return unit_lowerer.Hir().types.Get(type).Visit(
      Overloaded{
          [&](const hir::UnpackedArrayType&)
              -> diag::Result<MemoryDescription> {
            // Every dimension's indices ride in one operand, highest dimension
            // first, so the runtime traverses row-major by ascending address
            // (LRM 21.4.3) and a one-dimensional memory is the one-dimension
            // case of the same traversal.
            const hir::UnpackedShape shape =
                hir::UnpackedShapeOf(unit_lowerer.Hir().types, type);
            return MemoryDescription{
                .element = shape.element_type,
                .dimensions = shape.dims.size(),
                .ranges = RangesOf(unit, block, shape.dims, slice),
                .index_width = std::nullopt};
          },
          [&](const hir::DynamicArrayType& d)
              -> diag::Result<MemoryDescription> {
            return of_no_declared_range(d.element_type);
          },
          [&](const hir::QueueType& q) -> diag::Result<MemoryDescription> {
            return of_no_declared_range(q.element_type);
          },
          [&](const hir::AssociativeArrayType& a)
              -> diag::Result<MemoryDescription> {
            // LRM 21.4.1: an associative memory is addressed by its index, of
            // the integral type it declares. A wildcard index (LRM 7.8.1)
            // declares none.
            const mir::Type& key =
                unit.types.Get(unit_lowerer.TranslateType(a.key_type));
            if (!key.IsIntegral()) {
              return diag::Fail(
                  span, diag::DiagCode::kUnsupportedSubroutineArgument,
                  "'{}' with an associative array that declares no integral "
                  "index type is not yet supported",
                  task);
            }
            // An address of a memory task has at most 64 bits.
            if (key.Integral().bit_width > 64) {
              return diag::Fail(
                  span, diag::DiagCode::kUnsupportedSubroutineArgument,
                  "'{}' with an associative array whose index type is wider "
                  "than 64 bits is not yet supported",
                  task);
            }
            MemoryDescription keyed = of_no_declared_range(a.element_type);
            keyed.index_width = key.Integral().bit_width;
            return keyed;
          },
          // LRM 21.4 / 21.5 name a memory as an array of integral elements, and
          // the front end refuses a task given any other form.
          [&](const hir::ScalarBitType&) { return not_a_memory(); },
          [&](const hir::PackedArrayType&) { return not_a_memory(); },
          [&](const hir::PackedStructType&) { return not_a_memory(); },
          [&](const hir::PackedUnionType&) { return not_a_memory(); },
          [&](const hir::EnumType&) { return not_a_memory(); },
          [&](const hir::UnpackedStructType&) { return not_a_memory(); },
          [&](const hir::UnpackedUnionType&) { return not_a_memory(); },
          [&](const hir::WildcardIndexType&) { return not_a_memory(); },
          [&](const hir::StringType&) { return not_a_memory(); },
          [&](const hir::EventType&) { return not_a_memory(); },
          [&](const hir::RealType&) { return not_a_memory(); },
          [&](const hir::ShortRealType&) { return not_a_memory(); },
          [&](const hir::RealTimeType&) { return not_a_memory(); },
          [&](const hir::ChandleType&) { return not_a_memory(); },
          [&](const hir::ClassHandleType&) { return not_a_memory(); },
          [&](const hir::ImportedClassHandleType&) { return not_a_memory(); },
          [&](const hir::WeakHandleType&) { return not_a_memory(); },
          [&](const hir::CovergroupHandleType&) { return not_a_memory(); },
          [&](const hir::UnitObjectType&) { return not_a_memory(); },
          [&](const hir::UnitObjectsType&) { return not_a_memory(); },
          [&](const hir::VirtualInterfaceType&) { return not_a_memory(); },
          [&](const hir::NullType&) { return not_a_memory(); },
          [&](const hir::DynamicType&) { return not_a_memory(); },
          [&](const hir::VoidType&) { return not_a_memory(); },
      });
}

template <ExprLowerer Lowerer>
auto BuildMemoryAddresses(
    Lowerer& lowerer, const WalkFrame& frame, const MemoryDescription& memory,
    std::span<const hir::ExprId> named) -> diag::Result<mir::ExprId> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId address_type = mir::PositionType(unit.types);
  std::vector<mir::ExprId> addresses;
  addresses.reserve(named.size());
  for (const hir::ExprId id : named) {
    auto lowered = lowerer.LowerExpr(lowerer.HirExprs().Get(id), frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    const mir::ExprId index = block.Add(*std::move(lowered));
    if (!memory.index_width.has_value()) {
      addresses.push_back(BuildOrdinalPosition(unit, block, index));
      continue;
    }
    // The index type may have no x of its own to keep.
    const mir::TypeId index_bits = mir::PackedVectorOf(
        unit.types, *memory.index_width, mir::IntegralStateKind::kFourState);
    addresses.push_back(ConvertToType(
        unit, block, ConvertToType(unit, block, index, index_bits),
        address_type));
  }
  return mir::BuildMachineArray(
      unit, block, address_type, std::move(addresses));
}

template auto BuildMemoryAddresses(
    ProcessLowerer&, const WalkFrame&, const MemoryDescription&,
    std::span<const hir::ExprId>) -> diag::Result<mir::ExprId>;
template auto BuildMemoryAddresses(
    const StructuralScopeLowerer&, const WalkFrame&, const MemoryDescription&,
    std::span<const hir::ExprId>) -> diag::Result<mir::ExprId>;

template <ExprLowerer Lowerer>
auto NameMemory(
    Lowerer& lowerer, const WalkFrame& frame, const hir::Expr& memory)
    -> diag::Result<NamedMemory> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const auto* sel = std::get_if<hir::RangeSelectExpr>(&memory.data);
  if (sel != nullptr &&
      unit_lowerer.Hir().types.Get(memory.type).Is<hir::UnpackedArrayType>()) {
    return LowerHirArraySliceWithIndices(
        lowerer, frame, *sel, unit_lowerer.TranslateType(memory.type));
  }
  auto path = lowerer.LowerAccessPath(memory, frame);
  if (!path) return std::unexpected(std::move(path.error()));
  return NamedMemory{.path = *std::move(path), .slice = std::nullopt};
}

template auto NameMemory(ProcessLowerer&, const WalkFrame&, const hir::Expr&)
    -> diag::Result<NamedMemory>;
template auto NameMemory(
    const StructuralScopeLowerer&, const WalkFrame&, const hir::Expr&)
    -> diag::Result<NamedMemory>;

auto MemoryWriteTarget(
    const UnitLowerer& unit_lowerer, AccessPath path, const hir::Expr& memory)
    -> Lvalue {
  return Lvalue{
      .form = std::move(path),
      .type = unit_lowerer.TranslateType(memory.type),
      .source_type = memory.type,
      .span = memory.span};
}

auto LowerMemFileSystemSubroutineCallStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call,
    const support::MemFileSystemSubroutineInfo& info)
    -> diag::Result<mir::Stmt> {
  auto& unit_lowerer = process.Owner();
  auto& unit = unit_lowerer.Unit();
  const auto& hir_proc = process.HirBody();
  const bool is_store = info.direction == support::MemFileDirection::kStore;
  const bool is_binary = info.base == 2U;
  const std::string_view task = [&]() -> std::string_view {
    if (is_store) return is_binary ? "$writememb" : "$writememh";
    return is_binary ? "$readmemb" : "$readmemh";
  }();

  // LRM 21.4 / 21.5: arg[0] is the file name, arg[1] the memory, arg[2] /
  // arg[3] the optional start / finish addresses.
  const std::vector<hir::ExprId> head = RequiredLeadingOperands(call, 2);
  const auto& mem_hir = hir_proc.exprs.Get(head[1]);

  BlockBuilder steps(frame);
  const WalkFrame& step_frame = steps.Frame();
  mir::Builder body = steps.Body();

  auto name_or = BuildStringOperand(process, step_frame, head[0]);
  if (!name_or) return std::unexpected(std::move(name_or.error()));

  auto memory = NameMemory(process, step_frame, mem_hir);
  if (!memory) return std::unexpected(std::move(memory.error()));
  auto described = DescribeMemory(
      unit_lowerer, body, mem_hir.type, memory->slice, task, mem_hir.span);
  if (!described) return std::unexpected(std::move(described.error()));

  // A word is a single packed vector (LRM 21.4.1 / 21.5.1): a bit vector, or a
  // packed struct / union / enum. The front end also accepts a memory of
  // several dimensions with one of variable size, whose words are then arrays.
  const mir::TypeId elem_mir = unit_lowerer.TranslateType(described->element);
  if (!unit.types.Get(elem_mir).IsIntegral()) {
    return diag::Fail(
        mem_hir.span, diag::DiagCode::kUnsupportedSubroutineArgument,
        "'{}' with a memory of more than one dimension, one of them not of "
        "fixed size, is not yet supported",
        task);
  }

  // A word of an enumerated memory is a member's value and nothing else (LRM
  // 21.4.2), so its load names the member list it reads the words as.
  const bool enumerated =
      !is_store && unit.types.Get(elem_mir).Is<mir::EnumType>();

  const std::optional<hir::ExprId> start = OptionalOperand(call, 2);
  const std::optional<hir::ExprId> finish = OptionalOperand(call, 3);
  std::vector<hir::ExprId> named;
  if (start.has_value()) {
    named.push_back(*start);
  }
  if (finish.has_value()) {
    if (!start.has_value()) {
      throw InternalError(
          std::format(
              "{} reached lowering with a finish address and no start, which "
              "the front end refuses",
              task));
    }
    named.push_back(*finish);
  }
  auto addresses = BuildMemoryAddresses(process, step_frame, *described, named);
  if (!addresses) return std::unexpected(std::move(addresses.error()));

  std::vector<mir::ExprId> operands;
  if (enumerated) {
    operands.push_back(mir::BuildEnumMemberTable(unit, body, elem_mir));
  }
  operands.push_back(*name_or);
  operands.push_back(described->ranges);
  operands.push_back(*addresses);
  operands.push_back(mir::BuildMachineIntLiteral(unit, body, info.base));

  // The words the task moves, which the memory's own code then reads or
  // writes.
  const support::BuiltinFn load = enumerated
                                      ? support::BuiltinFn::kReadEnumeratedMem
                                      : support::BuiltinFn::kReadMem;
  const mir::TypeId words_type =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kMemoryWords);
  const mir::LocalId words = DeclareLocal(
      step_frame,
      body.Add(BuildBuiltinMethodCall(
          unit, body, is_store ? support::BuiltinFn::kWriteMem : load,
          std::nullopt, std::move(operands), words_type)));
  const mir::TypeId mem_type = unit_lowerer.TranslateType(mem_hir.type);
  // The memory type's own code, entered on the memory, which a load writes
  // and a dump only reads, handed the words the task moves.
  const auto own_code = [&](support::BuiltinFn answers, mir::ExprId memory_at) {
    body.AppendStmt(
        mir::ExprStmt{
            .expr = body.Add(BuildBuiltinMethodCall(
                unit, body, answers, memory_at,
                {body.LocalPlace(words, words_type)},
                unit.builtins.void_type))});
  };
  if (is_store) {
    // A dump reads the memory as it is when the task runs, which a run of
    // elements the source selected is read into as an array of its own.
    own_code(
        support::BuiltinFn::kStoreWords,
        MaterializedTemporary(step_frame, PathValue(unit, body, memory->path)));
  } else {
    // A load's memory is read and then written (LRM 13.5, 21.4): a word the
    // file does not address keeps what it held, and the memory takes the
    // whole of what the load made through its own write.
    auto changed = ReadThenWrite(
        unit_lowerer, step_frame,
        MemoryWriteTarget(unit_lowerer, std::move(memory->path), mem_hir));
    if (!changed) return std::unexpected(std::move(changed.error()));
    const mir::LocalId loaded = DeclareLocal(step_frame, changed->incoming);
    own_code(support::BuiltinFn::kLoadWords, body.LocalPlace(loaded, mem_type));
    auto stored = AppendStores(
        unit_lowerer, step_frame, changed->lvalue,
        body.ReadLocal(loaded, mem_type));
    if (!stored) return std::unexpected(std::move(stored.error()));
  }

  return steps.BuildStatement();
}

}  // namespace lyra::lowering::hir_to_mir
