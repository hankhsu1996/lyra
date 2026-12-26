#include "lyra/lowering/hir_to_mir/expression/dpi_call.hpp"

#include <algorithm>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/foreign_export.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/class_definition.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/dpi_abi.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/range_direction.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The C type a scalar is presented as (LRM Annex H.7.4, Table H.1): an
// integer of the C width and signedness the SV type names, a machine float, a
// C string, or an untyped pointer. A 1-bit `svBit` or `svLogic` is an unsigned
// char.
auto ScalarRepresentationType(
    mir::CompilationUnit& unit, support::DpiScalarAbi abi) -> mir::TypeId {
  const auto machine_int = [&](mir::MachineIntWidth width,
                               mir::Signedness sign) {
    return unit.types.Intern(
        mir::Type{mir::MachineIntType{.width = width, .signedness = sign}});
  };
  switch (abi) {
    case support::DpiScalarAbi::kBitScalar:
    case support::DpiScalarAbi::kLogicScalar:
    case support::DpiScalarAbi::kByteUnsigned:
      return machine_int(mir::MachineIntWidth::k8, mir::Signedness::kUnsigned);
    case support::DpiScalarAbi::kByte:
      return machine_int(mir::MachineIntWidth::k8, mir::Signedness::kSigned);
    case support::DpiScalarAbi::kShortInt:
      return machine_int(mir::MachineIntWidth::k16, mir::Signedness::kSigned);
    case support::DpiScalarAbi::kShortIntUnsigned:
      return machine_int(mir::MachineIntWidth::k16, mir::Signedness::kUnsigned);
    case support::DpiScalarAbi::kInt:
      return machine_int(mir::MachineIntWidth::k32, mir::Signedness::kSigned);
    case support::DpiScalarAbi::kIntUnsigned:
      return machine_int(mir::MachineIntWidth::k32, mir::Signedness::kUnsigned);
    case support::DpiScalarAbi::kLongInt:
      return machine_int(mir::MachineIntWidth::k64, mir::Signedness::kSigned);
    case support::DpiScalarAbi::kLongIntUnsigned:
      return machine_int(mir::MachineIntWidth::k64, mir::Signedness::kUnsigned);
    case support::DpiScalarAbi::kReal:
      return unit.types.Intern(
          mir::Type{mir::MachineFloatType{.width = support::FloatWidth::k64}});
    case support::DpiScalarAbi::kShortReal:
      return unit.types.Intern(
          mir::Type{mir::MachineFloatType{.width = support::FloatWidth::k32}});
    case support::DpiScalarAbi::kString:
      return unit.builtins.machine_c_string;
    case support::DpiScalarAbi::kChandle:
      return mir::ErasedPointer(unit.types);
    case support::DpiScalarAbi::kVoid:
      return unit.builtins.void_type;
  }
  throw InternalError("ScalarRepresentationType: unknown DPI-C scalar ABI");
}

// One 32-bit group of a packed value in canonical form (LRM Annex H.10.1.2):
// a value-plane word for a 2-state value, a value and a control word for a
// 4-state one.
auto ChunkType(mir::CompilationUnit& unit, bool four_state) -> mir::TypeId {
  return mir::LibraryTypeOf(
      unit.types, four_state ? support::LibraryDecl::kDpiLogicChunk
                             : support::LibraryDecl::kDpiBitChunk);
}

auto RepresentationType(
    UnitLowerer& unit_lowerer, const support::DpiRepresentation& rep,
    std::optional<std::uint32_t> actual_width) -> mir::TypeId;

// The C type one element is presented as: its C scalar, its canonical groups
// -- as many as its width takes, which an open array's unsized packed
// dimension leaves to `actual_width` (Annex H.7.6) -- or the C structure of
// its members.
auto ElementRepresentationType(
    UnitLowerer& unit_lowerer, const support::DpiElement& element,
    std::optional<std::uint32_t> actual_width) -> mir::TypeId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  return std::visit(
      Overloaded{
          [&](support::DpiScalarAbi abi) {
            return ScalarRepresentationType(unit, abi);
          },
          [&](const support::DpiCanonical& canonical) {
            const std::optional<std::uint32_t> width =
                canonical.width.has_value() ? canonical.width : actual_width;
            if (!width.has_value()) {
              throw InternalError(
                  "ElementRepresentationType: a packed element's width is "
                  "stated by neither its formal nor its actual -- please "
                  "report this as a bug");
            }
            return mir::MachineArrayOf(
                unit.types, ChunkType(unit, canonical.four_state),
                support::CanonicalGroups(*width));
          },
          [&](const support::DpiStruct& structure) {
            std::vector<mir::TypeId> members;
            members.reserve(structure.members.size());
            for (const support::DpiRepresentation& member : structure.members) {
              members.push_back(
                  RepresentationType(unit_lowerer, member, std::nullopt));
            }
            return unit_lowerer.CStructureOf(structure, std::move(members));
          }},
      element);
}

// The C type a value is presented as (LRM Annex H.7): its element's, as a C
// array of each fixed-size unpacked dimension, the outermost outside.
auto RepresentationType(
    UnitLowerer& unit_lowerer, const support::DpiRepresentation& rep,
    std::optional<std::uint32_t> actual_width) -> mir::TypeId {
  mir::TypeId type =
      ElementRepresentationType(unit_lowerer, rep.element, actual_width);
  for (const support::DpiRange& dimension :
       std::views::reverse(rep.dimensions)) {
    type = mir::MachineArrayOf(
        unit_lowerer.Unit().types, type,
        static_cast<std::size_t>(dimension.Extent()));
  }
  return type;
}

// What a formal passed by reference points at (LRM Annex H.8.4, H.11.4): its
// representation, or the first element of it where that is a C array, as C
// adjusts a parameter declared as an array to a pointer to its element -- for
// a packed value its first canonical group (Annex H.11.3), for an array of
// two dimensions the first row.
auto ReferencedType(
    UnitLowerer& unit_lowerer, const support::DpiRepresentation& rep)
    -> mir::TypeId {
  if (!rep.dimensions.empty()) {
    support::DpiRepresentation row = rep;
    row.dimensions.erase(row.dimensions.begin());
    return RepresentationType(unit_lowerer, row, std::nullopt);
  }
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  return std::visit(
      Overloaded{
          [&](support::DpiScalarAbi abi) {
            return ScalarRepresentationType(unit, abi);
          },
          [&](const support::DpiCanonical& canonical) {
            return ChunkType(unit, canonical.four_state);
          },
          [&](const support::DpiStruct&) {
            return ElementRepresentationType(
                unit_lowerer, rep.element, std::nullopt);
          }},
      rep.element);
}

// The C scalar a formal passed by value is presented as. Only a small value is
// passed so (LRM Annex H.8.7), and a function's result is one (LRM 35.5.5).
auto ScalarAbiOf(const support::DpiRepresentation& rep)
    -> support::DpiScalarAbi {
  const std::optional<support::DpiScalarAbi> scalar = support::CScalarOf(rep);
  if (!scalar.has_value()) {
    throw InternalError(
        "ScalarAbiOf: a formal passed by value is no C scalar -- please report "
        "this as a bug");
  }
  return *scalar;
}

// The MIR type one foreign formal is declared with (LRM Annex H.8): a formal
// passed by value is its C scalar; one passed by reference a pointer to the
// first element of its representation, read-only for an `input` (Annex
// H.8.7), so a packed value's is `const svBitVecVal*`; an open array a handle.
auto ForeignBoundaryType(
    UnitLowerer& unit_lowerer, const hir::DpiParamAbi& param) -> mir::TypeId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  return std::visit(
      Overloaded{
          [&](const support::DpiByValue&) {
            return ScalarRepresentationType(
                unit, ScalarAbiOf(param.representation));
          },
          [&](const support::DpiByReference&) {
            return mir::BorrowedPointerTo(
                unit.types, ReferencedType(unit_lowerer, param.representation),
                support::DpiDirectionWritesBack(param.direction)
                    ? support::Mutability::kMutable
                    : support::Mutability::kReadOnly);
          },
          [&](const support::DpiByHandle&) {
            return mir::LibraryTypeOf(
                unit.types, support::LibraryDecl::kDpiOpenArrayHandle);
          }},
      param.passing);
}

// How long the foreign side may read what a value crosses as. Only a string
// crosses as storage of its own -- every other scalar is the number or the
// pointer itself -- so only a string's crossing reads it (LRM Annex H.8.10).
// An import's argument is lent for the foreign call, which is as long as the
// value it borrows from lives. A string an export hands back to its caller
// outlives the entry that made it, so the run keeps it until the import call
// that let the caller in returns.
enum class ForeignHold : std::uint8_t {
  kForTheCall,
  kUntilTheImportReturns,
};

// The C scalar `sv` is presented as (LRM Annex H.7.4). An integral value
// yields its widest machine integer, narrowed to the C width by a machine
// cast; a real or a shortreal yields its native floating value; a string
// yields a NUL-terminated C string the foreign side may read for as long as
// `hold` says, which for the call is the string `sv` names; a chandle yields
// the address it holds.
auto ToScalarRepresentation(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId sv,
    support::DpiScalarAbi abi, ForeignHold hold) -> mir::ExprId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::TypeId scalar = ScalarRepresentationType(unit, abi);
  const auto value = [&] { return block.AsValue(unit.types, sv); };
  switch (abi) {
    case support::DpiScalarAbi::kBitScalar:
    case support::DpiScalarAbi::kByte:
    case support::DpiScalarAbi::kByteUnsigned:
    case support::DpiScalarAbi::kShortInt:
    case support::DpiScalarAbi::kShortIntUnsigned:
    case support::DpiScalarAbi::kInt:
    case support::DpiScalarAbi::kIntUnsigned:
    case support::DpiScalarAbi::kLongInt:
    case support::DpiScalarAbi::kLongIntUnsigned: {
      const mir::ExprId machine_int = BuildToInt64Call(unit, block, value());
      return block.Add(
          mir::Expr{
              .data = mir::CastExpr{.operand = machine_int}, .type = scalar});
    }
    // A real crosses as the C double it is, a shortreal as the C float it is,
    // and a chandle as the address it holds (LRM 35.5.6, Table H.1).
    case support::DpiScalarAbi::kReal:
    case support::DpiScalarAbi::kShortReal:
    case support::DpiScalarAbi::kChandle:
      return block.Add(
          mir::Expr{.data = mir::CastExpr{.operand = value()}, .type = scalar});
    case support::DpiScalarAbi::kString:
      switch (hold) {
        case ForeignHold::kForTheCall:
          return block.Add(
              mir::Expr{
                  .data =
                      mir::CallExpr{
                          .callee =
                              mir::Direct{
                                  .target = support::BuiltinFn::kStringCStr,
                                  .receiver = sv},
                          .arguments = {}},
                  .type = scalar});
        case ForeignHold::kUntilTheImportReturns:
          return block.Add(
              mir::Expr{
                  .data =
                      mir::CallExpr{
                          .callee =
                              mir::Direct{
                                  .target = support::BuiltinFn::
                                      kHandStringToForeignCaller},
                          .arguments =
                              {block.Add(BuildCurrentRuntimeCallExpr(unit)),
                               value()}},
                  .type = scalar});
      }
      throw InternalError("ToScalarRepresentation: unknown ForeignHold");
    case support::DpiScalarAbi::kLogicScalar:
      return block.Add(
          mir::Expr{
              .data =
                  mir::CallExpr{
                      .callee =
                          mir::Direct{.target = support::BuiltinFn::kToSvLogic},
                      .arguments = {value()}},
              .type = scalar});
    case support::DpiScalarAbi::kVoid:
      throw InternalError("ToScalarRepresentation: void presents no argument");
  }
  throw InternalError("ToScalarRepresentation: unknown DpiScalarAbi");
}

// The value of `type` the C scalar `scalar` presents. An integral scalar is
// landed by the conversion from a machine integer, which is told the declared
// type so width, signedness and state domain follow it; a string constructs
// the SV value from its text, and a real, a shortreal or a chandle is the
// scalar read as the SV value.
auto FromScalarRepresentation(
    mir::CompilationUnit& unit, mir::Builder block, mir::ExprId scalar,
    support::DpiScalarAbi abi, mir::TypeId type) -> mir::Expr {
  scalar = block.AsValue(unit.types, scalar);
  switch (abi) {
    case support::DpiScalarAbi::kBitScalar:
    case support::DpiScalarAbi::kByte:
    case support::DpiScalarAbi::kByteUnsigned:
    case support::DpiScalarAbi::kShortInt:
    case support::DpiScalarAbi::kShortIntUnsigned:
    case support::DpiScalarAbi::kInt:
    case support::DpiScalarAbi::kIntUnsigned:
    case support::DpiScalarAbi::kLongInt:
    case support::DpiScalarAbi::kLongIntUnsigned: {
      // The conversion takes the widest machine integer, so widening here
      // keeps one runtime entry serving every C width.
      const mir::ExprId machine_int = block.Add(
          mir::Expr{
              .data = mir::CastExpr{.operand = scalar},
              .type = unit.builtins.machine_int64});
      return mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kIntegralFromInt,
          std::nullopt, {machine_int}, type);
    }
    case support::DpiScalarAbi::kString:
      return mir::Expr{
          .data =
              mir::CallExpr{.callee = mir::Construct{}, .arguments = {scalar}},
          .type = type};
    case support::DpiScalarAbi::kReal:
    case support::DpiScalarAbi::kShortReal:
    case support::DpiScalarAbi::kChandle:
      return mir::Expr{.data = mir::CastExpr{.operand = scalar}, .type = type};
    case support::DpiScalarAbi::kLogicScalar:
      return mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kFromSvLogic, std::nullopt,
          {scalar}, type);
    case support::DpiScalarAbi::kVoid:
      throw InternalError("FromScalarRepresentation: void presents no value");
  }
  throw InternalError("FromScalarRepresentation: unknown DpiScalarAbi");
}

void Store(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId place,
    mir::ExprId value) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(mir::MakeAssignExpr(unit.builtins, place, value))});
}

// A loop over the positions below the machine integer `count`, which `frame`'s
// block holds, after what that block holds; `each(body, at)` states its body,
// `at` the local holding each position in turn.
template <typename Each>
void ForEachPosition(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId count,
    Each each) {
  const mir::TypeId machine = unit.builtins.machine_int64;
  const mir::LocalId at = frame.bindings->DeclareAnonymous(machine);
  mir::Builder block = frame.Builder();
  mir::Block body;
  each(frame.WithBlock(&body), at);
  const mir::BlockId scope = block.AddScope(std::move(body));
  std::vector<mir::ForInit> init;
  init.emplace_back(
      mir::ForInitDecl{
          .induction_var = at,
          .init = mir::BuildMachineIntLiteral(unit, block, 0)});
  block.AppendStmt(
      mir::ForStmt{
          .init = std::move(init),
          .condition = mir::BuildMachineIntComparison(
              unit, block, mir::BinaryOp::kLessThan,
              block.ReadLocal(at, machine), count),
          .step = {block.Add(
              mir::MakeAssignExpr(
                  unit.builtins, block.LocalPlace(at, machine),
                  mir::BuildMachineIntBinary(
                      unit, block, mir::BinaryOp::kAdd,
                      block.ReadLocal(at, machine),
                      mir::BuildMachineIntLiteral(unit, block, 1))))},
          .scope = scope});
}

// The position, counted from the left, of the element C index `at` names in a
// dimension of `extent` elements. A C array runs in natural order, its index 0
// at the dimension's lower bound (LRM Annex H.7.3), which is its rightmost
// element where the dimension descends.
auto PositionOfIndex(
    const mir::CompilationUnit& unit, mir::Builder block, bool descends,
    mir::ExprId at, mir::ExprId extent) -> mir::ExprId {
  if (!descends) return at;
  return mir::BuildMachineIntBinary(
      unit, block, mir::BinaryOp::kSub,
      mir::BuildMachineIntBinary(
          unit, block, mir::BinaryOp::kSub, extent,
          mir::BuildMachineIntLiteral(unit, block, 1)),
      at);
}

// A place, built in whichever block a step of a conversion runs in. A block
// holds the expressions it evaluates, so the body of a loop names again what
// the block around it named.
using PlaceIn = std::function<mir::ExprId(mir::Builder)>;

// Which way a conversion between a value and its C representation runs: into
// the representation the foreign side reads, keeping a string presented there
// for as long as `hold` says, or back out of one it wrote.
struct IntoRepresentation {
  ForeignHold hold;
};
struct BackToValue {};
using Toward = std::variant<IntoRepresentation, BackToValue>;

struct Conversion {
  UnitLowerer* unit_lowerer;
  Toward toward;
};

// What the conversion does to the SV value: reads it on the way into the
// representation, writes it on the way back.
auto SvAccess(const Toward& toward) -> support::Mutability {
  return std::visit(
      Overloaded{
          [](const IntoRepresentation&) {
            return support::Mutability::kReadOnly;
          },
          [](const BackToValue&) { return support::Mutability::kMutable; }},
      toward);
}

// And to the representation: the opposite.
auto CAccess(const Toward& toward) -> support::Mutability {
  return std::visit(
      Overloaded{
          [](const IntoRepresentation&) {
            return support::Mutability::kMutable;
          },
          [](const BackToValue&) { return support::Mutability::kReadOnly; }},
      toward);
}

// Converts between the SV value at `sv`, of `sv_type`, and its C
// representation at `c`, of `c_type` (LRM Annex H.7): the representation of
// an element of `element` under the fixed-size dimensions `dimensions`. A
// dimension converts element by element in natural order, a structure member
// by member, a packed value through its canonical groups, and a scalar as the
// C scalar it is.
void Convert(
    const Conversion& conversion, const WalkFrame& frame,
    std::span<const support::DpiRange> dimensions,
    const support::DpiElement& element, mir::TypeId c_type, mir::TypeId sv_type,
    const PlaceIn& c, const PlaceIn& sv) {
  UnitLowerer& unit_lowerer = *conversion.unit_lowerer;
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  if (!dimensions.empty()) {
    const support::DpiRange& range = dimensions.front();
    const std::int64_t extent = range.Extent();
    const bool descends = support::IsDescending(range.Direction());
    const mir::TypeId c_element =
        unit.types.Get(c_type).Get<mir::MachineArrayType>().element;
    const mir::TypeId sv_element =
        unit.types.Get(sv_type).Get<mir::UnpackedArrayType>().element_type;
    const mir::TypeId machine = unit.builtins.machine_int64;
    const support::Mutability access = SvAccess(conversion.toward);
    ForEachPosition(
        unit, frame, mir::BuildMachineIntLiteral(unit, block, extent),
        [&](const WalkFrame& body, mir::LocalId at) {
          Convert(
              conversion, body, dimensions.subspan(1), element, c_element,
              sv_element,
              [c, at, machine, c_element](mir::Builder in) {
                return in.Add(
                    mir::MakeIndexExpr(
                        c(in), in.ReadLocal(at, machine), c_element));
              },
              [&unit, sv, at, machine, descends, extent, sv_element,
               access](mir::Builder in) {
                return UncheckedElement(
                    unit, in, sv(in),
                    PositionOfIndex(
                        unit, in, descends, in.ReadLocal(at, machine),
                        mir::BuildMachineIntLiteral(unit, in, extent)),
                    sv_element, access);
              });
        });
    return;
  }
  std::visit(
      Overloaded{
          [&](support::DpiScalarAbi abi) {
            std::visit(
                Overloaded{
                    [&](const IntoRepresentation& into) {
                      Store(
                          unit, block, c(block),
                          ToScalarRepresentation(
                              unit_lowerer, block, sv(block), abi, into.hold));
                    },
                    [&](const BackToValue&) {
                      Store(
                          unit, block, sv(block),
                          block.Add(FromScalarRepresentation(
                              unit, block, c(block), abi, sv_type)));
                    }},
                conversion.toward);
          },
          // The canonical groups are handed to the library as the address of
          // the first, as foreign code reaches them (LRM Annex H.11.3).
          [&](const support::DpiCanonical& canonical) {
            const mir::TypeId chunk = ChunkType(unit, canonical.four_state);
            const mir::ExprId groups = block.Add(
                mir::MakeAddressOfExpr(
                    block.Add(
                        mir::MakeIndexExpr(
                            c(block),
                            mir::BuildMachineIntLiteral(unit, block, 0),
                            chunk)),
                    mir::BorrowedPointerTo(
                        unit.types, chunk, CAccess(conversion.toward))));
            const auto write = [&]() {
              const support::BuiltinFn into =
                  canonical.four_state
                      ? support::BuiltinFn::kWriteCanonicalLogicVec
                      : support::BuiltinFn::kWriteCanonicalBitVec;
              block.AppendStmt(
                  mir::ExprStmt{
                      .expr = block.Add(
                          mir::Expr{
                              .data =
                                  mir::CallExpr{
                                      .callee = mir::Direct{.target = into},
                                      .arguments =
                                          {groups, block.AsValue(
                                                       unit.types, sv(block))}},
                              .type = unit.builtins.void_type})});
            };
            const auto read = [&]() {
              const support::BuiltinFn from =
                  canonical.four_state
                      ? support::BuiltinFn::kReadCanonicalLogicVec
                      : support::BuiltinFn::kReadCanonicalBitVec;
              Store(
                  unit, block, sv(block),
                  block.Add(
                      mir::Expr{
                          .data =
                              mir::CallExpr{
                                  .callee =
                                      mir::Direct{
                                          .target = from,
                                          .type_arguments = {sv_type}},
                                  .arguments = {groups}},
                          .type = sv_type}));
            };
            std::visit(
                Overloaded{
                    [&](const IntoRepresentation&) { write(); },
                    [&](const BackToValue&) { read(); }},
                conversion.toward);
          },
          [&](const support::DpiStruct& structure) {
            const std::span<const mir::TypeId> c_members =
                mir::ComponentsOf(unit.GetRecord(
                    unit.types.Get(c_type).Get<mir::RecordType>().declaration));
            const std::span<const mir::TypeId> sv_members =
                mir::ComponentsOf(unit.GetRecord(unit.types.Get(sv_type)
                                                     .Get<mir::RecordType>()
                                                     .declaration));
            for (std::size_t m = 0; m < structure.members.size(); ++m) {
              const support::DpiRepresentation& member = structure.members[m];
              const base::ComponentIndex position{
                  static_cast<std::uint32_t>(m)};
              const mir::TypeId c_member = c_members[m];
              const mir::TypeId sv_member = sv_members[m];
              Convert(
                  conversion, frame, member.dimensions, member.element,
                  c_member, sv_member,
                  [c, position, c_member](mir::Builder in) {
                    return in.Add(
                        mir::MakeFieldAccessExpr(
                            c(in),
                            mir::ComponentFieldTarget{.position = position},
                            c_member));
                  },
                  [sv, position, sv_member](mir::Builder in) {
                    return in.Add(
                        mir::MakeFieldAccessExpr(
                            sv(in),
                            mir::ComponentFieldTarget{.position = position},
                            sv_member));
                  });
            }
          }},
      element);
}

// The packed part of an open array, which is its element's bits (LRM Annex
// H.12.2): their width, 0 where the element has none, their state domain, and
// whether the element is held as canonical groups or as the C scalar of its
// type. A basic integer type has one, as an array query reads it (LRM 20.7).
struct PackedPart {
  std::int64_t width = 0;
  bool four_state = false;
  bool canonical = false;
};

// `sv_element` is the actual's element type, whose width a formal with an
// unsized packed dimension takes (Annex H.7.6) and whose bits a C scalar holds.
auto PackedPartOf(
    const support::DpiElement& element, const mir::Type& sv_element)
    -> PackedPart {
  if (!sv_element.IsIntegral()) return PackedPart{};
  const mir::IntegralType& integral = sv_element.Integral();
  const auto width = static_cast<std::int64_t>(integral.bit_width);
  return std::visit(
      Overloaded{
          [&](support::DpiScalarAbi) {
            return PackedPart{
                .width = width,
                .four_state = mir::IsFourState(integral.state_kind)};
          },
          [&](const support::DpiCanonical& canonical) {
            return PackedPart{
                .width = width,
                .four_state = canonical.four_state,
                .canonical = true};
          },
          [](const support::DpiStruct&) { return PackedPart{}; }},
      element);
}

// `pointer` at the type a formal is declared with, where the two name the
// same storage as another pointee or a read-only one.
auto AtFormalType(mir::Builder block, mir::ExprId pointer, mir::TypeId formal)
    -> mir::ExprId {
  if (block.Get(pointer).type == formal) return pointer;
  return block.Add(
      mir::Expr{.data = mir::CastExpr{.operand = pointer}, .type = formal});
}

// One unpacked dimension of the actual an open array formal takes (LRM
// 35.5.6.1), outermost first: the array it indexes and that array's element,
// and the range it reports (Annex H.7.6) -- the formal's where the formal sizes
// it, the actual's where the actual's type does, and none where each array the
// dimension indexes has the size the program last gave it.
struct OpenDimension {
  mir::TypeId array;
  mir::TypeId element;
  std::optional<support::DpiRange> range;
};

// The range the dimension is declared with. One no declaration sizes runs from
// 0 upward (LRM 20.7). It is stated empty here, and each of its arrays then
// states its own size.
auto StatedRange(
    const mir::CompilationUnit& unit, mir::Builder block,
    const OpenDimension& dimension) -> mir::DimensionRange {
  const auto bound = [&](std::int64_t at) {
    return mir::BuildMachineIntLiteral(unit, block, at);
  };
  if (!dimension.range.has_value()) {
    return mir::DimensionRange{
        .left = bound(0),
        .right = bound(-1),
        .direction = support::RangeDirection::kAscending};
  }
  return mir::DimensionRange{
      .left = bound(dimension.range->left),
      .right = bound(dimension.range->right),
      .direction = dimension.range->Direction()};
}

// A loop over the elements of the array at `sv`, which `dimension` indexes, in
// natural order; `each(body, element)` states its body, `element` the place of
// each in turn, reached to be used as `access` says.
template <typename Each>
void ForEachElement(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const OpenDimension& dimension, const PlaceIn& sv,
    support::Mutability access, Each each) {
  const mir::TypeId machine = unit.builtins.machine_int64;
  mir::Builder block = frame.Builder();
  const std::optional<mir::LocalId> counted =
      dimension.range.has_value()
          ? std::nullopt
          : std::optional{DeclareLocal(
                frame, ElementCount(unit, block, dimension.array, sv(block)))};
  const auto extent = [&unit, machine, dimension, counted](mir::Builder in) {
    return counted.has_value() ? in.ReadLocal(*counted, machine)
                               : mir::BuildMachineIntLiteral(
                                     unit, in, dimension.range->Extent());
  };
  const bool descends = dimension.range.has_value() &&
                        support::IsDescending(dimension.range->Direction());
  ForEachPosition(
      unit, frame, extent(block), [&](const WalkFrame& body, mir::LocalId at) {
        each(
            body, [&unit, sv, at, machine, descends, extent, access,
                   element = dimension.element](mir::Builder in) {
              return UncheckedElement(
                  unit, in, sv(in),
                  PositionOfIndex(
                      unit, in, descends, in.ReadLocal(at, machine),
                      extent(in)),
                  element, access);
            });
      });
}

// Gives `storage`, an open array's, the size of each array the program sizes
// while it runs, those of the actual at `sv` in natural order, from dimension
// `d` down. An array of such arrays holds arrays of any sizes (LRM 7.5), while
// one under a dimension the formal sizes has to hold as many elements as the
// formal declares.
void StateSubarrays(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const PlaceIn& storage, std::span<const OpenDimension> dimensions,
    std::size_t d, const PlaceIn& sv) {
  const auto sized_at_run_time = [&](const OpenDimension& dimension) {
    return unit.types.Get(dimension.array).IsRunTimeSizedArray();
  };
  if (std::ranges::none_of(dimensions.subspan(d), sized_at_run_time)) return;
  const OpenDimension& dimension = dimensions[d];
  mir::Builder block = frame.Builder();
  if (sized_at_run_time(dimension)) {
    const mir::ExprId count =
        ElementCount(unit, block, dimension.array, sv(block));
    if (dimension.range.has_value()) {
      mir::AppendRunTimeCheck(
          unit, block,
          mir::BuildMachineIntComparison(
              unit, block, mir::BinaryOp::kEquality, count,
              mir::BuildMachineIntLiteral(
                  unit, block, dimension.range->Extent())),
          base::DiagMessage(
              "an array passed to a DPI-C import holds another number of "
              "elements than its formal declares")
              .TakeText());
    } else {
      block.AppendStmt(
          mir::ExprStmt{
              .expr = block.Add(
                  mir::MakeBuiltinCall(
                      unit, block.Body(),
                      support::BuiltinFn::kDpiOpenArrayAppendSubarray,
                      storage(block),
                      {mir::BuildMachineIntLiteral(
                           unit, block, static_cast<std::int64_t>(d) + 1),
                       count},
                      unit.builtins.void_type))});
    }
  }
  if (std::ranges::none_of(dimensions.subspan(d + 1), sized_at_run_time)) {
    return;
  }
  ForEachElement(
      unit, frame, dimension, sv, support::Mutability::kReadOnly,
      [&](const WalkFrame& body, const PlaceIn& element) {
        StateSubarrays(unit, body, storage, dimensions, d + 1, element);
      });
}

// Storage for the elements of an open array's actual, each of the C type
// `element`, which the call frame holds for one foreign call: under the
// dimensions of the actual at `sv`, built clear, and the address of its first
// element, where the call converts the actual in and back out.
struct OpenArrayStorage {
  mir::LocalId storage;
  mir::TypeId storage_type;
  mir::LocalId data;
  mir::TypeId data_type;
};

auto DeclareOpenArrayStorage(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::TypeId element, std::span<const OpenDimension> dimensions,
    PackedPart packed, const PlaceIn& sv) -> OpenArrayStorage {
  mir::Builder block = frame.Builder();
  std::vector<mir::DimensionRange> ranges;
  ranges.reserve(dimensions.size());
  for (const OpenDimension& dimension : dimensions) {
    ranges.push_back(StatedRange(unit, block, dimension));
  }
  const mir::TypeId storage_type = mir::LibraryTypeOf(
      unit.types, support::LibraryDecl::kDpiOpenArray, element);
  const auto layout_of = [&](support::BuiltinFn fn) {
    return block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), fn, std::nullopt, std::nullopt, {element}, {},
            unit.builtins.machine_int64));
  };
  const mir::LocalId storage = DeclareLocal(
      frame,
      block.Add(
          mir::Expr{
              .data =
                  mir::CallExpr{
                      .callee = mir::Construct{},
                      .arguments =
                          {mir::BuildDimensionRanges(unit, block, ranges),
                           layout_of(support::BuiltinFn::kSizeOf),
                           layout_of(support::BuiltinFn::kAlignOf),
                           mir::BuildMachineIntLiteral(
                               unit, block, packed.width),
                           BuildMachineBool(unit, block, packed.four_state),
                           BuildMachineBool(unit, block, packed.canonical)}},
              .type = storage_type}));
  const PlaceIn storage_place = [storage, storage_type](mir::Builder in) {
    return in.LocalPlace(storage, storage_type);
  };
  StateSubarrays(unit, frame, storage_place, dimensions, 0, sv);
  const mir::TypeId data_type = mir::BorrowedPointerTo(
      unit.types, element, support::Mutability::kMutable);
  const mir::LocalId data = DeclareLocal(
      frame,
      block.Add(
          mir::MakeBuiltinCall(
              unit, block.Body(), support::BuiltinFn::kDpiOpenArrayAllocate,
              storage_place(block), {}, data_type)));
  return OpenArrayStorage{
      .storage = storage,
      .storage_type = storage_type,
      .data = data,
      .data_type = data_type};
}

// The elements of an actual crossing to an open array formal (LRM Annex
// H.8.6), each in the C representation of the formal's element, in natural
// order, in storage whose handle the foreign side reads.
struct OpenArrayCrossing {
  OpenArrayStorage storage;
  mir::TypeId element;
  mir::TypeId sv_element;
  std::vector<OpenDimension> dimensions;
};

// Walks the actual held at `sv`, from dimension `d` down, converting each
// element and its place in `crossing`'s storage, whose position the local
// `position` counts.
void WalkOpenArray(
    const Conversion& conversion, const WalkFrame& frame,
    const OpenArrayCrossing& crossing, const support::DpiElement& element,
    std::size_t d, const PlaceIn& sv, mir::LocalId position) {
  mir::CompilationUnit& unit = conversion.unit_lowerer->Unit();
  const mir::TypeId machine = unit.builtins.machine_int64;
  mir::Builder block = frame.Builder();
  if (d == crossing.dimensions.size()) {
    const OpenArrayStorage& storage = crossing.storage;
    const mir::TypeId c_element = crossing.element;
    Convert(
        conversion, frame, {}, element, c_element, crossing.sv_element,
        [&unit, storage, position, machine, c_element](mir::Builder in) {
          const mir::ExprId at = in.Add(
              mir::Expr{
                  .data =
                      mir::BinaryExpr{
                          .op = mir::BinaryOp::kAdd,
                          .lhs = in.ReadLocal(storage.data, storage.data_type),
                          .rhs = in.ReadLocal(position, machine)},
                  .type = storage.data_type});
          return in.Deref(unit.types, at, c_element);
        },
        sv);
    Store(
        unit, block, block.LocalPlace(position, machine),
        mir::BuildMachineIntBinary(
            unit, block, mir::BinaryOp::kAdd,
            block.ReadLocal(position, machine),
            mir::BuildMachineIntLiteral(unit, block, 1)));
    return;
  }
  ForEachElement(
      unit, frame, crossing.dimensions[d], sv, SvAccess(conversion.toward),
      [&](const WalkFrame& body, const PlaceIn& below) {
        WalkOpenArray(
            conversion, body, crossing, element, d + 1, below, position);
      });
}

// Builds the crossing of the actual held in the local `actual`, of
// `actual_type`, to an open array formal: the dimensions it reports, the
// storage, and the actual converted into it. Each unsized dimension reports
// the actual's own range -- the one its type declares, and for dynamic arrays
// or queues the one their sizes at the call give (LRM 20.7) -- and a sized one
// the formal's (Annex H.7.6).
auto CrossToOpenArray(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::DpiParamAbi& param, const support::DpiByHandle& handle,
    mir::LocalId actual, mir::TypeId actual_type, hir::TypeId actual_hir_type)
    -> OpenArrayCrossing {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::TypePool& hir_types = unit_lowerer.Hir().types;
  mir::Builder block = frame.Builder();

  std::vector<OpenDimension> dimensions;
  hir::TypeId hir_cursor = actual_hir_type;
  mir::TypeId cursor = actual_type;
  for (const std::optional<support::DpiRange>& declared : handle.unpacked) {
    const mir::Type& layer = unit.types.Get(cursor);
    OpenDimension dimension{.array = cursor, .element = {}, .range = declared};
    if (const auto* fixed =
            hir_types.Get(hir_cursor).As<hir::UnpackedArrayType>()) {
      dimension.element = layer.Get<mir::UnpackedArrayType>().element_type;
      if (!dimension.range.has_value()) {
        dimension.range = support::DpiRange{
            .left = fixed->dim.left, .right = fixed->dim.right};
      }
      hir_cursor = fixed->element_type;
    } else if (layer.IsRunTimeSizedArray()) {
      dimension.element = layer.ContainerElementType().value();
      const hir::Type& run_time_sized = hir_types.Get(hir_cursor);
      if (const auto* dynamic = run_time_sized.As<hir::DynamicArrayType>()) {
        hir_cursor = dynamic->element_type;
      } else {
        hir_cursor = run_time_sized.Get<hir::QueueType>().element_type;
      }
    } else {
      throw InternalError(
          "CrossToOpenArray: the actual of an open-array formal has fewer "
          "unpacked dimensions than the declaration -- please report this as "
          "a bug");
    }
    cursor = dimension.element;
    dimensions.push_back(dimension);
  }

  // An element whose formal leaves its packed dimension unsized takes the
  // width of the actual's (Annex H.7.6).
  const mir::Type& sv_element = unit.types.Get(cursor);
  const std::optional<std::uint32_t> actual_width =
      sv_element.IsIntegral() ? std::optional{static_cast<std::uint32_t>(
                                    sv_element.Integral().bit_width)}
                              : std::nullopt;
  const mir::TypeId element =
      RepresentationType(unit_lowerer, param.representation, actual_width);
  const PlaceIn sv = [actual, actual_type](mir::Builder in) {
    return in.LocalPlace(actual, actual_type);
  };
  OpenArrayCrossing crossing{
      .storage = DeclareOpenArrayStorage(
          unit, frame, element, dimensions,
          PackedPartOf(param.representation.element, sv_element), sv),
      .element = element,
      .sv_element = cursor,
      .dimensions = std::move(dimensions)};
  WalkOpenArray(
      Conversion{
          .unit_lowerer = &unit_lowerer,
          .toward = IntoRepresentation{.hold = ForeignHold::kForTheCall}},
      frame, crossing, param.representation.element, 0, sv,
      DeclareLocal(frame, mir::BuildMachineIntLiteral(unit, block, 0)));
  return crossing;
}

// The MIR type a foreign entry point returns. A task carries no SV return
// value; its C entry returns the disable-acknowledgment int instead (LRM 35.8),
// and both directions of the boundary read that from here, so a call and the
// entry it reaches can never disagree about what crosses back.
auto ForeignBoundaryReturnType(
    mir::CompilationUnit& unit, support::DpiScalarAbi ret_abi, bool is_task)
    -> mir::TypeId {
  if (is_task) {
    return ScalarRepresentationType(unit, support::DpiScalarAbi::kInt);
  }
  return ScalarRepresentationType(unit, ret_abi);
}

// Whether the foreign symbol hands a value back that the call converts into the
// SV result. A function result is restricted to a small value (LRM 35.5.5), so
// it is always a C scalar; a `void` function and a task both yield none, and a
// task's disable-acknowledgment `int` (LRM 35.8) is not an SV result.
[[nodiscard]] auto ReturnsValue(const hir::ForeignImportDecl& import) -> bool {
  return import.ret_abi != support::DpiScalarAbi::kVoid;
}

// Whether a formal is passed by value, which a call hands over as one
// expression with no local and no sequencing (LRM Annex H.8.3).
[[nodiscard]] auto PassedByValue(const hir::DpiParamAbi& param) -> bool {
  return std::visit(
      Overloaded{
          [](const support::DpiByValue&) { return true; },
          [](const support::DpiByReference&) { return false; },
          [](const support::DpiByHandle&) { return false; }},
      param.passing);
}

// The call entering the import, over arguments already in their C
// representation. The callee, `callable`, is the import's foreign symbol or
// the body entering it, each of the unit's namespace and taking what the
// prototype states, never reached through a class or another unit's namespace.
auto MakeImportCall(
    mir::CompilationUnit& unit, const hir::ForeignImportDecl& import,
    mir::CallableId callable, std::vector<mir::ExprId> arguments) -> mir::Expr {
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target = mir::CallableTarget{.callable = callable}},
              .arguments = std::move(arguments)},
      .type = ForeignBoundaryReturnType(unit, import.ret_abi, import.is_task)};
}

// The function import call the boundary needs no statements for: every actual
// is passed by value and no callback has to be arranged, so the call is one
// expression. Each actual is converted to its C scalar, the import is called
// over them, and a non-void result is converted back to the declared SV type.
// A task never reaches here; its await needs a coroutine.
template <ExprLowerer Lowerer>
auto LowerForeignImportDirect(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::ForeignImportDecl& import, const hir::ForeignImportRef& ref,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  auto& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const auto& hir_exprs = lowerer.HirExprs();

  // A DPI-C import declares every formal (LRM 35.5), so the call carries an
  // actual for each: nothing here is elidable.
  const std::vector<hir::ExprId> operands = RequiredOperands(c);
  std::vector<mir::ExprId> arguments;
  arguments.reserve(operands.size());
  for (std::size_t i = 0; i < operands.size(); ++i) {
    auto sv_or = lowerer.LowerExpr(hir_exprs.Get(operands[i]), frame);
    if (!sv_or) return std::unexpected(std::move(sv_or.error()));
    const mir::ExprId sv_id = block.Add(*std::move(sv_or));
    arguments.push_back(ToScalarRepresentation(
        unit_lowerer, block, sv_id,
        ScalarAbiOf(import.params[i].representation),
        ForeignHold::kForTheCall));
  }

  mir::Expr foreign_call = MakeImportCall(
      unit, import, unit_lowerer.ForeignImportCallable(ref.id),
      std::move(arguments));
  if (!ReturnsValue(import)) {
    return foreign_call;
  }
  const mir::ExprId call_id = block.Add(std::move(foreign_call));
  return FromScalarRepresentation(
      unit, block, call_id, import.ret_abi, result_type);
}

// Appends the DPI import boundary to the block `cframe` is lowering: each
// actual in the C representation of its formal -- passed by value, or held
// where the foreign call reaches it by pointer or by handle -- then the foreign
// call, then each writeback direction's representation converted back into its
// actual. Answers the local holding what the foreign side returned, which a
// function's value is converted from after the writebacks, or nothing where it
// returned nothing. Shared by the function and task import lowerings, which
// differ only in what they wrap the finished boundary in.
template <ExprLowerer Lowerer>
auto PopulateForeignImportBoundary(
    Lowerer& lowerer, const WalkFrame& cframe, const hir::CallExpr& c,
    const hir::ForeignImportDecl& import, const hir::ForeignImportRef& ref)
    -> diag::Result<std::optional<mir::LocalId>> {
  auto& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();
  const auto& hir_exprs = lowerer.HirExprs();

  mir::Builder body = cframe.Builder();

  // One output / inout argument: the local holding the actual's value, which
  // the foreign side's writes are converted back into, and the actual it is
  // then stored to.
  struct Writeback {
    mir::LocalId held{};
    mir::TypeId sv_type{};
    Lvalue actual;
    std::function<void(const WalkFrame&)> read_back;
  };
  const std::vector<hir::ExprId> operands = RequiredOperands(c);
  std::vector<std::optional<Writeback>> writebacks(operands.size());
  std::vector<mir::ExprId> call_args(operands.size());
  HeldActuals held(
      unit_lowerer, operands.size(), OmitsAny(hir_exprs, operands));
  const auto cross = [&](std::size_t i) -> diag::Result<void> {
    const hir::ExprId actual = operands[i];
    const hir::DpiParamAbi& param = import.params[i];
    const bool omitted = std::holds_alternative<hir::CalleeDefaultExpr>(
        hir_exprs.Get(actual).data);

    // What crosses is a value of the formal's type, which the actual's is
    // brought to as an assignment to the formal would bring it (LRM 13.5),
    // except for an open array, which crosses at the actual's.
    const auto crossing_type_of = [&](hir::TypeId actual_type) {
      return support::CrossesAtFormalType(param.passing) ? param.sv_type
                                                         : actual_type;
    };

    // An actual the foreign side writes back to is read to seed its
    // representation and written once the call returns, and the source
    // writes it once.
    std::optional<Lvalue> written_place;
    mir::TypeId crossing_type{};
    mir::ExprId seed_sv{};
    if (support::DpiDirectionWritesBack(param.direction)) {
      const hir::Expr& actual_hir = hir_exprs.Get(actual);
      diag::Result<Lvalue> place_or = [&]() -> diag::Result<Lvalue> {
        if (!omitted) return LowerLvalue(lowerer, actual_hir, cframe);
        auto answered = EvaluateImportDefault(lowerer, cframe, ref, i, held);
        if (!answered) return std::unexpected(std::move(answered.error()));
        return PlaceAnswered(
            cframe, answered->answer, answered->type, actual_hir);
      }();
      if (!place_or) return std::unexpected(std::move(place_or.error()));
      auto taken = ReadThenWrite(unit_lowerer, cframe, *std::move(place_or));
      if (!taken) return std::unexpected(std::move(taken.error()));
      const hir::TypeId crosses_at = crossing_type_of(actual_hir.type);
      crossing_type = unit_lowerer.TranslateType(crosses_at);
      seed_sv = ConvertToType(unit, body, taken->incoming, crossing_type);
      written_place = std::move(taken->lvalue);
      if (param.direction == support::DpiDirection::kOutput) {
        held.HoldStartValue(cframe, i, crosses_at);
      } else {
        seed_sv = held.HoldValue(cframe, i, seed_sv);
      }
    } else if (omitted) {
      auto answered = EvaluateImportDefault(lowerer, cframe, ref, i, held);
      if (!answered) return std::unexpected(std::move(answered.error()));
      crossing_type = answered->type;
      seed_sv = held.HoldValue(cframe, i, answered->answer);
    } else {
      auto sv_or = lowerer.LowerExpr(hir_exprs.Get(actual), cframe);
      if (!sv_or) return std::unexpected(std::move(sv_or.error()));
      crossing_type = sv_or->type;
      seed_sv = held.HoldValue(cframe, i, body.Add(*std::move(sv_or)));
    }

    // Every actual not passed by value is held in a local for the call, from
    // whose places its representation is made, and which a writeback
    // direction's representation is converted back into. inout requires that
    // initial value (LRM 35.5.1.2); for output the initial value is
    // implementation-defined, so seeding from the actual is a legal, uniform
    // choice.
    const auto hold_actual = [&] { return DeclareLocal(cframe, seed_sv); };
    const auto held_place = [crossing_type](mir::LocalId local) -> PlaceIn {
      return [local, crossing_type](mir::Builder in) {
        return in.LocalPlace(local, crossing_type);
      };
    };
    const mir::TypeId formal = ForeignBoundaryType(unit_lowerer, param);
    const Conversion back{
        .unit_lowerer = &unit_lowerer, .toward = BackToValue{}};
    std::function<void(const WalkFrame&)> read_back;
    std::optional<mir::LocalId> holder;
    std::visit(
        Overloaded{
            [&](const support::DpiByValue&) {
              call_args[i] = ToScalarRepresentation(
                  unit_lowerer, body, seed_sv,
                  ScalarAbiOf(param.representation), ForeignHold::kForTheCall);
            },
            [&](const support::DpiByReference&) {
              const mir::LocalId sv_local = hold_actual();
              holder = sv_local;
              const PlaceIn sv = held_place(sv_local);
              const support::DpiRepresentation& rep = param.representation;
              // The representation lies in a local of its C type for the
              // call, whose address the foreign side is handed, as C code
              // passing a variable's address declares the variable and fills
              // it. A scalar is declared holding its C value, which a C string
              // or a chandle, an address the local does not own, must be (it
              // is bound by its declaration alone); anything larger is
              // declared with no value and converted into part by part.
              const mir::TypeId c_type =
                  RepresentationType(unit_lowerer, rep, std::nullopt);
              const auto declare_representation = [&]() -> mir::LocalId {
                if (const std::optional<support::DpiScalarAbi> scalar =
                        support::CScalarOf(rep)) {
                  return DeclareLocal(
                      cframe, ToScalarRepresentation(
                                  unit_lowerer, body, sv(body), *scalar,
                                  ForeignHold::kForTheCall));
                }
                const mir::LocalId declared =
                    DeclareLocalWithNoValue(cframe, c_type);
                Convert(
                    Conversion{
                        .unit_lowerer = &unit_lowerer,
                        .toward =
                            IntoRepresentation{
                                .hold = ForeignHold::kForTheCall}},
                    cframe, rep.dimensions, rep.element, c_type, crossing_type,
                    [declared, c_type](mir::Builder in) {
                      return in.LocalPlace(declared, c_type);
                    },
                    sv);
                return declared;
              };
              const mir::LocalId c_local = declare_representation();
              const PlaceIn c = [c_local, c_type](mir::Builder in) {
                return in.LocalPlace(c_local, c_type);
              };
              call_args[i] = AtFormalType(
                  body,
                  body.Add(
                      mir::MakeAddressOfExpr(
                          c(body), mir::BorrowedPointerTo(
                                       unit.types, c_type,
                                       support::Mutability::kMutable))),
                  formal);
              read_back = [=, &rep](const WalkFrame& at) {
                Convert(
                    back, at, rep.dimensions, rep.element, c_type,
                    crossing_type, c, sv);
              };
            },
            [&](const support::DpiByHandle& handle) {
              const mir::LocalId sv_local = hold_actual();
              holder = sv_local;
              OpenArrayCrossing crossing = CrossToOpenArray(
                  unit_lowerer, cframe, param, handle, sv_local, crossing_type,
                  hir_exprs.Get(actual).type);
              call_args[i] = body.Add(
                  mir::Expr{
                      .data =
                          mir::CallExpr{
                              .callee =
                                  mir::Direct{
                                      .target = support::BuiltinFn::
                                          kDpiOpenArrayHandle,
                                      .receiver = body.LocalPlace(
                                          crossing.storage.storage,
                                          crossing.storage.storage_type)},
                              .arguments = {}},
                      .type = formal});
              // The foreign side writes elements but never the shape (Annex
              // H.12), so the actual is read back at the shape it crossed at.
              read_back = [=, &unit, &param, crossing = std::move(crossing)](
                              const WalkFrame& at) {
                WalkOpenArray(
                    back, at, crossing, param.representation.element, 0,
                    held_place(sv_local),
                    DeclareLocal(
                        at,
                        mir::BuildMachineIntLiteral(unit, at.Builder(), 0)));
              };
            }},
        param.passing);

    if (written_place.has_value()) {
      writebacks[i] = Writeback{
          .held = holder.value(),
          .sv_type = crossing_type,
          .actual = *std::move(written_place),
          .read_back = std::move(read_back)};
    }
    return {};
  };
  if (auto crossed = ForEachInCallOrder(hir_exprs, operands, cross); !crossed) {
    return std::unexpected(std::move(crossed.error()));
  }

  mir::Expr foreign_call = MakeImportCall(
      unit, import, unit_lowerer.ForeignImportCallable(ref.id),
      std::move(call_args));
  const mir::TypeId call_type = foreign_call.type;

  // A call that hands anything back captures it in a temp so the copy-backs run
  // before it is read. A task hands back no SV value and still hands back the
  // protocol's int (LRM 35.8), which is read only to hold the foreign side to
  // what the protocol asks of it.
  std::optional<mir::LocalId> ret_temp;
  if (call_type != unit.builtins.void_type) {
    ret_temp = DeclareLocal(cframe, body.Add(std::move(foreign_call)));
  } else {
    body.AppendStmt(mir::ExprStmt{.expr = body.Add(std::move(foreign_call))});
  }

  for (const std::optional<Writeback>& wb : writebacks) {
    if (!wb.has_value()) continue;
    wb->read_back(cframe);
    auto stored = AppendStores(
        unit_lowerer, cframe, wb->actual,
        body.ReadLocal(wb->held, wb->sv_type));
    if (!stored) return std::unexpected(std::move(stored.error()));
  }

  // What the foreign frame left for its return is settled where it has just
  // returned and its evidence is still in hand: LRM 35.9 items b and c, and a
  // control task it asked for through VPI (LRM 38.4). Every imported task's
  // return says whether a disable ended it (item b). Only a `context` import
  // may reach an exported subroutine or ask for a control task (LRM 35.5.3),
  // and a plain one that reaches an export is refused there. The VPI routines
  // a plain import may call (Annex H.9.5) leave nothing for its return, so a
  // plain function's boundary has nothing to settle.
  if (import.is_task) {
    AppendRuntimeEffectStmt(
        unit_lowerer, body,
        import.is_context ? support::BuiltinFn::kContextImportTaskReturned
                          : support::BuiltinFn::kImportTaskReturned,
        {body.ReadLocal(*ret_temp, call_type)});
  } else if (import.is_context) {
    AppendRuntimeEffectStmt(
        unit_lowerer, body, support::BuiltinFn::kContextImportFunctionReturned,
        {});
  }

  return ret_temp;
}

// How a call reaches the scope declaring the import where it names it through a
// virtual interface (LRM 25.9), and null where it does not.
[[nodiscard]] auto DeclaringScopeHeld(const hir::ForeignImportRef& ref)
    -> const hir::InterfaceInstanceAccessExpr* {
  if (!ref.declaring_scope.has_value()) return nullptr;
  const auto* published =
      std::get_if<hir::PublishedDeclaringScope>(&*ref.declaring_scope);
  return published == nullptr ? nullptr
                              : std::get_if<hir::InterfaceInstanceAccessExpr>(
                                    &published->receiver);
}

// Evaluates, in the block `frame` is lowering, the virtual interface a call
// names its import through, where it does, and answers the frame to lower the
// rest of the call through: the scope is reached for the extent and for each
// default left to it, and each names the one value, as the source evaluates
// the virtual interface once. Using one that holds null is an error whatever
// the import is (LRM 25.9), so a call that reaches the scope for nothing else
// is checked here. `bound` holds what the frame answered names, and outlives
// it.
template <ExprLowerer Lowerer>
auto BindDeclaringScope(
    Lowerer& lowerer, const WalkFrame& frame,
    const hir::ForeignImportDecl& import, const hir::ForeignImportRef& ref,
    std::vector<BoundExpr>& bound) -> diag::Result<WalkFrame> {
  const hir::InterfaceInstanceAccessExpr* held = DeclaringScopeHeld(ref);
  if (held == nullptr) return frame;
  if constexpr (std::same_as<Lowerer, ProcessLowerer>) {
    auto saved = lowerer.SaveValues(std::span(&held->handle, 1), frame);
    if (!saved) return std::unexpected(std::move(saved.error()));
    bound = *std::move(saved);
    std::ranges::copy(frame.bound_exprs, std::back_inserter(bound));
    const WalkFrame rest = frame.WithBoundExprs(bound);
    if (!import.is_context) {
      auto object = HeldInterfaceObject(lowerer, rest, *held);
      if (!object) return std::unexpected(std::move(object.error()));
      rest.Builder().AppendStmt(mir::ExprStmt{.expr = *object});
    }
    return rest;
  } else {
    throw InternalError(
        "BindDeclaringScope: only a procedural statement names a component "
        "through a virtual interface (LRM 25.9) -- please report this as a "
        "bug");
  }
}

// Makes the scope declaring a `context` import current (LRM 35.5.3), as the
// call reaches it: the instance where the declaration is an instance's, and the
// package or `$unit` scope itself where it stands in one (LRM Annex H.9.2),
// which the run knows by what it states of itself, having no object.
template <ExprLowerer Lowerer>
auto EnterDeclaringScope(
    Lowerer& lowerer, const WalkFrame& frame, bool is_task,
    const std::optional<hir::ImportDeclaringScope>& declaring_scope)
    -> diag::Result<void> {
  if (!declaring_scope.has_value()) {
    throw InternalError(
        "EnterDeclaringScope: a call of a `context` import names no scope "
        "declaring it -- please report this as a bug");
  }
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const auto enter = [&](support::BuiltinFn entry,
                         mir::ExprId scope) -> diag::Result<void> {
    AppendRuntimeEffectStmt(
        unit_lowerer, block, entry,
        {scope, BuildMachineBool(unit, block, is_task)});
    return {};
  };
  return std::visit(
      Overloaded{
          [&](const hir::OwnDeclaringScope& own) {
            return enter(
                support::BuiltinFn::kEnterDpiScope,
                BuildEnclosingScopeReceiver(
                    frame, unit, mir::EnclosingHops{.value = own.hops.value}));
          },
          [&](const hir::PublishedDeclaringScope& published) {
            return std::visit(
                Overloaded{
                    [&](const hir::RoutedObjectRef& routed) {
                      return enter(
                          support::BuiltinFn::kEnterDpiScope,
                          ScopeAtRouteEnd(lowerer, frame, routed.id));
                    },
                    [&](const hir::InterfaceInstanceAccessExpr& held)
                        -> diag::Result<void> {
                      auto object = HeldInterfaceObject(lowerer, frame, held);
                      if (!object) {
                        return std::unexpected(std::move(object.error()));
                      }
                      return enter(
                          support::BuiltinFn::kEnterDpiScope,
                          ObjectAs(block, *object, unit.builtins.scope_ptr));
                    }},
                published.receiver);
          },
          [&](const hir::NamespaceDeclaringScope& space) {
            return enter(
                support::BuiltinFn::kEnterNamespaceDpiScope,
                BuildNamespaceDeclarationsRead(
                    unit, block,
                    unit_lowerer.Hir()
                        .namespaces.KeyOf(space.owner)
                        .unit_name));
          }},
      *declaring_scope);
}

// Closes the extent a `context` import's foreign call runs inside (LRM 35.5.3)
// around `boundary`, whose statements the caller has already lowered into it.
// Entering names the declaration's scope; the cleanup gives back whatever was
// current before, on every way out -- a return, a raised effect, or falling off
// the end.
//
// Only a `context` import may reach an exported subroutine (LRM 35.5.3), so it
// is the only one whose execution the standard lets be told to stop while the
// foreign side holds it. The extent is therefore also where that is answered
// for: the foreign frame's own obligation is checked where it returns, and this
// execution leaves if it has been told to, which is the point it regains
// control at when the foreign side consumed no simulation time and suspended
// nothing.
template <ExprLowerer Lowerer>
auto CloseDpiScopeExtent(
    Lowerer& lowerer, const WalkFrame& frame, mir::Block&& boundary,
    bool is_task,
    const std::optional<hir::ImportDeclaringScope>& declaring_scope)
    -> diag::Result<void> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::Builder block = frame.Builder();
  auto entered = EnterDeclaringScope(lowerer, frame, is_task, declaring_scope);
  if (!entered) return entered;

  mir::Block cleanup;
  AppendRuntimeEffectStmt(
      unit_lowerer, block.Into(cleanup), support::BuiltinFn::kLeaveDpiScope,
      {});

  block.AppendFinally(std::move(boundary), std::move(cleanup));
  AppendRuntimeEffectStmt(
      unit_lowerer, block, support::BuiltinFn::kTakeDepartureIfDue, {});
  return {};
}

// Whether crossing the boundary takes statements rather than one expression.
// Four things ask for them. An actual not passed by value is held in storage
// of its own, made before the call and read back after it. A context import
// (LRM 35.5.3) may call back into SystemVerilog, so the scope the callback
// resolves against is pushed before the call and popped after. A default the
// call leaves to the scope is evaluated from what the call holds for the
// formals before it. And a virtual interface the call is made through is
// evaluated and checked ahead of the call (LRM 25.9). None of that fits in an
// expression, while a call asking for none of it is one.
//
// Settled before the first actual is lowered, because an expression belongs to
// the block it was lowered into and cannot move after.
[[nodiscard]] auto BoundaryTakesStatements(
    const hir::ForeignImportDecl& import, const hir::ForeignImportRef& ref,
    bool omits_any) -> bool {
  return import.is_context || omits_any || DeclaringScopeHeld(ref) != nullptr ||
         !std::ranges::all_of(import.params, PassedByValue);
}

// Fills `steps` with a function import call whose boundary takes statements:
// convert, call, convert the result. Answers the result, which lies in that
// block, or nothing where the function returns none.
template <ExprLowerer Lowerer>
auto PopulateForeignImportSteps(
    Lowerer& lowerer, BlockBuilder& steps, const hir::CallExpr& c,
    const hir::ForeignImportDecl& import, const hir::ForeignImportRef& ref,
    mir::TypeId result_type) -> diag::Result<std::optional<mir::ExprId>> {
  auto& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();

  std::vector<BoundExpr> bound;
  auto reached = BindDeclaringScope(lowerer, steps.Frame(), import, ref, bound);
  if (!reached) return std::unexpected(std::move(reached.error()));
  const WalkFrame& cframe = *reached;

  // LRM 35.5.3 instruments a call only where the import is `context`, so a
  // plain import's boundary is the sequence itself and stands inside no extent.
  mir::Block extent_body;
  const WalkFrame bframe =
      import.is_context ? cframe.WithBlock(&extent_body) : cframe;

  auto ret_temp =
      PopulateForeignImportBoundary(lowerer, bframe, c, import, ref);
  if (!ret_temp) return std::unexpected(std::move(ret_temp.error()));

  std::optional<mir::ExprId> result;
  if (ret_temp->has_value()) {
    mir::Builder body = bframe.Builder();
    const mir::ExprId returned = body.LocalPlace(
        **ret_temp, ScalarRepresentationType(unit, import.ret_abi));
    result = body.Add(FromScalarRepresentation(
        unit, body, returned, import.ret_abi, result_type));
    if (import.is_context) {
      // The value is settled inside the extent and read after it, so the
      // binding holding it is declared ahead of the extent.
      const mir::LocalId kept = DeclareLocal(
          cframe, steps.Body().Add(
                      BuildDefaultValueExpr(unit, steps.Body(), result_type)));
      Store(unit, body, body.LocalPlace(kept, result_type), *result);
      result = steps.Body().LocalPlace(kept, result_type);
    }
  }
  if (import.is_context) {
    auto closed = CloseDpiScopeExtent(
        lowerer, cframe, std::move(extent_body), false, ref.declaring_scope);
    if (!closed) return std::unexpected(std::move(closed.error()));
  }
  return result;
}

// That call as an expression. One returning nothing yields the empty product,
// as a call of any subroutine completing with no value does, since a place that
// takes an expression, the step of a `for` loop (LRM 12.7.1), takes a call of
// a void function too.
template <ExprLowerer Lowerer>
auto LowerForeignImportSequenced(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::ForeignImportDecl& import, const hir::ForeignImportRef& ref,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  auto result =
      PopulateForeignImportSteps(lowerer, steps, c, import, ref, result_type);
  if (!result) return std::unexpected(std::move(result.error()));
  if (result->has_value()) return steps.Build(**result);
  return steps.Build(steps.Body().Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = {}},
          .type = CompletionPayloadType(lowerer.Owner().Unit(), {})}));
}

// The task import call (LRM 35.5.2): a task has no SV return, so the call
// finishes as a coroutine -- the awaitable the caller drives, the same call
// protocol as a native task enable (LRM 35.8), uniform whether or not the
// foreign side consumes time. The boundary always crosses inside the closure,
// even where every actual is passed by value, because the await needs a
// coroutine to drive rather than a value to read. Calling the closure starts
// it: the call hands the body the box the closure is made in, and answers the
// coroutine the statement lowering awaits.
//
// A foreign task may consume simulation time, which it does by calling back an
// exported task that suspends. The foreign call therefore runs on a fiber whose
// native stack can be parked and resumed, and the call is a wait the caller
// stops at. Both facts are stated here as ordinary MIR -- a call building that
// wait over a closure of the whole boundary, and a stop at it -- rather than
// left for a backend to infer from the callee being a foreign task.
template <ExprLowerer Lowerer>
auto LowerForeignImportTask(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::ForeignImportDecl& import, const hir::ForeignImportRef& ref)
    -> diag::Result<mir::Expr> {
  auto& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();
  ClosureBuilder outer(unit, frame, support::ClosureKind::kFnOnce);

  std::vector<BoundExpr> bound;
  auto reached = BindDeclaringScope(lowerer, outer.Frame(), import, ref, bound);
  if (!reached) return std::unexpected(std::move(reached.error()));
  const WalkFrame& cframe = *reached;

  // What hands control to the foreign side here is the stop at the call's
  // wait, not the call inside the fiber: the scope has to be current before
  // the native stack is entered and still current when the fiber resumes, so
  // the extent is the stopping coroutine's. The whole stop is lowered through
  // the block that becomes the extent's body, so the closure and every operand
  // it captures resolve against one arena.
  mir::Block extent_body;
  const WalkFrame stop_frame =
      import.is_context ? cframe.WithBlock(&extent_body) : cframe;

  ClosureBuilder fiber_body(unit, stop_frame, support::ClosureKind::kFn);
  auto ret_temp = PopulateForeignImportBoundary(
      lowerer, fiber_body.Frame(), c, import, ref);
  if (!ret_temp) return std::unexpected(std::move(ret_temp.error()));

  mir::Builder body = stop_frame.Builder();
  const mir::ExprId fiber_id =
      BuildKeptClosure(unit, body, fiber_body.BuildVoid());
  const mir::ExprId runtime_id =
      body.Add(BuildCurrentRuntimeCallExpr(unit_lowerer.Unit()));
  // A foreign task may consume simulation time (LRM 35.5.1.1), so its call is
  // a wait like a delay's: the runtime makes the call as this execution stops
  // at it, on a stack of its own, and the execution carries on at once where
  // the call returned without consuming time.
  const mir::ExprId call_id = body.Add(
      mir::Expr{
          .data =
              mir::CallExpr{
                  .callee =
                      mir::Direct{
                          .target = support::BuiltinFn::kForeignTaskCall},
                  .arguments = {runtime_id, fiber_id}},
          .type = mir::WaitBuiltBy(
              unit.types, support::BuiltinFn::kForeignTaskCall)});
  body.AppendStmt(BuildStopStmt(unit_lowerer, stop_frame, call_id));
  if (import.is_context) {
    auto closed = CloseDpiScopeExtent(
        lowerer, cframe, std::move(extent_body), true, ref.declaring_scope);
    if (!closed) return std::unexpected(std::move(closed.error()));
  } else {
    // No exported subroutine ran inside a plain task's call, and what the task
    // returned may still have ended the run (LRM 35.9 item b).
    AppendRuntimeEffectStmt(
        unit_lowerer, body, support::BuiltinFn::kTakeDepartureIfDue, {});
  }
  return outer.BuildCallOnce();
}

}  // namespace

auto MakeForeignSignature(
    UnitLowerer& unit_lowerer, std::span<const hir::DpiParamAbi> params,
    support::DpiScalarAbi ret_abi, bool is_task) -> mir::CallableCode {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::CallableCode code{
      .params = {},
      .receiver = std::nullopt,
      .result_type = ForeignBoundaryReturnType(unit, ret_abi, is_task),
      .locals = {},
      .named_locals = {},
      .body = std::nullopt,
      .span = {},
      .caller_location = std::nullopt,
      .supplied_positions = std::nullopt,
      .can_unwind = true};
  CallableBindings bindings(unit, code);
  code.params.reserve(params.size());
  for (const auto& param : params) {
    code.params.push_back(
        bindings.DeclareAnonymous(ForeignBoundaryType(unit_lowerer, param)));
  }
  return code;
}

auto AddForeignImport(
    UnitLowerer& unit_lowerer, const hir::ForeignImportDecl& import)
    -> mir::CallableId {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const mir::CallableId symbol = unit.AddForeignCallable(
      mir::ForeignLinkage{.foreign_name = import.foreign_name},
      MakeForeignSignature(
          unit_lowerer, import.params, import.ret_abi, import.is_task));
  if (import.is_pure) return symbol;

  mir::CallableCode code = MakeForeignSignature(
      unit_lowerer, import.params, import.ret_abi, import.is_task);
  code.body.emplace();
  mir::Builder body(code.Body(), source::SpanId{});
  AppendRuntimeEffectStmt(
      unit_lowerer, body, support::BuiltinFn::kBeforeForeignCodeRuns, {});
  std::vector<mir::ExprId> arguments;
  arguments.reserve(code.params.size());
  for (const mir::LocalId param : code.params) {
    arguments.push_back(body.ReadLocal(param, code.locals.Get(param).type));
  }
  const mir::ExprId call =
      body.Add(MakeImportCall(unit, import, symbol, std::move(arguments)));
  if (code.result_type == unit.builtins.void_type) {
    body.AppendStmt(mir::ExprStmt{.expr = call});
  } else {
    body.AppendStmt(mir::ReturnStmt{.value = call});
  }
  return unit.AddNamespaceCallable(std::move(code));
}

template <ExprLowerer Lowerer>
auto LowerForeignImportCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::ForeignImportRef& ref, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  const hir::ForeignImportDecl& import =
      lowerer.Owner().Hir().foreign_imports.Get(ref.id);

  if (import.is_task) {
    return LowerForeignImportTask(lowerer, frame, c, import, ref);
  }
  if (BoundaryTakesStatements(
          import, ref, OmitsAny(lowerer.HirExprs(), RequiredOperands(c)))) {
    return LowerForeignImportSequenced(
        lowerer, frame, c, import, ref, result_type);
  }
  return LowerForeignImportDirect(lowerer, frame, c, import, ref, result_type);
}

template auto LowerForeignImportCall(
    ProcessLowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::ForeignImportRef& ref, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;
template auto LowerForeignImportCall(
    const StructuralScopeLowerer& lowerer, WalkFrame frame,
    const hir::CallExpr& c, const hir::ForeignImportRef& ref,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;

auto LowerForeignImportCallStmtForm(
    ProcessLowerer& lowerer, WalkFrame frame,
    const std::optional<std::string>& label, const hir::CallExpr& c,
    const hir::ForeignImportRef& ref)
    -> std::optional<diag::Result<mir::Stmt>> {
  const hir::ForeignImportDecl& import =
      lowerer.Owner().Hir().foreign_imports.Get(ref.id);

  // A task hands its enabler a coroutine to await, and a returning function
  // hands it the converted result, so both are expressions the caller
  // consumes. A boundary taking no statements is the foreign call itself.
  if (import.is_task || ReturnsValue(import) ||
      !BoundaryTakesStatements(
          import, ref, OmitsAny(lowerer.HirExprs(), RequiredOperands(c)))) {
    return std::nullopt;
  }

  BlockBuilder steps(frame);
  auto crossed = PopulateForeignImportSteps(
      lowerer, steps, c, import, ref,
      lowerer.Owner().Unit().builtins.void_type);
  if (!crossed) {
    return diag::Result<mir::Stmt>{std::unexpected(std::move(crossed.error()))};
  }
  mir::Stmt stmt = steps.BuildStatement();
  stmt.label = label;
  return diag::Result<mir::Stmt>{std::move(stmt)};
}

// Closes, in `block`, the region a foreign caller's call into the design runs
// inside around `body`, whose statements the caller has already built. The
// frame above belongs to another language, which no departure or error may
// unwind into (LRM 35.9): the region claims every departure and every error,
// the design's or the tool's -- which is reported and stops the execution where
// it is received -- and consumes it. Only the release of the whole stack once
// the run is over, which receiving raises again, passes through it. Whether a
// departure is due is answered again where control comes back to the design --
// at once at the boundary of a `context` import or of any imported task, and
// after a plain function at the execution's next suspension -- so landing it
// here loses nothing.
void CloseForeignCallerRegion(
    mir::CompilationUnit& unit, CallableBindings& bindings, mir::Builder block,
    mir::Block&& body) {
  const mir::TypeId effect_type =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kControlEffect);
  const mir::BlockId region = block.AddScope(std::move(body));
  const mir::LocalId caught = bindings.DeclareAnonymous(effect_type);
  const mir::BlockId consumed = block.AddScope(mir::Block{});
  block.AppendStmt(
      mir::TryStmt{.body = region, .caught = caught, .handler = consumed});
}

// Appends the return a foreign caller reaches where the call's region landed
// a departure or an error instead of answering. An exported name states it
// from whether it is a task and what its result crosses as, so its
// symbol and its entry answer alike. A task always returns the protocol's int
// (LRM 35.8), which the runtime answers -- and never hands back where the
// execution ended the run -- so a task's two ways out meet here, and a
// function returning nothing answers nothing. LRM 35.9 fixes
// that value for a task alone, so a function returning a value answers the
// zero of its result's C type, which needs no SystemVerilog type to state and,
// for a string, no storage to keep.
void ReturnTheFallbackAnswer(
    UnitLowerer& module, mir::Builder block, bool is_task,
    support::DpiScalarAbi ret_abi) {
  mir::CompilationUnit& unit = module.Unit();
  if (is_task) {
    block.AppendStmt(
        mir::ReturnStmt{
            .value = block.Add(
                mir::Expr{
                    .data =
                        mir::CallExpr{
                            .callee =
                                mir::Direct{
                                    .target = support::BuiltinFn::
                                        kExportedTaskReturnValue},
                            .arguments = {block.Add(
                                BuildCurrentRuntimeCallExpr(unit))}},
                    .type =
                        ForeignBoundaryReturnType(unit, ret_abi, is_task)})});
    return;
  }
  const mir::TypeId scalar = ScalarRepresentationType(unit, ret_abi);
  const auto zero = [&]() -> std::optional<mir::ExprId> {
    switch (ret_abi) {
      case support::DpiScalarAbi::kVoid:
        return std::nullopt;
      case support::DpiScalarAbi::kBitScalar:
      case support::DpiScalarAbi::kLogicScalar:
      case support::DpiScalarAbi::kByte:
      case support::DpiScalarAbi::kByteUnsigned:
      case support::DpiScalarAbi::kShortInt:
      case support::DpiScalarAbi::kShortIntUnsigned:
      case support::DpiScalarAbi::kInt:
      case support::DpiScalarAbi::kIntUnsigned:
      case support::DpiScalarAbi::kLongInt:
      case support::DpiScalarAbi::kLongIntUnsigned:
        return block.Add(
            mir::Expr{
                .data =
                    mir::CastExpr{
                        .operand = mir::BuildMachineIntLiteral(unit, block, 0)},
                .type = scalar});
      case support::DpiScalarAbi::kReal:
      case support::DpiScalarAbi::kShortReal:
        return block.Add(
            mir::Expr{
                .data = mir::FloatingLiteral{.value = 0.0}, .type = scalar});
      case support::DpiScalarAbi::kString:
        return block.Add(mir::MakeStringLiteral(scalar, ""));
      case support::DpiScalarAbi::kChandle:
        return block.Add(mir::Expr{.data = mir::NullLiteral{}, .type = scalar});
    }
    throw InternalError("ReturnTheFallbackAnswer: unknown DpiScalarAbi");
  };
  block.AppendStmt(mir::ReturnStmt{.value = zero()});
}

// Closes an export entry around the boundary `body`: the checks of LRM 35.5.3,
// 35.8 and 35.9 item d on where the call came from, then the departure an
// execution that must stop owes before any statement of the body runs -- the
// foreign side may call in again after a disable or after the run ended, and
// nothing of the design runs then -- all inside the region that lands whatever
// no region of the body claimed, then the fallback answer. The body is paired
// with what every way back to the foreign caller owes: what the design wrote
// to standard output reaches it before the foreign frame runs again (LRM 35).
void CloseForeignExportEntry(
    UnitLowerer& module, CallableBindings& bindings, mir::Builder entry,
    mir::Block&& body, bool is_task, support::DpiScalarAbi ret_abi) {
  mir::Block ran;
  mir::Builder ran_builder = entry.Into(ran);
  AppendRuntimeEffectStmt(
      module, ran_builder, support::BuiltinFn::kCheckExportReachable,
      {BuildMachineBool(module.Unit(), ran_builder, is_task)});
  AppendRuntimeEffectStmt(
      module, ran_builder, support::BuiltinFn::kTakeDepartureIfDue, {});
  mir::Block back_to_the_caller;
  AppendRuntimeEffectStmt(
      module, ran_builder.Into(back_to_the_caller),
      support::BuiltinFn::kBeforeForeignCodeRuns, {});
  ran_builder.AppendFinally(std::move(body), std::move(back_to_the_caller));
  CloseForeignCallerRegion(module.Unit(), bindings, entry, std::move(ran));
  ReturnTheFallbackAnswer(module, entry, is_task, ret_abi);
}

auto SynthesizeForeignExportEntry(
    UnitLowerer& module, const WalkFrame& context_frame,
    mir::CallableTarget target, mir::TypeId result_type,
    const hir::ForeignExportDecl& export_decl) -> ForeignExportEntry {
  mir::CompilationUnit& unit = module.Unit();

  // An exported task lowers to a coroutine -- the result type is the call
  // protocol -- while a function's result is its payload directly.
  const bool is_task = unit.types.Get(result_type).Is<mir::CoroutineType>();

  // The entry publishes the same signature an import of the same shape would,
  // and then defines it -- which is the whole difference between the two
  // directions of the boundary.
  mir::CallableCode code = MakeForeignSignature(
      module, export_decl.params, export_decl.ret_abi, is_task);
  const std::vector<mir::LocalId> params = code.params;

  // The prototype the program-global symbol publishes, which is the entry's own
  // formals and result. The entry leads with the scope it was found in, which
  // the symbol supplies and the prototype never mentions, so this is read
  // before the scope joins the formals.
  const mir::TypeId signature = mir::FunctionTypeOf(unit.types, code);

  // The entry was written nowhere of its own, so it stands where the subroutine
  // it calls is declared.
  code.span = unit.callables.Get(target.callable).code.span;
  code.body.emplace();
  CallableBindings bindings(unit, code);
  mir::Builder entry(code.Body(), source::SpanId{});

  // The boundary's own statements, which the entry's region closes around once
  // they are built.
  mir::Block body;
  mir::Builder body_builder = entry.Into(body);

  const mir::LocalId scope_param =
      bindings.DeclareAnonymous(unit.builtins.scope_ptr);
  code.params.insert(code.params.begin(), scope_param);

  const WalkFrame body_frame =
      context_frame.WithBlock(&body).WithBindings(&bindings);

  // A subroutine of an instance (LRM 8.6) dispatches on a `self`, narrowed from
  // the generic scope this entry was reached on -- valid because the lookup
  // that found the entry found it on that very scope -- and bound as a body
  // local first so the whole body (recovery, conversion, call, writeback) is
  // MIR a backend renders mechanically. A subroutine of a namespace (LRM 26.3)
  // runs against no instance, so its entry hands the scope on to nothing.
  using Receiver = std::optional<mir::ExprId>;
  const auto refuse = [](std::string_view declarer) -> Receiver {
    throw InternalError(
        std::format(
            "SynthesizeForeignExportEntry: an exported subroutine is a "
            "callable {} declares -- please report this as a bug",
            declarer));
  };
  const Receiver receiver = std::visit(
      Overloaded{
          [&](const mir::DeclaredByClass&) -> Receiver {
            const mir::TypeId self_type =
                context_frame.current_class.cls->self_pointer_type;
            const mir::LocalId self_local =
                bindings.Declare(ReceiverOrigin{}, self_type);
            const mir::ExprId narrowed = body_builder.Add(
                mir::Expr{
                    .data =
                        mir::CastExpr{
                            .operand = body_builder.ReadLocal(
                                scope_param, unit.builtins.scope_ptr)},
                    .type = self_type});
            body_builder.AppendStmt(
                mir::LocalDeclStmt{.target = self_local, .init = narrowed});
            return BuildObjectDeref(
                unit, body_builder,
                body_builder.LocalPlace(self_local, self_type));
          },
          [](const mir::DeclaredByNamespace&) -> Receiver {
            return std::nullopt;
          },
          [&](const mir::ConstructsClass&) {
            return refuse("a class's construction");
          },
          [&](const mir::DeclaredByClosure&) { return refuse("a closure"); },
          [&](const mir::DeclaredByRecord&) { return refuse("a record"); }},
      unit.OwnerOf(target.callable));

  // Where formal `i`'s C representation lies, and its type: a formal passed
  // by value is the representation, and one passed by reference points at the
  // first element of it, which is the whole read as the C array or structure
  // it is the start of. An exported subroutine cannot take an open array (LRM
  // 35.5.6.1, Annex H.8.2), and its declaration is rejected before any of this
  // runs.
  struct Presented {
    mir::TypeId type;
    PlaceIn place;
  };
  const auto presented = [&](std::size_t i) -> Presented {
    const hir::DpiParamAbi& p = export_decl.params[i];
    const mir::LocalId param = params[i];
    const mir::TypeId param_type = code.locals.Get(param).type;
    return std::visit(
        Overloaded{
            [&](const support::DpiByValue&) {
              return Presented{
                  .type = param_type,
                  .place = [param, param_type](mir::Builder in) {
                    return in.LocalPlace(param, param_type);
                  }};
            },
            [&](const support::DpiByReference&) {
              const mir::TypeId whole =
                  RepresentationType(module, p.representation, std::nullopt);
              const mir::TypeId pointer = mir::BorrowedPointerTo(
                  unit.types, whole,
                  support::DpiDirectionWritesBack(p.direction)
                      ? support::Mutability::kMutable
                      : support::Mutability::kReadOnly);
              return Presented{
                  .type = whole,
                  .place = [&unit, param, param_type, pointer,
                            whole](mir::Builder in) {
                    return in.Deref(
                        unit.types,
                        AtFormalType(
                            in, in.ReadLocal(param, param_type), pointer),
                        whole);
                  }};
            },
            [&](const support::DpiByHandle&) -> Presented {
              throw InternalError(
                  "SynthesizeForeignExportEntry: an export declared an "
                  "open-array formal -- please report this as a bug");
            }},
        p.passing);
  };

  // The completion payload's components, in the callee's payload order: the
  // function return (when non-void) first, then each `output` / `inout` formal
  // in declaration order, so each component's index lines up with the payload
  // the callee returns. An `inout` is written back against what it held on the
  // way in, which an `output` has none of.
  struct ReturnedValue {};
  struct OutputFormal {
    std::size_t param_index;
  };
  struct InoutFormal {
    std::size_t param_index;
    mir::LocalId held_before;
  };
  struct Component {
    mir::TypeId sv_type;
    std::variant<ReturnedValue, OutputFormal, InoutFormal> role;
  };
  std::vector<Component> components;
  const bool has_return = export_decl.ret_abi != support::DpiScalarAbi::kVoid;
  if (has_return) {
    components.push_back(
        Component{
            .sv_type = module.TranslateType(export_decl.ret_sv_type),
            .role = ReturnedValue{}});
  }

  // Convert each `input` / `inout` argument into an SV local before the call,
  // so the read of an `inout`'s incoming value is sequenced ahead of the
  // write-back that later overwrites it, and multiple arguments do not alias
  // inside one nested call expression. An `output` formal is not a method
  // parameter -- it rides the completion payload (LRM 13.5).
  std::vector<mir::ExprId> call_args;
  const auto read_in = [&](std::size_t i, mir::TypeId sv_type) -> mir::LocalId {
    const hir::DpiParamAbi& p = export_decl.params[i];
    const mir::LocalId sv_in = DeclareLocal(
        body_frame,
        body_builder.Add(BuildDefaultValueExpr(unit, body_builder, sv_type)));
    const Presented c = presented(i);
    Convert(
        Conversion{.unit_lowerer = &module, .toward = BackToValue{}},
        body_frame, p.representation.dimensions, p.representation.element,
        c.type, sv_type, c.place, [sv_in, sv_type](mir::Builder in) {
          return in.LocalPlace(sv_in, sv_type);
        });
    call_args.push_back(body_builder.ReadLocal(sv_in, sv_type));
    return sv_in;
  };
  for (std::size_t i = 0; i < export_decl.params.size(); ++i) {
    const hir::DpiParamAbi& p = export_decl.params[i];
    const mir::TypeId sv_type = module.TranslateType(p.sv_type);
    switch (p.direction) {
      case support::DpiDirection::kInput:
        read_in(i, sv_type);
        break;
      case support::DpiDirection::kInout: {
        const mir::LocalId sv_in = read_in(i, sv_type);
        components.push_back(
            Component{
                .sv_type = sv_type,
                .role = InoutFormal{.param_index = i, .held_before = sv_in}});
        break;
      }
      case support::DpiDirection::kOutput:
        components.push_back(
            Component{
                .sv_type = sv_type, .role = OutputFormal{.param_index = i}});
        break;
    }
  }
  // Foreign code reads SystemVerilog data only through the exports it calls
  // (LRM 35.5.3), so an evaluation of a waited expression that called into it
  // is what the function reports into; with none in progress, it reports
  // nowhere and runs.
  if (const std::optional<mir::TypeId> report = ReportParamTypeOf(
          unit, is_task ? hir::SubroutineKind::kTask
                        : hir::SubroutineKind::kFunction)) {
    call_args.push_back(body_builder.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = support::BuiltinFn::kEvaluationInProgress},
            {body_builder.Add(BuildCurrentRuntimeCallExpr(module.Unit()))},
            *report)));
  }

  // The completion payload the writeback loop below destructures is the
  // exported subroutine's result either way; for a task it is the coroutine's
  // payload, reached past the protocol.
  const mir::TypeId method_result_type = result_type;
  const mir::TypeId payload_type =
      is_task
          ? unit.types.Get(method_result_type).Get<mir::CoroutineType>().payload
          : method_result_type;
  const mir::ExprId method_call = body_builder.Add(
      mir::Expr{
          .data =
              mir::CallExpr{
                  .callee = mir::Direct{.target = target, .receiver = receiver},
                  .arguments = std::move(call_args)},
          .type = method_result_type});

  // The foreign caller is synchronous C and cannot await the task body, so the
  // entry point drives the coroutine to completion here; a function call
  // already yields its payload.
  const mir::ExprId completion_source =
      is_task ? body_builder.Add(
                    mir::Expr{
                        .data =
                            mir::CallExpr{
                                .callee =
                                    mir::Direct{
                                        .target = support::BuiltinFn::
                                            kRunExportedTaskToCompletion},
                                .arguments = {method_call}},
                        .type = payload_type})
              : method_call;

  // Bind the completion value to a local every component projects out of. A
  // completion is a product at every count, so it binds the same way whether or
  // not anything is projected back out of it.
  const mir::LocalId completion = bindings.DeclareAnonymous(payload_type);
  body_builder.AppendStmt(
      mir::LocalDeclStmt{.target = completion, .init = completion_source});
  const auto component_place = [&](std::size_t k) -> PlaceIn {
    const base::ComponentIndex position{static_cast<std::uint32_t>(k)};
    const mir::TypeId sv_type = components[k].sv_type;
    return [completion, payload_type, position, sv_type](mir::Builder in) {
      return in.Add(
          mir::MakeFieldAccessExpr(
              in.LocalPlace(completion, payload_type),
              mir::ComponentFieldTarget{.position = position}, sv_type));
    };
  };

  // Writes component `k` back through formal `i`, in `frame`'s block, into the
  // representation the foreign caller lent.
  const auto write_back = [&](const WalkFrame& frame, std::size_t k,
                              std::size_t i) {
    const hir::DpiParamAbi& p = export_decl.params[i];
    const Presented c = presented(i);
    Convert(
        Conversion{
            .unit_lowerer = &module,
            .toward =
                IntoRepresentation{
                    .hold = ForeignHold::kUntilTheImportReturns}},
        frame, p.representation.dimensions, p.representation.element, c.type,
        components[k].sv_type, c.place, component_place(k));
  };

  // An `output` is always written. An `inout` is written only where the
  // subroutine changed it: SystemVerilog writes an address into an inout string
  // only where it effects a change, so the caller keeps its own pointer and the
  // storage behind it (LRM Annex H.8.10), and for every other representation
  // writing back what was there is the same as not writing. A change is any
  // changed bit, so an x or a z, and a real's sign, each count as one.
  for (std::size_t k = 0; k < components.size(); ++k) {
    std::visit(
        Overloaded{
            [&](const ReturnedValue&) {},
            [&](const OutputFormal& output) {
              write_back(body_frame, k, output.param_index);
            },
            [&](const InoutFormal& inout) {
              mir::Block changed;
              write_back(body_frame.WithBlock(&changed), k, inout.param_index);
              const mir::ExprId lhs =
                  body_builder.Read(component_place(k)(body_builder));
              const mir::ExprId rhs = body_builder.ReadLocal(
                  inout.held_before, components[k].sv_type);
              const mir::ExprId same =
                  BuildBitIdentity(unit, body_builder, lhs, rhs);
              body_builder.AppendIfThen(
                  BuildConditionNot(unit, body_builder, same),
                  std::move(changed));
            }},
        components[k].role);
  }

  if (has_return) {
    const mir::ExprId returned = ToScalarRepresentation(
        module, body_builder,
        body_builder.Read(component_place(0)(body_builder)),
        export_decl.ret_abi, ForeignHold::kUntilTheImportReturns);
    body_builder.AppendStmt(mir::ReturnStmt{.value = returned});
  }

  CloseForeignExportEntry(
      module, bindings, entry, std::move(body), is_task, export_decl.ret_abi);

  // The entry's identity is its linkage name: it is a program-global symbol in
  // the DPI name space, not an SV declaration the source can call (LRM 35.4,
  // 35.7), so it shares no name with the subroutine it dispatches into.
  return ForeignExportEntry{
      .code = std::move(code),
      .linkage = mir::ForeignLinkage{.foreign_name = export_decl.foreign_name},
      .signature = signature,
      .is_task = is_task,
      .ret_abi = export_decl.ret_abi};
}

void PublishForeignScopeName(
    UnitLowerer& module, const ForeignExportEntry& exported) {
  mir::CompilationUnit& unit = module.Unit();
  const mir::ForeignLinkage& linkage = exported.linkage;
  // Two scopes of one unit may export one name (LRM 35.4), and both the
  // prototype and the definition are the same either way, so the second states
  // nothing new. Across units the repeat is what this symbol's linkage is for;
  // within one artifact it would simply be a name stated twice.
  const bool already = std::ranges::any_of(
      unit.foreign_scope_entries, [&](const mir::ForeignScopeEntry& stated) {
        return stated.linkage.foreign_name == linkage.foreign_name;
      });
  if (already) {
    return;
  }

  const mir::MachineFunctionType prototype =
      unit.types.Get(exported.signature).Get<mir::MachineFunctionType>();

  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.body.emplace();
  CallableBindings bindings(unit, code);

  // Resolving the entry is the design's own work and can fail as the design's
  // error -- a call from outside a `context` import's call, a scope that
  // declares no such export -- so it runs inside the same region the entry
  // stands in, and answers the same fallback where that landed.
  mir::Block body;
  mir::Builder entry_at(code.Body(), source::SpanId{});
  mir::Builder body_builder = entry_at.Into(body);

  std::vector<mir::TypeId> entry_params{unit.builtins.scope_ptr};
  for (const mir::TypeId type : prototype.params) {
    code.params.push_back(bindings.DeclareAnonymous(type));
    entry_params.push_back(type);
  }
  code.result_type = prototype.result;

  const mir::LocalId scope = bindings.DeclareAnonymous(unit.builtins.scope_ptr);
  body_builder.AppendStmt(
      mir::LocalDeclStmt{
          .target = scope,
          .init = body_builder.Add(
              mir::Expr{
                  .data =
                      mir::CallExpr{
                          .callee =
                              mir::Direct{
                                  .target =
                                      support::BuiltinFn::kCurrentExportScope},
                          .arguments = {}},
                  .type = unit.builtins.scope_ptr})});

  const mir::ExprId name = body_builder.Add(
      mir::MakeStringLiteral(
          unit.builtins.machine_c_string, linkage.foreign_name));
  const mir::ExprId entry = body_builder.Add(
      mir::Expr{
          .data =
              mir::CallExpr{
                  .callee =
                      mir::Direct{
                          .target = support::BuiltinFn::kFindExportEntry},
                  .arguments = {name}},
          .type = mir::ErasedFunction(unit.types)});

  const mir::ExprId restored = body_builder.Add(
      mir::Expr{
          .data = mir::CastExpr{.operand = entry},
          .type = unit.types.Intern(
              mir::Type{mir::MachineFunctionType{
                  .params = std::move(entry_params),
                  .result = prototype.result}})});
  std::vector<mir::ExprId> call_args;
  call_args.reserve(code.params.size() + 1);
  call_args.push_back(body_builder.ReadLocal(scope, unit.builtins.scope_ptr));
  for (const mir::LocalId param : code.params) {
    call_args.push_back(
        body_builder.ReadLocal(param, code.locals.Get(param).type));
  }
  const mir::ExprId call = body_builder.Add(
      mir::Expr{
          .data =
              mir::CallExpr{
                  .callee = mir::Indirect{.code = restored},
                  .arguments = std::move(call_args)},
          .type = prototype.result});
  if (unit.types.Get(prototype.result).Is<mir::VoidType>()) {
    body_builder.AppendStmt(mir::ExprStmt{.expr = call});
    body_builder.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
  } else {
    body_builder.AppendStmt(mir::ReturnStmt{.value = call});
  }
  CloseForeignCallerRegion(unit, bindings, entry_at, std::move(body));
  ReturnTheFallbackAnswer(module, entry_at, exported.is_task, exported.ret_abi);

  unit.foreign_scope_entries.push_back(
      mir::ForeignScopeEntry{
          .linkage = linkage,
          .signature = exported.signature,
          .definition = std::move(code)});
}

}  // namespace lyra::lowering::hir_to_mir
