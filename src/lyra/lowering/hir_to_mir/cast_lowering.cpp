#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"

#include <format>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/lowering/hir_to_mir/bitstream.hpp"
#include "lyra/lowering/hir_to_mir/equivalence_identity.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant_folding.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A conversion into a real type, named for which conversion this is: landing a
// machine integer (LRM 6.12.1) and reshaping across precisions are two
// operations, and the operand's type is not what tells them apart.
auto MakeRealConversionCall(
    support::BuiltinFn entry, mir::ExprId operand_id, mir::TypeId dst_type)
    -> mir::Expr {
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{.target = entry, .type_arguments = {dst_type}},
              .arguments = {operand_id}},
      .type = dst_type};
}

// The language defines no conversion between the two types, so the front end
// refuses a program asking for one, and whatever asked here stated a
// conversion no program wrote.
[[noreturn]] void RefuseConversion(std::string_view into) {
  throw InternalError(
      std::format(
          "BuildValueConversion: the operand's type has no conversion into {}",
          into));
}

auto ToReal(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  const mir::Type& source = unit.types.Get(block.Get(operand).type);
  // LRM 6.12.1: crossing precisions is the destination type's own conversion.
  if (source.Is<mir::RealType>()) {
    return MakeRealConversionCall(
        support::BuiltinFn::kConvertFrom, operand, destination);
  }
  if (source.IsIntegral()) {
    return MakeRealConversionCall(
        support::BuiltinFn::kFromIntegral, operand, destination);
  }
  RefuseConversion("a real");
}

auto ToIntegral(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  const mir::Type& source = unit.types.Get(block.Get(operand).type);
  // LRM 6.12.1: the real rounded to the nearest integer, kept to the
  // destination's width.
  if (source.Is<mir::RealType>()) {
    return mir::Expr{
        .data =
            mir::CallExpr{
                .callee =
                    mir::Direct{
                        .target = support::BuiltinFn::kToIntegral,
                        .receiver = operand,
                        .type_arguments = {destination}},
                .arguments = {}},
        .type = destination};
  }
  if (source.IsIntegral()) {
    return mir::MakeIntegralConversion(
        unit, block.Body(), operand, destination);
  }
  // LRM 5.9: text right-justified into the destination type, every byte kept;
  // a string is read as its characters.
  if (source.IsDeclaredBy(support::LibraryDecl::kByteString) ||
      source.IsDeclaredBy(support::LibraryDecl::kString)) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), support::BuiltinFn::kIntegralFromText, std::nullopt,
        {ConvertToType(unit, block, operand, unit.builtins.byte_string)},
        destination);
  }
  RefuseConversion("an integral type");
}

auto ToString(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  const mir::Type& source = unit.types.Get(block.Get(operand).type);
  // An unpacked array of bytes read as the string its characters make, which
  // holds no zero character (LRM 21.3.3, 6.16).
  if (IsArrayOfBytes(unit, block.Get(operand).type)) {
    return block.Get(BuildFromBitVec(
        unit, block, CharactersOf(unit, block, operand), destination));
  }
  // LRM 6.16: a bit pattern read as a string. A constant's bytes are fixed
  // before the program runs, so its string is stated as the string it is.
  if (source.IsIntegral()) {
    if (std::optional<std::string> text =
            mir::FoldStringFromBits(unit, block.Get(operand))) {
      return mir::Expr{
          .data =
              mir::CallExpr{
                  .callee = mir::Construct{},
                  .arguments = {block.Add(
                      mir::MakeStringLiteral(destination, *std::move(text)))}},
          .type = destination};
    }
    return mir::Expr{
        .data =
            mir::CallExpr{
                .callee =
                    mir::Direct{.target = support::BuiltinFn::kStringFromBits},
                .arguments = {operand}},
        .type = destination};
  }
  RefuseConversion("a string");
}

// The characters a string or an unpacked array of bytes holds, read as text, a
// zero one included, which is what a scan of either reads (LRM 21.3.4.3) and
// what a line written of a string writes.
auto ToText(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  if (unit.types.Get(block.Get(operand).type)
          .IsDeclaredBy(support::LibraryDecl::kString)) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), support::BuiltinFn::kStringAsText, operand, {},
        destination);
  }
  if (IsArrayOfBytes(unit, block.Get(operand).type)) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), support::BuiltinFn::kByteStringOfCharacters,
        std::nullopt, {CharactersOf(unit, block, operand)}, destination);
  }
  RefuseConversion("text");
}

// LRM 7.8.1: a wildcard index is any integral value, kept at the type it was
// written in and identified by its magnitude, so the index is built over the
// value as it is.
auto ToWildcardIndex(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  if (unit.types.Get(block.Get(operand).type).IsIntegral()) {
    return mir::Expr{
        .data =
            mir::CallExpr{.callee = mir::Construct{}, .arguments = {operand}},
        .type = destination};
  }
  RefuseConversion("a wildcard index");
}

// The bits text `operand` spells, as a run of bits, the first character most
// significant: the characters of text or of a string, or an integral value's
// bytes, which a string literal is (LRM 5.9), a value whose width is no whole
// number of bytes read as though zero-filled on its left to one (LRM 6.16). A
// run of bits is already the stream of the characters a conversion read.
auto RunOfText(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand)
    -> mir::ExprId {
  const mir::Type& source = unit.types.Get(block.Get(operand).type);
  if (source.IsDeclaredBy(support::LibraryDecl::kBitVec)) {
    return operand;
  }
  if (source.IsDeclaredBy(support::LibraryDecl::kByteString)) {
    return block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), support::BuiltinFn::kByteStringToBitVec,
            operand, {}, unit.builtins.bit_vec));
  }
  if (source.IsDeclaredBy(support::LibraryDecl::kString)) {
    return CharactersOf(unit, block, operand);
  }
  if (!source.IsIntegral()) {
    RefuseConversion("an unpacked array of bytes");
  }
  const mir::IntegralType& bits = source.Integral();
  const mir::TypeId whole_bytes = mir::PackedVectorOf(
      unit.types, (bits.bit_width + 7) / 8 * 8, bits.state_kind);
  const mir::ExprId as_written = AtType(
      unit, block, operand,
      mir::PackedVectorOf(unit.types, bits.bit_width, bits.state_kind));
  return BuildRunOf(unit, block, AtType(unit, block, as_written, whole_bytes));
}

// LRM 5.9, 7.6: text assigned to an unpacked array of bytes, its first
// character at the array's left bound. A fixed-size array keeps its count, the
// text's run cut to the bits it holds or followed by zero bits, the element
// default; a dynamic array or a queue holds an element per character, a
// bounded queue then keeping what its bound admits (LRM 7.10.5).
auto ArrayOfBytesHolding(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  const mir::ExprId run = RunOfText(unit, block, operand);
  const std::optional<mir::StreamShape> fixed =
      mir::FixedStreamShapeOf(unit, destination);
  if (!fixed.has_value()) {
    return block.Get(BuildFromBitVec(unit, block, run, destination));
  }
  return block.Get(
      BuildFromRunLeftAligned(unit, block, run, *fixed, destination));
}

// Whether `type` is an unpacked array of any of the four kinds.
auto IsUnpackedArrayKind(const mir::Type& type) -> bool {
  return type.ContainerElementType().has_value();
}

// Whether the two arrays are of one kind at their outermost dimension: both of
// fixed size, or both declared by one declaration of the library's.
auto AreOneKind(const mir::Type& a, const mir::Type& b) -> bool {
  if (a.Is<mir::UnpackedArrayType>() || b.Is<mir::UnpackedArrayType>()) {
    return a.Is<mir::UnpackedArrayType>() && b.Is<mir::UnpackedArrayType>();
  }
  const auto* left = a.As<mir::LibraryType>();
  const auto* right = b.As<mir::LibraryType>();
  return left != nullptr && right != nullptr && left->decl == right->decl;
}

// The type of the array kind `array` is -- its count, its bound, its index
// type -- holding elements of `element`.
auto WithElement(
    const mir::TypePool& types, mir::TypeId array, mir::TypeId element)
    -> mir::TypeId {
  const mir::Type& held = types.Get(array);
  if (const auto* fixed = held.As<mir::UnpackedArrayType>()) {
    return types.Intern(
        mir::Type{mir::UnpackedArrayType{
            .element_type = element, .count = fixed->count}});
  }
  if (held.IsRunTimeSizedArray()) {
    return mir::WithElementType(types, array, element);
  }
  RefuseConversion("an array of another element type");
}

// The operation `type`'s body answers at `arguments`, asked of `operand`, as
// a value of `result`: the body borrows what it is asked of.
auto CallBoundFreeOperation(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::ValueOperation operation, mir::TypeId type, mir::ExprId operand,
    mir::TypeId result, std::vector<mir::TypeId> arguments = {}) -> mir::Expr {
  const mir::ExprId borrowed = mir::Borrow(unit, block, operand);
  const bool asked_of_the_value = support::ReachesAReceiver(operation);
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target =
                          mir::TypeOperationTarget{
                              .type = type,
                              .answers = operation,
                              .arguments = std::move(arguments)},
                      .receiver = asked_of_the_value
                                      ? std::optional<mir::ExprId>{borrowed}
                                      : std::nullopt},
              .arguments = asked_of_the_value ? std::vector<mir::ExprId>{}
                                              : std::vector{borrowed}},
      .type = result};
}

// The array of `destination` taking `operand`'s elements as they are (LRM
// 7.6), an array of its element type and of another kind, or a queue of
// another bound, which the destination then holds to its own (LRM 7.10.5).
// Taking another array's elements is the destination's own body, at the
// source's type.
auto ArrayTakingElementsOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  const mir::TypeId source = block.Get(operand).type;
  const mir::Type& to = unit.types.Get(destination);
  if (to.IsDeclaredBy(support::LibraryDecl::kDynamicArray)) {
    return CallBoundFreeOperation(
        unit, block, support::BuiltinFn::kDynamicArrayFromArray, destination,
        operand, destination, {source});
  }
  if (to.IsDeclaredBy(support::LibraryDecl::kQueue)) {
    return CallBoundFreeOperation(
        unit, block, support::BuiltinFn::kQueueFromArray, destination, operand,
        destination, {source});
  }
  if (!to.Is<mir::UnpackedArrayType>()) {
    RefuseConversion("an array of another kind");
  }
  const mir::Type& from = unit.types.Get(source);
  if (!from.IsDeclaredBy(support::LibraryDecl::kDynamicArray) &&
      !from.IsDeclaredBy(support::LibraryDecl::kQueue)) {
    RefuseConversion("an array of another kind");
  }
  return CallBoundFreeOperation(
      unit, block, support::BuiltinFn::kUnpackedArrayFromArray, destination,
      operand, destination, {source});
}

// LRM 7.6: an array assigned to an array of another type, which the front end
// admits only where the two differ in kind at their outermost dimension or in
// the bounds of the queues they hold, every element type below being
// equivalent (LRM 6.22.2). The outermost kind changes first, the elements
// crossing as they are, so what is left differs only in bounds. Then a queue
// keeps what its own bound admits (LRM 7.10.5), and where queues below the
// outermost dimension are bounded the value passes through the form with no
// queue bounded, which every type equivalent to it shares, each element built
// afresh on the way out.
auto ToArrayOfAnotherType(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  const mir::TypeId source = block.Get(operand).type;
  if (source == destination) {
    return block.Get(operand);
  }
  const mir::Type& from = unit.types.Get(source);
  const mir::Type& to = unit.types.Get(destination);
  const mir::TypeId element = *from.ContainerElementType();
  if (!AreOneKind(from, to)) {
    const mir::TypeId reshaped = WithElement(unit.types, destination, element);
    const mir::Expr built =
        ArrayTakingElementsOf(unit, block, operand, reshaped);
    if (reshaped == destination) {
      return built;
    }
    return ToArrayOfAnotherType(unit, block, block.Add(built), destination);
  }
  if (element == *to.ContainerElementType()) {
    return ArrayTakingElementsOf(unit, block, operand, destination);
  }
  const mir::TypeId bound_free = WithoutQueueBounds(unit.types, source);
  if (bound_free != WithoutQueueBounds(unit.types, destination)) {
    RefuseConversion("an array of a type not equivalent to it");
  }
  const mir::ExprId freed = block.Add(
      HoldsBoundedQueueBelow(unit.types, source)
          ? CallBoundFreeOperation(
                unit, block, support::BoundFreeItem::kToBoundFree, source,
                operand, bound_free)
          : ToArrayOfAnotherType(unit, block, operand, bound_free));
  if (!HoldsBoundedQueueBelow(unit.types, destination)) {
    return ToArrayOfAnotherType(unit, block, freed, destination);
  }
  return CallBoundFreeOperation(
      unit, block, support::BoundFreeItem::kFromBoundFree, destination, freed,
      destination);
}

auto ToFixedSizeArray(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  const mir::Type& source = unit.types.Get(block.Get(operand).type);
  if (IsUnpackedArrayKind(source)) {
    return ToArrayOfAnotherType(unit, block, operand, destination);
  }
  if (IsArrayOfBytes(unit, destination)) {
    return ArrayOfBytesHolding(unit, block, operand, destination);
  }
  RefuseConversion("a fixed-size unpacked array");
}

// A dynamic array, a queue or an associative array is assigned another array
// (LRM 7.6, 7.9.9), and a dynamic array or a queue of bytes text (LRM 5.9).
auto ToContainer(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  if (IsUnpackedArrayKind(unit.types.Get(block.Get(operand).type))) {
    return ToArrayOfAnotherType(unit, block, operand, destination);
  }
  if (IsArrayOfBytes(unit, destination)) {
    return ArrayOfBytesHolding(unit, block, operand, destination);
  }
  RefuseConversion("an array");
}

// LRM 8.14: an object of a subclass is also an object of its base class, so a
// handle to one is a value of a variable declared with the base class, and of
// one declared with an interface class it implements (LRM 8.26.5). The object
// is unchanged and only the handle's declared class differs.
auto ToClassHandle(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand,
    mir::TypeId destination) -> mir::Expr {
  if (unit.types.Get(block.Get(operand).type).Is<mir::ManagedRefType>()) {
    return mir::Expr{
        .data = mir::CastExpr{.operand = operand}, .type = destination};
  }
  RefuseConversion("a class handle");
}

}  // namespace

auto IsArrayOfBytes(const mir::CompilationUnit& unit, mir::TypeId type)
    -> bool {
  const mir::Type& array = unit.types.Get(type);
  if (!array.Is<mir::UnpackedArrayType>() && !array.IsRunTimeSizedArray()) {
    return false;
  }
  const auto* element =
      unit.types.Get(*array.ContainerElementType()).As<mir::IntegralType>();
  return element != nullptr && element->bit_width == 8 &&
         element->state_kind == mir::IntegralStateKind::kTwoState;
}

auto TypeReadInto(const mir::CompilationUnit& unit, mir::TypeId variable)
    -> mir::TypeId {
  if (IsArrayOfBytes(unit, variable)) return unit.builtins.bit_vec;
  const mir::Type& type = unit.types.Get(variable);
  if (!type.IsDeclaredBy(support::LibraryDecl::kString) && !type.IsIntegral() &&
      !type.Is<mir::RealType>()) {
    throw InternalError(
        "TypeReadInto: text is read into a variable of a type no conversion "
        "stores into");
  }
  return variable;
}

auto CharactersOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId text)
    -> mir::ExprId {
  diag::Result<mir::ExprId> stream =
      BuildToBitstream(unit, block, text, block.CurrentSpan());
  if (!stream) {
    throw InternalError(
        "CharactersOf: text has a stream of bits whatever its kind -- please "
        "report this as a bug");
  }
  return BuildRunOf(unit, block, *stream);
}

auto BuildToInt64Call(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id) -> mir::ExprId {
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kToInt64, operand_id, {},
          unit.builtins.machine_int64));
}

auto BuildValueConversion(
    const mir::CompilationUnit& unit, mir::Builder outer,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::Expr {
  const mir::Expr& operand_expr = outer.Get(operand_id);
  if (operand_expr.type == dst_type) {
    return operand_expr;
  }

  // Nothing but the operand is written for a conversion the context asks for,
  // so that is where it stands, and what fails in it fails there.
  const mir::Builder block = outer.At(operand_expr.span);

  // A type no conversion answers a value of: the source language converts
  // nothing into it, or no declaration of the source language names it.
  const auto none = [](const auto&) -> mir::Expr {
    RefuseConversion("the destination's type");
  };
  mir::Expr converted = unit.types.Get(dst_type).Visit(
      Overloaded{
          [&](const mir::RealType&) {
            return ToReal(unit, block, operand_id, dst_type);
          },
          [&](const mir::IntegralType&) {
            return ToIntegral(unit, block, operand_id, dst_type);
          },
          [&](const mir::EnumType&) {
            return ToIntegral(unit, block, operand_id, dst_type);
          },
          [&](const mir::UnpackedArrayType&) {
            return ToFixedSizeArray(unit, block, operand_id, dst_type);
          },
          [&](const mir::ManagedRefType&) {
            return ToClassHandle(unit, block, operand_id, dst_type);
          },
          // Of the types the library declares, a value is converted into a
          // container sized while the program runs, a string (LRM 6.16),
          // text, which a string or an array of bytes is read as, and an
          // index of a wildcard-indexed array, which an integral value names
          // as an index kept with its type (LRM 7.8.1); nothing is converted
          // into any other.
          [&](const mir::LibraryType& t) {
            const mir::Type& to = unit.types.Get(dst_type);
            // LRM 13.5.2: a `ref` formal binds an actual of an equivalent
            // type, and a `const ref` one takes it read-only, so what the
            // actual refers to is the formal's referent as it is -- a
            // reference held as a member lending the one it holds.
            if (to.IsDeclaredBy(support::LibraryDecl::kVariableReference)) {
              const mir::Type& from = unit.types.Get(operand_expr.type);
              if (!from.IsDeclaredBy(
                      support::LibraryDecl::kVariableReference) &&
                  !from.IsDeclaredBy(support::LibraryDecl::kReferenceWrapper)) {
                return none(t);
              }
              return mir::MakeSameRepresentationCast(
                  unit, block.Body(), operand_id, dst_type);
            }
            if (to.IsLibraryContainer()) {
              return ToContainer(unit, block, operand_id, dst_type);
            }
            if (to.IsDeclaredBy(support::LibraryDecl::kString)) {
              return ToString(unit, block, operand_id, dst_type);
            }
            if (to.IsDeclaredBy(support::LibraryDecl::kByteString)) {
              return ToText(unit, block, operand_id, dst_type);
            }
            if (to.IsDeclaredBy(support::LibraryDecl::kWildcardIndex)) {
              return ToWildcardIndex(unit, block, operand_id, dst_type);
            }
            return none(t);
          },
          [&](const mir::MachineCStringType& t) { return none(t); },
          [&](const mir::MachineBoolType& t) { return none(t); },
          [&](const mir::MachineIntType& t) { return none(t); },
          [&](const mir::MachineFloatType& t) { return none(t); },
          [&](const mir::MachineArrayType& t) { return none(t); },
          [&](const mir::MachineSpanType& t) { return none(t); },
          [&](const mir::MachineFunctionType& t) { return none(t); },
          [&](const mir::VoidType& t) { return none(t); },
          [&](const mir::ObjectType& t) { return none(t); },
          [&](const mir::CoroutineType& t) { return none(t); },
          [&](const mir::PointerType& t) { return none(t); },
          [&](const mir::UnmanagedRefType& t) { return none(t); },
          [&](const mir::ReferenceType& t) { return none(t); },
          [&](const mir::TupleType& t) { return none(t); },
          [&](const mir::RecordType& t) { return none(t); },
          [&](const mir::ClosureType& t) { return none(t); },
          [&](const mir::ErasedCallableType& t) { return none(t); },
      });
  if (!converted.span.IsValid()) {
    converted.span = block.CurrentSpan();
  }
  return converted;
}

auto BuildPropagatedConversion(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::Expr {
  const auto& src_ty = unit.types.Get(block.Get(operand_id).type);
  const auto& dst_ty = unit.types.Get(dst_type);
  if (src_ty.IsIntegral() && dst_ty.IsIntegral()) {
    const mir::Signedness propagated = dst_ty.Integral().signedness;
    if (src_ty.Integral().signedness != propagated) {
      // Restating the operand's own representation under the propagated
      // signedness is what leaves the ordinary widening behind it: the fill
      // then follows the signedness the value carries, as everywhere else.
      mir::IntegralType restated = src_ty.Integral();
      restated.signedness = propagated;
      operand_id = ConvertToType(
          unit, block, operand_id, unit.types.Intern(mir::Type{restated}));
    }
  }
  return BuildValueConversion(unit, block, operand_id, dst_type);
}

auto ConvertToType(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::ExprId {
  // A conversion acts on a value, so a place it is handed is read first.
  operand_id = block.AsValue(unit.types, operand_id);
  if (block.Get(operand_id).type == dst_type) {
    return operand_id;
  }
  return block.Add(BuildValueConversion(unit, block, operand_id, dst_type));
}

auto AtType(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId type) -> mir::ExprId {
  if (block.Get(operand_id).type == type) {
    return operand_id;
  }
  return ConvertToType(unit, block, operand_id, type);
}

auto ConvertToPropagatedType(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId dst_type) -> mir::ExprId {
  operand_id = block.AsValue(unit.types, operand_id);
  if (block.Get(operand_id).type == dst_type) {
    return operand_id;
  }
  return block.Add(
      BuildPropagatedConversion(unit, block, operand_id, dst_type));
}

auto OperandAtHandleType(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId operand_id, mir::TypeId compared_with) -> mir::ExprId {
  if (!unit.types.Get(compared_with).Is<mir::ManagedRefType>()) {
    return operand_id;
  }
  return ConvertToType(unit, block, operand_id, compared_with);
}

}  // namespace lyra::lowering::hir_to_mir
