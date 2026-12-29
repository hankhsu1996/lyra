#include "lyra/mir/type_interface.hpp"

#include <algorithm>
#include <array>
#include <concepts>
#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/array_impls.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/integral_operation.hpp"
#include "lyra/support/language_trait.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/library_trait.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::mir {

namespace {

// What a type whose operations its parts decide has of the operations a type
// may lack: a stream (LRM 6.24.3), one of fixed width, and, where its width is
// the running program's, a stream written out where the type may be a source
// and one read back where it may be a destination; its positions read out and
// built from, where every bit it has is a fixed one (LRM 7.3); and the
// positions a net resolved written in, where a net resolves it (LRM 6.7.1).
struct OptionalOperations {
  bool stream;
  bool fixed_stream;
  bool run_written;
  bool run_read;
  bool positions;
  bool net_positions;
};

// Whether a stream of `shape` is one a value is written into and read out of,
// which takes a fixed width of at least one bit.
auto IsFixedStream(const std::optional<StreamShape>& shape) -> bool {
  return shape.has_value() && shape->width != 0;
}

// What a fixed-size array has, read off the array itself.
auto OptionalOperationsOfArray(const CompilationUnit& unit, TypeId array)
    -> OptionalOperations {
  const bool fixed_stream = IsFixedStream(FixedStreamShapeOf(unit, array));
  return OptionalOperations{
      .stream = HasBitStream(unit, array),
      .fixed_stream = fixed_stream,
      .run_written = !fixed_stream && IsStreamSource(unit, array),
      .run_read = !fixed_stream && IsStreamDestination(unit, array),
      .positions = HasPositions(unit, array),
      .net_positions = NetResolves(unit, array)};
}

// What a product -- a structure or a tuple -- has, read off its components: a
// stream where every component has one, written out as a run of bits where
// every one may be a source and read back where every one may be a destination,
// positions where every component has them, and a net's where a net resolves
// every component.
auto OptionalOperationsOfProduct(
    const CompilationUnit& unit, std::span<const TypeId> components)
    -> OptionalOperations {
  const auto every = [&](auto predicate) {
    return std::ranges::all_of(
        components, [&](TypeId part) { return predicate(unit, part); });
  };
  const bool fixed_stream =
      IsFixedStream(FixedStreamShapeOfParts(unit, components));
  return OptionalOperations{
      .stream = every(HasBitStream),
      .fixed_stream = fixed_stream,
      .run_written = !fixed_stream && every(IsStreamSource),
      .run_read = !fixed_stream && every(IsStreamDestination),
      .positions = every(HasPositions),
      .net_positions = every(NetResolves)};
}

// What an untagged union has, read off its members: a stream as its first
// member streams (LRM 11.4.14.1), no stream whose width is the program's, and
// positions and a net's as every member has them (LRM 7.3, 6.7.1).
auto OptionalOperationsOfUnion(
    const CompilationUnit& unit, std::span<const TypeId> members)
    -> OptionalOperations {
  const auto every = [&](auto predicate) {
    return std::ranges::all_of(
        members, [&](TypeId part) { return predicate(unit, part); });
  };
  return OptionalOperations{
      .stream = HasBitStream(unit, members.front()),
      .fixed_stream = IsFixedStream(FixedStreamShapeOf(unit, members.front())),
      .run_written = false,
      .run_read = false,
      .positions = every(HasPositions),
      .net_positions = every(NetResolves)};
}

// What a tagged union has, read off its members: no stream (LRM 11.4.14.1),
// positions where every member has them, which an untagged union holding it
// is a view of (LRM 7.3), and no net's, which no net type's tables read.
auto OptionalOperationsOfTaggedUnion(
    const CompilationUnit& unit, std::span<const TypeId> members)
    -> OptionalOperations {
  return OptionalOperations{
      .stream = false,
      .fixed_stream = false,
      .run_written = false,
      .run_read = false,
      .positions = std::ranges::all_of(
          members, [&](TypeId part) { return HasPositions(unit, part); }),
      .net_positions = false};
}

// The operations on a whole value every type whose parts decide them has:
// its default, its equalities, its bit identity and unknowns, taking some of
// its positions from another, and how many positions it holds, which the
// library asks where it holds an array of such values or a net resolves one.
auto WholeValueOperations() -> std::vector<support::ValueOperation> {
  using support::EqualityItem;
  return {
      support::DefaultItem::kDeclaredDefault,
      EqualityItem::kEqual,
      EqualityItem::kNotEqual,
      EqualityItem::kCaseEqual,
      support::ChangeTestItem::kBitIdentical,
      support::UnknownItem::kHasUnknown,
      support::PositionsItem::kTakePositions,
      support::PositionsItem::kPositionCount};
}

// What `had` adds to them: a stream's operations (LRM 6.24.3), its positions
// read out and built from (LRM 7.3), what a net writes in (LRM 6.7.1), and a
// stream whose width the running program decides.
void AddOptionalOperations(
    std::vector<support::ValueOperation>& operations,
    const OptionalOperations& had) {
  using support::StreamItem;
  if (had.stream) {
    operations.emplace_back(StreamItem::kBitstreamWidth);
    operations.emplace_back(StreamItem::kCountBits);
    if (had.fixed_stream) {
      operations.emplace_back(StreamItem::kToBitstream);
      operations.emplace_back(StreamItem::kFromBitstream);
    }
  }
  if (had.positions) {
    operations.emplace_back(support::PositionsItem::kToPositions);
    operations.emplace_back(support::PositionsItem::kFromPositions);
  }
  if (had.net_positions) {
    operations.emplace_back(support::PositionsItem::kWritePositions);
  }
  if (had.run_written) {
    operations.emplace_back(StreamItem::kToBitVec);
  }
  if (had.run_read) {
    operations.emplace_back(StreamItem::kFromBitVec);
  }
}

// Each operation the implementation of the library's traits for `type`
// requires, where it has one.
void AddImplItems(
    const CompilationUnit& unit, TypeId type,
    std::vector<support::ValueOperation>& operations) {
  const std::optional<Impl> impl = ImplOf(unit, type);
  if (!impl.has_value()) {
    return;
  }
  operations.insert(operations.end(), impl->items.begin(), impl->items.end());
}

// A type an operation's signature names outright: the type the operation is
// an operation of, the one type a family is taken at, or a type of the
// language or the library named alone.
enum class SignatureBase : std::uint8_t {
  kSelf,
  kTypeArgument,
  kPosition,
  kMachineInt,
  // The `int` type (LRM 6.11).
  kInt,
  kMachineBool,
  kBit,
  // The `integer` type (LRM 6.11).
  kInteger,
  kNothing,
  // A run of bits whose width the running program decides.
  kBitRun,
  kBitCountControl,
  kChangedRange,
  // The order an ordering method builds and applies (LRM 7.12.2).
  kOrder,
  // The library's view of positions a net resolved (LRM 6.7.1).
  kPositionsRead,
  // The words a memory task moves (LRM 21.4, 21.5).
  kMemoryWords,
  // The problem of a call of `randomize()` (LRM 18.6).
  kConstraintProblem,
  // How many elements each queue in an array may hold (LRM 7.10.5).
  kQueueBounds,
};

// Whether `base` is the type a family is taken at.
constexpr auto IsTheTypeArgument(SignatureBase base) -> bool {
  switch (base) {
    case SignatureBase::kTypeArgument:
      return true;
    case SignatureBase::kSelf:
    case SignatureBase::kPosition:
    case SignatureBase::kMachineInt:
    case SignatureBase::kInt:
    case SignatureBase::kMachineBool:
    case SignatureBase::kBit:
    case SignatureBase::kInteger:
    case SignatureBase::kNothing:
    case SignatureBase::kBitRun:
    case SignatureBase::kBitCountControl:
    case SignatureBase::kChangedRange:
    case SignatureBase::kOrder:
    case SignatureBase::kPositionsRead:
    case SignatureBase::kMemoryWords:
    case SignatureBase::kConstraintProblem:
    case SignatureBase::kQueueBounds:
      return false;
  }
  throw InternalError("mir: unknown signature base");
}

// A type made of the type before it in a signature: one that type has, or one
// built over it.
enum class SignatureStep : std::uint8_t {
  // Its element, what names one of its elements (LRM 7.8), and what an access
  // is handed to name one by (LRM 7.8.4).
  kElement,
  kIndex,
  kIndexExpression,
  // The index the program sees an entry of it by (LRM 7.12.1, 7.12.4).
  kSeenIndex,
  // What a closure of it answers.
  kOutput,
  // What `==` answers at it (LRM 11.4.5), the packed vector of its fixed
  // stream (LRM 6.24.3) and of every position it has, and one bit holding x
  // where it does (LRM 11.4.4).
  kEqualityAnswer,
  kFixedStream,
  kPositions,
  kTruth,
  kRef,
  kRefMut,
  kPtr,
  kPtrMut,
  // Where a write of it lands, and whether the write made it there.
  kFound,
  // A queue of it (LRM 7.10), and a dynamic array of it.
  kQueue,
  kDynamicArray,
  // The array the operation belongs to, rebound to hold it (LRM 7.12.5).
  kRebound,
  // A reference to a variable of it (LRM 13.5.2).
  kVariableRef,
};

// A type an operation takes or answers, as a builtin's prototype in clang
// names one: a type named outright and the steps that build on it, read where
// the operation is declared at a type.
struct SignatureType {
  SignatureBase base;
  std::array<SignatureStep, 3> steps;
  std::size_t step_count;

  [[nodiscard]] constexpr auto Steps() const -> std::span<const SignatureStep> {
    return std::span(steps).first(step_count);
  }
  [[nodiscard]] constexpr auto Then(SignatureStep step) const -> SignatureType {
    SignatureType built = *this;
    built.steps.at(built.step_count++) = step;
    return built;
  }
};

constexpr auto Named(SignatureBase base) -> SignatureType {
  return SignatureType{.base = base, .steps = {}, .step_count = 0};
}

constexpr SignatureType kSelf = Named(SignatureBase::kSelf);
constexpr SignatureType kPosition = Named(SignatureBase::kPosition);
constexpr SignatureType kMachineInt = Named(SignatureBase::kMachineInt);
constexpr SignatureType kInt = Named(SignatureBase::kInt);
constexpr SignatureType kMachineBool = Named(SignatureBase::kMachineBool);
constexpr SignatureType kBit = Named(SignatureBase::kBit);
constexpr SignatureType kInteger = Named(SignatureBase::kInteger);
constexpr SignatureType kNothing = Named(SignatureBase::kNothing);
constexpr SignatureType kBitRun = Named(SignatureBase::kBitRun);
constexpr SignatureType kBitCountControl =
    Named(SignatureBase::kBitCountControl);
constexpr SignatureType kChangedRange = Named(SignatureBase::kChangedRange);
constexpr SignatureType kOrder = Named(SignatureBase::kOrder);
constexpr SignatureType kPositionsRead = Named(SignatureBase::kPositionsRead);
constexpr SignatureType kMemoryWords = Named(SignatureBase::kMemoryWords);
constexpr SignatureType kConstraintProblem =
    Named(SignatureBase::kConstraintProblem);
constexpr SignatureType kQueueBounds = Named(SignatureBase::kQueueBounds);

constexpr auto Element(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kElement);
}
constexpr auto Index(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kIndex);
}
constexpr auto IndexExpression(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kIndexExpression);
}
constexpr auto SeenIndex(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kSeenIndex);
}
constexpr auto Output(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kOutput);
}
constexpr auto EqualityAnswer(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kEqualityAnswer);
}
constexpr auto FixedStream(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kFixedStream);
}
constexpr auto Positions(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kPositions);
}
constexpr auto Truth(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kTruth);
}
constexpr auto Ref(SignatureType to) -> SignatureType {
  return to.Then(SignatureStep::kRef);
}
constexpr auto RefMut(SignatureType to) -> SignatureType {
  return to.Then(SignatureStep::kRefMut);
}
constexpr auto Ptr(SignatureType to) -> SignatureType {
  return to.Then(SignatureStep::kPtr);
}
constexpr auto PtrMut(SignatureType to) -> SignatureType {
  return to.Then(SignatureStep::kPtrMut);
}
constexpr auto Found(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kFound);
}
constexpr auto Queue(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kQueue);
}
constexpr auto DynamicArray(SignatureType of) -> SignatureType {
  return of.Then(SignatureStep::kDynamicArray);
}
constexpr auto Rebound(SignatureType to) -> SignatureType {
  return to.Then(SignatureStep::kRebound);
}
constexpr auto VariableRef(SignatureType to) -> SignatureType {
  return to.Then(SignatureStep::kVariableRef);
}

// The element of the array an operation belongs to, as Rust's `impl<T> [T]`
// names it once for every method.
constexpr SignatureType kT = Element(kSelf);
// The type a family is taken at, named as each family's role names it, as a
// Rust method names its own generic parameter: the closure a `with` clause
// gives (LRM 7.12), and another type an operation takes or answers -- the
// array whose elements it takes (LRM 7.6), the fixed-size array a slice is
// read as (LRM 7.4.5), another integral operand (LRM 11.4).
constexpr SignatureType kF = Named(SignatureBase::kTypeArgument);
constexpr SignatureType kA = Named(SignatureBase::kTypeArgument);

// What an operation takes and answers, the same at every type that has it, as
// one trait method's signature is every implementation's.
struct Signature {
  std::array<SignatureType, 4> params;
  std::size_t param_count;
  SignatureType result;

  [[nodiscard]] constexpr auto Params() const
      -> std::span<const SignatureType> {
    return std::span(params).first(param_count);
  }
  [[nodiscard]] constexpr auto Returns(SignatureType answer) const
      -> Signature {
    Signature answering = *this;
    answering.result = answer;
    return answering;
  }
  // Whether the operation is a family taken at a type argument, as a generic
  // method of rustc's inherent impl is: whether it names the type it is taken
  // at.
  [[nodiscard]] constexpr auto TakenAtAType() const -> bool {
    return IsTheTypeArgument(result.base) ||
           std::ranges::any_of(Params(), [](const SignatureType& param) {
             return IsTheTypeArgument(param.base);
           });
  }
};

// The signature taking `params` and answering nothing, as a Rust function
// written with no `->` answers `()`.
constexpr auto Fn(std::same_as<SignatureType> auto... params) -> Signature {
  static_assert(sizeof...(params) <= 4);
  return Signature{
      .params = {params...},
      .param_count = sizeof...(params),
      .result = kNothing};
}

// An operation an array is called by -- one of its own methods or an item of a
// language trait it implements -- by its name, and its signature.
struct OperationDeclaration {
  support::BuiltinFn name;
  Signature signature;
};

// The signature of every operation an array is called by, each once whatever
// kinds have it.
constexpr auto kOperationDeclarations = [] {
  using support::BuiltinFn;
  const auto operation = [](BuiltinFn name, Signature signature) {
    return OperationDeclaration{.name = name, .signature = signature};
  };
  return std::to_array<OperationDeclaration>({
      // LRM 7.5.1 `new[N]` and `new[N](src)`.
      operation(
          BuiltinFn::kDynamicArrayNew, Fn(Ref(kMachineInt)).Returns(kSelf)),
      operation(
          BuiltinFn::kDynamicArrayNewCopy,
          Fn(Ref(kMachineInt), Ref(kSelf)).Returns(kSelf)),
      operation(BuiltinFn::kDelete, Fn(RefMut(kSelf))),
      operation(BuiltinFn::kReverse, Fn(RefMut(kSelf))),
      operation(BuiltinFn::kShuffle, Fn(RefMut(kSelf))),
      operation(BuiltinFn::kSize, Fn(Ref(kSelf)).Returns(kInt)),
      // LRM 7.9.3: 1 where an entry the index names exists, and 0 otherwise.
      operation(
          BuiltinFn::kExists,
          Fn(Ref(kSelf), Ref(IndexExpression(kSelf))).Returns(kInt)),
      // LRM 7.9.4 -- 7.9.7: where the least, the greatest, the next greater
      // and the next lesser index the array holds lies, or none.
      operation(
          BuiltinFn::kAssocFirst, Fn(Ref(kSelf)).Returns(Ptr(Index(kSelf)))),
      operation(
          BuiltinFn::kAssocLast, Fn(Ref(kSelf)).Returns(Ptr(Index(kSelf)))),
      operation(
          BuiltinFn::kAssocNext,
          Fn(Ref(kSelf), Ref(Index(kSelf))).Returns(Ptr(Index(kSelf)))),
      operation(
          BuiltinFn::kAssocPrev,
          Fn(Ref(kSelf), Ref(Index(kSelf))).Returns(Ptr(Index(kSelf)))),
      // LRM 7.9.11: where the value a `default:` clause gave the array lies,
      // none where no clause gave one, and that value set.
      operation(
          BuiltinFn::kAssocStatedDefault, Fn(Ref(kSelf)).Returns(Ptr(kT))),
      operation(BuiltinFn::kAssocSetStatedDefault, Fn(RefMut(kSelf), Ref(kT))),
      // LRM 7.6: an array taking the elements of an array of another kind.
      operation(BuiltinFn::kDynamicArrayFromArray, Fn(Ref(kA)).Returns(kSelf)),
      operation(BuiltinFn::kQueueFromArray, Fn(Ref(kA)).Returns(kSelf)),
      operation(BuiltinFn::kUnpackedArrayFromArray, Fn(Ref(kA)).Returns(kSelf)),
      // LRM 7.10.5: a copy held to the bounds given.
      operation(
          BuiltinFn::kCopyWithBounds,
          Fn(Ref(kSelf), Ptr(kQueueBounds)).Returns(kSelf)),
      // LRM 7.10.2.
      operation(BuiltinFn::kDeleteIndex, Fn(RefMut(kSelf), Ref(kPosition))),
      operation(
          BuiltinFn::kAssocDeleteIndex,
          Fn(RefMut(kSelf), Ref(IndexExpression(kSelf)))),
      operation(BuiltinFn::kInsert, Fn(RefMut(kSelf), Ref(kPosition), Ref(kT))),
      operation(BuiltinFn::kPushBack, Fn(RefMut(kSelf), Ref(kT))),
      operation(BuiltinFn::kPushFront, Fn(RefMut(kSelf), Ref(kT))),
      operation(BuiltinFn::kPopBack, Fn(RefMut(kSelf)).Returns(kT)),
      operation(BuiltinFn::kPopFront, Fn(RefMut(kSelf)).Returns(kT)),
      // LRM 7.4.5, 7.10.1: where the element a position names lies, to read
      // it or to write it, and where the position names none; and the same of
      // an associative array's index (LRM 7.8.6, 7.8.7).
      operation(
          BuiltinFn::kElement, Fn(Ref(kSelf), Ref(kPosition)).Returns(Ptr(kT))),
      operation(
          BuiltinFn::kElementMut,
          Fn(RefMut(kSelf), Ref(kPosition)).Returns(PtrMut(kT))),
      operation(
          BuiltinFn::kAssocElement,
          Fn(Ref(kSelf), Ref(IndexExpression(kSelf))).Returns(Ptr(kT))),
      operation(
          BuiltinFn::kAssocElementMut,
          Fn(RefMut(kSelf), Ref(IndexExpression(kSelf))).Returns(PtrMut(kT))),
      operation(
          BuiltinFn::kQueueElementMut,
          Fn(RefMut(kSelf), Ref(kPosition)).Returns(PtrMut(kT))),
      // Storage for one element of a queue, holding no value.
      operation(
          BuiltinFn::kQueueAllocate, Fn(RefMut(kSelf)).Returns(PtrMut(kT))),
      // LRM 7.10.1: a queue's slice is a queue, and its write answers the
      // positions it changed, as an array's run write does.
      operation(
          BuiltinFn::kQueueSlice,
          Fn(Ref(kSelf), Ref(kPosition), Ref(kPosition)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kAssignQueueSlice,
          Fn(RefMut(kSelf), Ref(kPosition), Ref(kPosition), Ref(Queue(kT)))
              .Returns(kChangedRange)),
      // LRM 7.4.6: a run of elements read and written as a fixed-size array,
      // and written into a copy of the array, which it answers.
      operation(
          BuiltinFn::kElementSlice, Fn(Ref(kSelf), Ref(kPosition)).Returns(kA)),
      operation(
          BuiltinFn::kAssignElementSlice,
          Fn(RefMut(kSelf), Ref(kPosition), Ref(kA)).Returns(kChangedRange)),
      operation(
          BuiltinFn::kWithElementSlice,
          Fn(Ref(kSelf), Ref(kPosition), Ref(kA)).Returns(kSelf)),
      // LRM 11.4.14.4: the elements an array range names, from a position, as
      // many as a machine count says, read as a dynamic array of them, written
      // in place answering the positions it changed, and written into a copy
      // of the array, which it answers.
      operation(
          BuiltinFn::kArrayRange,
          Fn(Ref(kSelf), Ref(kPosition), Ref(kMachineInt))
              .Returns(DynamicArray(kT))),
      operation(
          BuiltinFn::kAssignArrayRange,
          Fn(RefMut(kSelf), Ref(kPosition), Ref(kMachineInt),
             Ref(DynamicArray(kT)))
              .Returns(kChangedRange)),
      operation(
          BuiltinFn::kWithArrayRange,
          Fn(Ref(kSelf), Ref(kPosition), Ref(kMachineInt),
             Ref(DynamicArray(kT)))
              .Returns(kSelf)),
      // LRM 7.12.2: the elements put in the order a sort or a shuffle built.
      operation(BuiltinFn::kApplyOrder, Fn(RefMut(kSelf), Ref(kOrder))),
      // LRM 7.12.2: the array sorted by its elements, or by the keys the
      // closure of a `with` clause answers, which it calls as it compares.
      operation(BuiltinFn::kSort, Fn(RefMut(kSelf))),
      operation(BuiltinFn::kRsort, Fn(RefMut(kSelf))),
      operation(BuiltinFn::kSortWith, Fn(RefMut(kSelf), RefMut(kF))),
      operation(BuiltinFn::kRsortWith, Fn(RefMut(kSelf), RefMut(kF))),
      // LRM 7.12.3: the elements folded, at the element type, or the keys
      // the closure answers, at the type it answers them at.
      operation(BuiltinFn::kSum, Fn(Ref(kSelf)).Returns(kT)),
      operation(BuiltinFn::kProduct, Fn(Ref(kSelf)).Returns(kT)),
      operation(BuiltinFn::kAnd, Fn(Ref(kSelf)).Returns(kT)),
      operation(BuiltinFn::kOr, Fn(Ref(kSelf)).Returns(kT)),
      operation(BuiltinFn::kXor, Fn(Ref(kSelf)).Returns(kT)),
      operation(
          BuiltinFn::kSumWith, Fn(Ref(kSelf), RefMut(kF)).Returns(Output(kF))),
      operation(
          BuiltinFn::kProductWith,
          Fn(Ref(kSelf), RefMut(kF)).Returns(Output(kF))),
      operation(
          BuiltinFn::kAndWith, Fn(Ref(kSelf), RefMut(kF)).Returns(Output(kF))),
      operation(
          BuiltinFn::kOrWith, Fn(Ref(kSelf), RefMut(kF)).Returns(Output(kF))),
      operation(
          BuiltinFn::kXorWith, Fn(Ref(kSelf), RefMut(kF)).Returns(Output(kF))),
      // LRM 7.12.1: the elements whose key the closure answers as holding,
      // or their indices -- every one, the first and the last -- the element
      // whose key is least or greatest, and one element or index for each
      // distinct key, each a queue.
      operation(
          BuiltinFn::kFind, Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kFindIndex,
          Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(SeenIndex(kSelf)))),
      operation(
          BuiltinFn::kFindFirst, Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kFindFirstIndex,
          Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(SeenIndex(kSelf)))),
      operation(
          BuiltinFn::kFindLast, Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kFindLastIndex,
          Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(SeenIndex(kSelf)))),
      operation(BuiltinFn::kMin, Fn(Ref(kSelf)).Returns(Queue(kT))),
      operation(BuiltinFn::kMax, Fn(Ref(kSelf)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kMinWith, Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kMaxWith, Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(kT))),
      operation(BuiltinFn::kUnique, Fn(Ref(kSelf)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kUniqueIndex,
          Fn(Ref(kSelf)).Returns(Queue(SeenIndex(kSelf)))),
      operation(
          BuiltinFn::kUniqueWith,
          Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(kT))),
      operation(
          BuiltinFn::kUniqueIndexWith,
          Fn(Ref(kSelf), RefMut(kF)).Returns(Queue(SeenIndex(kSelf)))),
      // LRM 7.12.5: an array of the receiver's kind and shape holding the key
      // the closure answers for each entry.
      operation(
          BuiltinFn::kMap,
          Fn(Ref(kSelf), RefMut(kF)).Returns(Rebound(Output(kF)))),
      // LRM 21.4, 21.5: a memory loaded from the words a task read, and its
      // words handed to a dump.
      operation(BuiltinFn::kLoadWords, Fn(RefMut(kSelf), RefMut(kMemoryWords))),
      operation(BuiltinFn::kStoreWords, Fn(Ref(kSelf), RefMut(kMemoryWords))),
      // LRM 18.4: the array a reference names, walked for a call of
      // `randomize()` whose problem it is handed.
      operation(
          BuiltinFn::kWalkRandom, Fn(VariableRef(kSelf), kConstraintProblem)),
  });
}();

// Whether every one of `operations` has a signature here, which each kind's
// operations are held to at compile time.
consteval auto EveryOperationIsDeclared(
    std::span<const support::BuiltinFn> operations) -> bool {
  for (const support::BuiltinFn operation : operations) {
    bool declared = false;
    for (const OperationDeclaration& declaration : kOperationDeclarations) {
      declared = declared || declaration.name == operation;
    }
    if (!declared) {
      return false;
    }
  }
  return true;
}
static_assert(EveryOperationIsDeclared(kFixedArrayOperations));
static_assert(EveryOperationIsDeclared(kDynamicArrayOperations));
static_assert(EveryOperationIsDeclared(kQueueOperations));
static_assert(EveryOperationIsDeclared(kAssociativeArrayOperations));

// The signature of the array operation named `name`; a name no array has is its
// asker's defect.
auto OperationSignatureOf(support::BuiltinFn name) -> const Signature& {
  for (const OperationDeclaration& declaration : kOperationDeclarations) {
    if (declaration.name == name) {
      return declaration.signature;
    }
  }
  throw InternalError(
      "mir: an operation is asked that no type states -- please report this "
      "as a bug");
}

// The type an integral operator answers at (LRM 11.4), its first operand's and
// the call's being the type the operator is an operation of.
auto IntegralAnswerOf(support::IntegralAnswer answer) -> SignatureType {
  switch (answer) {
    case support::IntegralAnswer::kOfFirstOperand:
    case support::IntegralAnswer::kOfTheCall:
      return kSelf;
    case support::IntegralAnswer::kOneBit:
      return Truth(kSelf);
    case support::IntegralAnswer::kTwoStateBit:
      return kBit;
    case support::IntegralAnswer::kInt:
      return kInt;
    case support::IntegralAnswer::kInteger:
      return kInteger;
    case support::IntegralAnswer::kPosition:
      return kPosition;
    case support::IntegralAnswer::kMachineBool:
      return kMachineBool;
    case support::IntegralAnswer::kMachineInt:
      return kMachineInt;
  }
  throw InternalError("mir: unknown integral answer");
}

// An integral operator's, as the language states it (LRM 11.4): each integral
// value it reads by a reference it only reads and each machine value by value,
// and its answer. An operator answering at a type no operand settles -- a
// conversion, a replication, a value made of a machine number -- is an
// operation of the type it makes, as a converting constructor is its class's,
// and an integral operand is then taken at the type it is taken at; any other
// operator is an operation of its first integral operand's type, and another
// integral operand is taken at the type it is taken at. An operator handed
// what a foreign call or a net leaves behind is no operation a type answers,
// and asking for its signature is its asker's defect.
auto IntegralSignatureOf(support::IntegralOp op) -> Signature {
  const support::IntegralOperation& operation =
      support::IntegralOperationOf(op);
  Signature signature = Fn();
  bool first_integral = !support::AnswersAtTheTypeOfTheCall(operation.answer);
  for (const support::IntegralOperandKind kind : operation.operands.Kinds()) {
    SignatureType param = kNothing;
    switch (kind) {
      case support::IntegralOperandKind::kBits:
      case support::IntegralOperandKind::kNumber:
        param = Ref(first_integral ? kSelf : kA);
        first_integral = false;
        break;
      case support::IntegralOperandKind::kSameType:
        param = Ref(kSelf);
        break;
      case support::IntegralOperandKind::kMachineInt:
        param = kMachineInt;
        break;
      case support::IntegralOperandKind::kMachineBool:
        param = kMachineBool;
        break;
      case support::IntegralOperandKind::kSvLogic:
      case support::IntegralOperandKind::kText:
      case support::IntegralOperandKind::kCanonicalBits:
      case support::IntegralOperandKind::kCanonicalLogic:
      case support::IntegralOperandKind::kPositions:
        throw InternalError(
            std::format(
                "mir: the signature of the integral operation \"{}\", which "
                "no type answers with a body, is asked -- please report this "
                "as a bug",
                operation.name));
    }
    signature.params.at(signature.param_count++) = param;
  }
  return signature.Returns(IntegralAnswerOf(operation.answer));
}

// What the operation `answers` of the type `a` takes and answers. Each trait's
// items are answered together, so a trait gaining an item stops here until
// its signature is stated.
auto SignatureOf(
    const CompilationUnit& unit, TypeId a, support::ValueOperation answers)
    -> Signature {
  return std::visit(
      Overloaded{
          // A step of a value's life is an operation of a run-time-sized
          // container's alone; any other type's is a step the lowering below
          // builds from its parts.
          [&](support::ValueStep step) -> Signature {
            if (!IsLaidOutContainer(unit.types, a)) {
              throw InternalError(
                  "mir: a step of a value's life is asked as an operation of a "
                  "type whose steps follow from its parts -- please report "
                  "this as a bug");
            }
            switch (step) {
              // A copy answers the value it builds, as Rust's `Clone::clone`
              // does.
              case support::ValueStep::kCopy:
                return Fn(Ref(kSelf)).Returns(kSelf);
              case support::ValueStep::kRelocate:
                throw InternalError(
                    "mir: a relocation is asked of a type as an operation, "
                    "and no type states one -- please report this as a bug");
              // An assignment answers the value written over, as a class's
              // copy assignment does.
              case support::ValueStep::kAssign:
                return Fn(RefMut(kSelf), Ref(kSelf)).Returns(RefMut(kSelf));
              case support::ValueStep::kEnd:
                return Fn(RefMut(kSelf));
            }
            throw InternalError("mir: unknown value step");
          },
          // `==` and `!=` answer at the equality answer type, and `===`,
          // which is never unknown, a bit (LRM 11.4.5).
          [](support::EqualityItem item) -> Signature {
            switch (item) {
              case support::EqualityItem::kEqual:
              case support::EqualityItem::kNotEqual:
                return Fn(Ref(kSelf), Ref(kSelf))
                    .Returns(EqualityAnswer(kSelf));
              case support::EqualityItem::kCaseEqual:
                return Fn(Ref(kSelf), Ref(kSelf)).Returns(kBit);
            }
            throw InternalError("mir: unknown equality item");
          },
          [&](support::LibraryAnsweredItem trait_item) -> Signature {
            return std::visit(
                Overloaded{
                    [](support::ChangeTestItem item) -> Signature {
                      switch (item) {
                        case support::ChangeTestItem::kBitIdentical:
                          return Fn(Ref(kSelf), Ref(kSelf))
                              .Returns(kMachineBool);
                      }
                      throw InternalError("mir: unknown change-test item");
                    },
                    // LRM 11.4.11: the value an unknown condition answers
                    // combines the two the arms answer.
                    [](support::UnknownItem item) -> Signature {
                      switch (item) {
                        case support::UnknownItem::kHasUnknown:
                          return Fn(Ref(kSelf)).Returns(kMachineBool);
                        case support::UnknownItem::kMergeConditional:
                          return Fn(Ref(kSelf), Ref(kSelf)).Returns(kSelf);
                      }
                      throw InternalError("mir: unknown unknown-bit item");
                    },
                    // LRM 6.24.3: a fixed width's stream is a packed vector of
                    // that width, and a width the program decides is a run of
                    // bits.
                    [](support::StreamItem item) -> Signature {
                      switch (item) {
                        case support::StreamItem::kBitstreamWidth:
                          return Fn(Ref(kSelf)).Returns(kInt);
                        case support::StreamItem::kCountBits:
                          return Fn(Ref(kSelf), Ref(kBitCountControl))
                              .Returns(kInt);
                        case support::StreamItem::kToBitstream:
                          return Fn(Ref(kSelf)).Returns(FixedStream(kSelf));
                        case support::StreamItem::kFromBitstream:
                          return Fn(Ref(FixedStream(kSelf))).Returns(kSelf);
                        case support::StreamItem::kToBitVec:
                          return Fn(Ref(kSelf)).Returns(kBitRun);
                        case support::StreamItem::kFromBitVec:
                          return Fn(Ref(kBitRun)).Returns(kSelf);
                      }
                      throw InternalError("mir: unknown stream item");
                    },
                    // LRM 7.6: a value taking the run of `count` positions
                    // starting at a machine index from another, and how many
                    // positions it numbers, which is the type's. LRM 7.3: its
                    // positions as one integral value, and the value they
                    // hold. LRM 6.7.1: the run of positions a net resolved,
                    // handed as the library's view of them, where in the value
                    // the first stands and how many there are, written in
                    // place, answering whether any changed.
                    [](support::PositionsItem item) -> Signature {
                      switch (item) {
                        case support::PositionsItem::kTakePositions:
                          return Fn(Ref(kSelf), Ref(kSelf), Ref(kMachineInt),
                                    Ref(kMachineInt))
                              .Returns(kSelf);
                        case support::PositionsItem::kPositionCount:
                          return Fn().Returns(kMachineInt);
                        case support::PositionsItem::kToPositions:
                          return Fn(Ref(kSelf)).Returns(Positions(kSelf));
                        case support::PositionsItem::kFromPositions:
                          return Fn(Ref(Positions(kSelf))).Returns(kSelf);
                        case support::PositionsItem::kWritePositions:
                          return Fn(RefMut(kSelf), kPositionsRead, kMachineInt,
                                    kMachineInt)
                              .Returns(kMachineBool);
                      }
                      throw InternalError("mir: unknown positions item");
                    },
                    // LRM 7.4.5, 7.10.1: the element a machine index names, to
                    // read or to write, and where a write through a position
                    // lands.
                    [](support::ElementAccessItem item) -> Signature {
                      switch (item) {
                        case support::ElementAccessItem::kGetUnchecked:
                          return Fn(Ref(kSelf), Ref(kMachineInt))
                              .Returns(Ref(kT));
                        case support::ElementAccessItem::kGetUncheckedMut:
                          return Fn(RefMut(kSelf), Ref(kMachineInt))
                              .Returns(RefMut(kT));
                        case support::ElementAccessItem::kElementPlace:
                          return Fn(RefMut(kSelf), Ref(IndexExpression(kSelf)))
                              .Returns(Found(kT));
                      }
                      throw InternalError("mir: unknown element-access item");
                    },
                    [](support::ResizeItem item) -> Signature {
                      switch (item) {
                        case support::ResizeItem::kResized:
                          return Fn(Ref(kSelf), Ref(kMachineInt))
                              .Returns(kSelf);
                      }
                      throw InternalError("mir: unknown resize item");
                    },
                    // A default answers a value of the type: an array's is
                    // told how many elements each queue in it may hold, which
                    // its declaration states (LRM 7.10.5), and any other
                    // type's takes nothing.
                    [&](support::DefaultItem item) -> Signature {
                      switch (item) {
                        case support::DefaultItem::kDeclaredDefault:
                          return (unit.types.Get(a)
                                          .ContainerElementType()
                                          .has_value()
                                      ? Fn(Ptr(kQueueBounds))
                                      : Fn())
                              .Returns(kSelf);
                      }
                      throw InternalError("mir: unknown default item");
                    }},
                trait_item);
          },
          [](support::BuiltinFn operation) -> Signature {
            return OperationSignatureOf(operation);
          },
          [](support::IntegralOp op) -> Signature {
            return IntegralSignatureOf(op);
          }},
      answers);
}

// The type `base` names in a signature of an operation of `self`, taken at
// `at` where it is a family.
auto BaseNamed(
    const CompilationUnit& unit, TypeId self, std::optional<TypeId> at,
    SignatureBase base) -> TypeId {
  const TypePool& types = unit.types;
  switch (base) {
    case SignatureBase::kSelf:
      return self;
    case SignatureBase::kTypeArgument:
      if (!at.has_value()) {
        throw InternalError(
            "mir: a family's signature is read at no type argument -- please "
            "report this as a bug");
      }
      return *at;
    case SignatureBase::kPosition:
      return PositionType(types);
    case SignatureBase::kMachineInt:
      return unit.builtins.machine_int64;
    case SignatureBase::kInt:
      return unit.builtins.int_type;
    case SignatureBase::kMachineBool:
      return unit.builtins.machine_bool;
    case SignatureBase::kBit:
      return unit.builtins.bit1;
    case SignatureBase::kInteger:
      return unit.builtins.integer;
    case SignatureBase::kNothing:
      return unit.builtins.void_type;
    case SignatureBase::kBitRun:
      return unit.builtins.bit_vec;
    case SignatureBase::kBitCountControl:
      return BitCountControlType(types);
    case SignatureBase::kChangedRange:
      return ChangedRangeType(types);
    case SignatureBase::kOrder:
      return OrderType(types);
    case SignatureBase::kPositionsRead:
      return LibraryTypeOf(types, support::LibraryDecl::kPositionsRead);
    case SignatureBase::kMemoryWords:
      return LibraryTypeOf(types, support::LibraryDecl::kMemoryWords);
    case SignatureBase::kConstraintProblem:
      return unit.builtins.constraint_problem;
    case SignatureBase::kQueueBounds:
      return LibraryTypeOf(types, support::LibraryDecl::kQueueBounds);
  }
  throw InternalError("mir: unknown signature base");
}

// The type `step` makes of `type` in a signature of an operation of `self`.
auto StepTaken(
    const CompilationUnit& unit, TypeId self, TypeId type, SignatureStep step)
    -> TypeId {
  const TypePool& types = unit.types;
  const auto reference = [&](support::Mutability mutability) {
    return types.Intern(
        Type{ReferenceType{.referent = type, .mutability = mutability}});
  };
  switch (step) {
    case SignatureStep::kElement:
      return types.Get(type).ContainerElementType().value();
    case SignatureStep::kIndex:
      return ElementIndexType(types, type);
    case SignatureStep::kIndexExpression:
      return IndexExpressionType(types, ElementIndexType(types, type));
    case SignatureStep::kSeenIndex:
      return SeenIndexType(unit, type);
    case SignatureStep::kOutput:
      return ClosureAnswerType(unit, type);
    case SignatureStep::kEqualityAnswer:
      return EqualityAnswerType(unit, type);
    case SignatureStep::kFixedStream: {
      const StreamShape shape = FixedStreamShapeOf(unit, type).value();
      return PackedVectorOf(types, shape.width, shape.state_kind);
    }
    case SignatureStep::kPositions:
      return PositionsTypeOf(unit, type);
    case SignatureStep::kTruth:
      return PackedVectorOf(types, 1, types.Get(type).Integral().state_kind);
    case SignatureStep::kRef:
      return reference(support::Mutability::kReadOnly);
    case SignatureStep::kRefMut:
      return reference(support::Mutability::kMutable);
    case SignatureStep::kPtr:
      return BorrowedPointerTo(types, type, support::Mutability::kReadOnly);
    case SignatureStep::kPtrMut:
      return BorrowedPointerTo(types, type, support::Mutability::kMutable);
    case SignatureStep::kFound:
      return FoundElementType(unit, type);
    case SignatureStep::kQueue:
      return QueueOf(types, type);
    case SignatureStep::kDynamicArray:
      return DynamicArrayOf(types, type);
    case SignatureStep::kRebound:
      return WithElementType(types, self, type);
    case SignatureStep::kVariableRef:
      return VariableReferenceTo(
          types, support::LibraryDecl::kVariableReference, type,
          support::Mutability::kMutable);
  }
  throw InternalError("mir: unknown signature step");
}

// The type `type` names in a signature of an operation of `self`, taken at
// `at` where it is a family: the type it names outright, and each step taken
// on it in turn.
auto TypeNamed(
    const CompilationUnit& unit, TypeId self, std::optional<TypeId> at,
    const SignatureType& type) -> TypeId {
  TypeId named = BaseNamed(unit, self, at, type.base);
  for (const SignatureStep step : type.Steps()) {
    named = StepTaken(unit, self, named, step);
  }
  return named;
}

// The declaration of the operation `answers` of `a`, taken at `at`: each
// parameter as its signature takes it, the first the receiver where the
// operation is asked of a value, then where it was called where it reports
// there.
auto Declared(
    const CompilationUnit& unit, TypeId a, std::optional<TypeId> at,
    support::ValueOperation answers, const Signature& signature)
    -> CallableCode {
  CallableCode code;
  for (const SignatureType& param : signature.Params()) {
    code.params.push_back(code.AddLocal(TypeNamed(unit, a, at, param)));
  }
  if (support::ReachesAReceiver(answers) && !code.params.empty()) {
    code.receiver = code.params.front();
  }
  code.result_type = TypeNamed(unit, a, at, signature.result);
  if (support::TakesCallerLocation(answers)) {
    code.caller_location = code.AddLocal(unit.builtins.source_location);
    code.params.push_back(*code.caller_location);
  }
  return code;
}

// What `answers` takes and answers over a value of `a`, at `arguments` where
// it is taken at a type, which is where its signature names the type; a source
// naming a type where it is taken at none, or none where it is taken at one,
// is its producer's defect.
auto ValueOperationDeclaration(
    const CompilationUnit& unit, TypeId a, support::ValueOperation answers,
    std::span<const TypeId> arguments) -> CallableCode {
  const Signature signature = SignatureOf(unit, a, answers);
  const bool taken_at_a_type = signature.TakenAtAType();
  if (arguments.size() != (taken_at_a_type ? 1U : 0U)) {
    throw InternalError(
        std::format(
            "mir: the operation \"{}\" is asked at {} type arguments, and its "
            "declaration takes {} -- please report this as a bug",
            support::ValueOperationName(answers), arguments.size(),
            taken_at_a_type ? 1 : 0));
  }
  const std::optional<TypeId> at =
      arguments.empty() ? std::nullopt
                        : std::optional<TypeId>(arguments.front());
  CallableCode declaration = Declared(unit, a, at, answers, signature);
  // Each operation of a run-time-sized container's value's life builds,
  // copies, writes over or ends one over its core with nothing of the design's
  // running, so it cannot unwind; nor can taking storage for an element, or
  // reaching one by a machine index to read it or to write it, which the steps
  // and every body walking the elements ask of the type. The unit's
  // verification holds every body built for them to that. Another operation
  // may build or ask an element with its element type's own operation, which
  // that type says can unwind or not, so it says nothing.
  static constexpr std::array<support::ValueOperation, 3> kReachingOnlyStorage{
      support::BuiltinFn::kQueueAllocate,
      support::ElementAccessItem::kGetUnchecked,
      support::ElementAccessItem::kGetUncheckedMut};
  // An integral operator answers a value of every operand it is handed,
  // whatever bits they hold, so a body answering one cannot unwind. Nor can a
  // copy at other bounds, of an array of any kind: it is the copy a value's
  // life has, and a queue the bounds cut short is a warning (LRM 7.10.5).
  if (std::holds_alternative<support::IntegralOp>(answers) ||
      answers == support::ValueOperation{support::BuiltinFn::kCopyWithBounds}) {
    declaration.can_unwind = false;
    return declaration;
  }
  if (!IsLaidOutContainer(unit.types, a)) {
    return declaration;
  }
  if (std::ranges::contains(support::kValueLife.requirements, answers) ||
      std::ranges::contains(kReachingOnlyStorage, answers)) {
    declaration.can_unwind = false;
  }
  return declaration;
}

// The interface of `type`: the items of each library trait it implements, in
// `operations`, and each operation it is `called` by -- its methods and the
// items of the language traits it implements -- among its operations or its
// families as the operation is one function or a family.
auto InterfaceOf(
    TypeId type, std::vector<support::ValueOperation> operations,
    std::span<const support::BuiltinFn> called = {}) -> TypeInterface {
  TypeInterface interface{
      .type = type, .operations = std::move(operations), .families = {}};
  for (const support::BuiltinFn operation : called) {
    (OperationSignatureOf(operation).TakenAtAType() ? interface.families
                                                    : interface.operations)
        .emplace_back(operation);
  }
  return interface;
}

// A fixed-size array's (LRM 7.4): each operation on its whole value its
// elements decide, the two arms of a conditional with an ambiguous condition
// combined element by element (LRM 11.4.11), its own methods and the items of
// its language traits.
auto FixedArrayInterface(const CompilationUnit& unit, TypeId array)
    -> TypeInterface {
  std::vector<support::ValueOperation> operations = WholeValueOperations();
  operations.emplace_back(support::UnknownItem::kMergeConditional);
  AddOptionalOperations(operations, OptionalOperationsOfArray(unit, array));
  return InterfaceOf(array, std::move(operations), kFixedArrayOperations);
}

// The library's traits a fixed-size array may implement: each asked of a
// value the library holds, whatever its type.
constexpr auto kFixedSizeArrayTraits =
    std::to_array<const support::LibraryTrait*>(
        {&support::kValueLife, &support::kChangeTest,
         &support::kWholeValueQuestions, &support::kTakeover,
         &support::kNetPositions, &support::kFixedStream, &support::kStream,
         &support::kStreamWrite, &support::kStreamRead});

// The implementation of the library's traits for a fixed-size array, which no
// declaration lists. Its steps are its elements', so it states no value's
// life; the library asks each other item of a value apart from the rest, and
// answers one a type lacks with its failing of it, so each operation of the
// array's interface that some trait requires is an item, and the array
// implements each trait all of whose requirements are among them, as a
// generic impl of rustc's exists where its type arguments meet its bounds.
auto FixedArrayImpl(const CompilationUnit& unit, TypeId array) -> Impl {
  const TypeInterface interface = FixedArrayInterface(unit, array);
  const auto required = [](support::ValueOperation operation) {
    return std::ranges::any_of(
        kFixedSizeArrayTraits, [&](const support::LibraryTrait* trait) {
          return std::ranges::contains(trait->requirements, operation);
        });
  };
  Impl impl{.self_type = array, .traits = {}, .items = {}};
  for (const support::ValueOperation operation : interface.operations) {
    if (required(operation)) {
      impl.items.push_back(operation);
    }
  }
  for (const support::LibraryTrait* trait : kFixedSizeArrayTraits) {
    if (std::ranges::all_of(
            trait->requirements, [&](support::ValueOperation requirement) {
              return Declares(interface, requirement);
            })) {
      impl.traits.push_back(trait);
    }
  }
  return impl;
}

// A run-time-sized container's (LRM 7.5, 7.10): each item of the library's
// traits it implements, its default among them, the two arms of a
// conditional with an ambiguous condition combined element by element (LRM
// 11.4.11), its own methods and the items of its language traits.
auto ContainerInterface(
    const CompilationUnit& unit, TypeId container,
    std::span<const support::BuiltinFn> called) -> TypeInterface {
  std::vector<support::ValueOperation> operations;
  AddImplItems(unit, container, operations);
  operations.emplace_back(support::UnknownItem::kMergeConditional);
  return InterfaceOf(container, std::move(operations), called);
}

// A product's -- a structure's (LRM 7.2) or a tuple's -- or a union's (LRM
// 7.3): each operation on its whole value its parts decide, and each it is
// `called` by.
auto PartsInterface(
    TypeId type, const OptionalOperations& had,
    std::span<const support::BuiltinFn> called = {}) -> TypeInterface {
  std::vector<support::ValueOperation> operations = WholeValueOperations();
  AddOptionalOperations(operations, had);
  return InterfaceOf(type, std::move(operations), called);
}

// A structure some member of which its type declares random is walked as a
// random variable, member by member (LRM 18.4); one with none holds nothing a
// call chooses.
auto StructureCalledBy(const CompilationUnit& unit, TypeId structure)
    -> std::span<const support::BuiltinFn> {
  if (RandomMembersOf(unit, structure).empty()) {
    return {};
  }
  return support::kRandomWalk.requirements;
}

// `value` handed to a parameter of type `taken`: borrowed where the parameter
// is a reference, mutably where it writes through it, and as its value where
// the parameter takes the value itself.
auto PassedAs(
    const CompilationUnit& unit, Builder block, ExprId value, TypeId taken)
    -> ExprId {
  const auto* reference = unit.types.Get(taken).As<ReferenceType>();
  if (reference == nullptr) {
    return block.AsValue(unit.types, value);
  }
  switch (reference->mutability) {
    case support::Mutability::kMutable:
      return block.Add(
          Expr{.data = BorrowExpr{.operand = value}, .type = taken});
    case support::Mutability::kReadOnly:
      return Borrow(unit, block, value);
  }
  throw InternalError("mir: unknown mutability");
}

}  // namespace

auto ImplOf(const CompilationUnit& unit, TypeId type) -> std::optional<Impl> {
  if (unit.types.Get(type).Is<UnpackedArrayType>()) {
    return FixedArrayImpl(unit, type);
  }
  const auto* library = unit.types.Get(type).As<LibraryType>();
  if (library == nullptr) {
    return std::nullopt;
  }
  const std::span<const support::TraitImplementation> implemented =
      support::TraitsOf(library->decl);
  if (implemented.empty()) {
    return std::nullopt;
  }
  const auto holds = [&](support::ImplementedWhere where) -> bool {
    switch (where) {
      case support::ImplementedWhere::kAlways:
        return true;
      case support::ImplementedWhere::kItHasAStream:
        return HasBitStream(unit, type);
      case support::ImplementedWhere::kItIsAStreamSource:
        return IsStreamSource(unit, type);
      case support::ImplementedWhere::kItIsAStreamDestination:
        return IsStreamDestination(unit, type);
    }
    throw InternalError("ImplOf: unknown condition of a trait");
  };
  Impl impl{.self_type = type, .traits = {}, .items = {}};
  for (const support::TraitImplementation& implementation : implemented) {
    if (!holds(implementation.where)) {
      continue;
    }
    impl.traits.push_back(implementation.trait);
    impl.items.insert(
        impl.items.end(), implementation.trait->requirements.begin(),
        implementation.trait->requirements.end());
  }
  return impl;
}

auto FoundElementType(const CompilationUnit& unit, TypeId element) -> TypeId {
  return unit.types.Intern(
      Type{TupleType{
          .elements = {
              BorrowedPointerTo(
                  unit.types, element, support::Mutability::kMutable),
              unit.builtins.machine_bool}}});
}

auto ElementAllocationOf(const CompilationUnit& unit, TypeId type)
    -> std::optional<ElementAllocation> {
  const Type& stated = unit.types.Get(type);
  if (stated.IsDeclaredBy(support::LibraryDecl::kDynamicArray)) {
    return ElementAllocation{
        .allocate = support::BuiltinFn::kDynamicArrayPlace, .arguments = 3};
  }
  return std::nullopt;
}

// An integral type's laid out as words: each operator the language defines on
// it that a body built at its width answers, an operator taking or answering
// another integral type a family taken at that type.
auto WordsInterface(TypeId type) -> TypeInterface {
  TypeInterface interface{.type = type, .operations = {}, .families = {}};
  for (const support::IntegralOperation& operation :
       support::IntegralOperations()) {
    if (!support::IsAnsweredAtItsWidth(operation.op)) {
      continue;
    }
    (IntegralSignatureOf(operation.op).TakenAtAType() ? interface.families
                                                      : interface.operations)
        .emplace_back(operation.op);
  }
  return interface;
}

auto TypeInterfaceOf(const CompilationUnit& unit, TypeId type)
    -> std::optional<TypeInterface> {
  const Type& stated = unit.types.Get(type);
  if (IsExpandedIntegral(unit.types, type)) {
    return WordsInterface(type);
  }
  if (stated.IsDeclaredBy(support::LibraryDecl::kDynamicArray)) {
    return ContainerInterface(unit, type, kDynamicArrayOperations);
  }
  if (stated.IsDeclaredBy(support::LibraryDecl::kQueue)) {
    return ContainerInterface(unit, type, kQueueOperations);
  }
  // An associative array's own methods and its language traits' items beside
  // its library traits' items. The two arms of a conditional whose condition
  // is ambiguous are not combined entry by entry: where they differ, the
  // answer is the type's default (LRM 11.4.11).
  if (stated.IsDeclaredBy(support::LibraryDecl::kAssociativeArray)) {
    std::vector<support::ValueOperation> operations;
    AddImplItems(unit, type, operations);
    return InterfaceOf(
        type, std::move(operations), kAssociativeArrayOperations);
  }
  if (stated.Is<UnpackedArrayType>()) {
    return FixedArrayInterface(unit, type);
  }
  if (const auto* tuple = stated.As<TupleType>()) {
    // A tuple of anything but data -- the values a closure keeps -- is no
    // value the language operates on.
    if (!IsDataType(unit.types, type)) {
      return std::nullopt;
    }
    return PartsInterface(
        type, OptionalOperationsOfProduct(unit, tuple->elements));
  }
  if (const std::optional<RecordKind> kind = RecordKindOf(unit, type)) {
    const std::vector<TypeId> members = PartTypes(unit, type);
    switch (*kind) {
      case RecordKind::kStruct:
        return PartsInterface(
            type, OptionalOperationsOfProduct(unit, members),
            StructureCalledBy(unit, type));
      case RecordKind::kUnion:
        return PartsInterface(type, OptionalOperationsOfUnion(unit, members));
      case RecordKind::kTaggedUnion:
        return PartsInterface(
            type, OptionalOperationsOfTaggedUnion(unit, members));
    }
    throw InternalError("mir: unknown record kind");
  }
  return std::nullopt;
}

auto Declares(const TypeInterface& interface, support::ValueOperation answers)
    -> bool {
  return std::ranges::contains(interface.operations, answers) ||
         std::ranges::contains(interface.families, answers);
}

auto OperationDeclarationOf(
    const CompilationUnit& unit, const TypeOperationTarget& source)
    -> std::optional<CallableCode> {
  const std::optional<TypeInterface> interface =
      TypeInterfaceOf(unit, source.type);
  if (!interface.has_value() || !Declares(*interface, source.answers)) {
    return std::nullopt;
  }
  return ValueOperationDeclaration(
      unit, source.type, source.answers, source.arguments);
}

auto PassedAsDeclared(
    const CompilationUnit& unit, Builder block, const CallableCode& declared,
    std::optional<ExprId> receiver, std::vector<ExprId> operands)
    -> PassedOperands {
  if (receiver.has_value() != declared.receiver.has_value()) {
    throw InternalError(
        "mir: a call of a type's operation hands a receiver where its "
        "declaration takes none, or none where it takes one -- please report "
        "this as a bug");
  }
  std::vector<TypeId> taken;
  for (const LocalId param : declared.params) {
    if (param != declared.receiver && param != declared.caller_location) {
      taken.push_back(declared.locals.Get(param).type);
    }
  }
  if (operands.size() != taken.size()) {
    throw InternalError(
        "mir: a call of a type's operation hands it other operands than its "
        "declaration takes -- please report this as a bug");
  }
  for (std::size_t i = 0; i < operands.size(); ++i) {
    operands[i] = PassedAs(unit, block, operands[i], taken[i]);
  }
  return PassedOperands{
      .receiver = receiver.transform([&](ExprId object) {
        return PassedAs(
            unit, block, object, declared.locals.Get(*declared.receiver).type);
      }),
      .arguments = std::move(operands)};
}

auto ContainerOperationCall(
    const CompilationUnit& unit, Builder block, support::ValueOperation method,
    ExprId receiver, const std::vector<ExprId>& operands, TypeId result_type,
    const std::vector<TypeId>& type_arguments) -> std::optional<Expr> {
  const TypeOperationTarget target{
      .type = block.Get(receiver).type,
      .answers = method,
      .arguments = type_arguments};
  const std::optional<CallableCode> declared =
      OperationDeclarationOf(unit, target);
  if (!declared.has_value() || !declared->receiver.has_value()) {
    return std::nullopt;
  }
  PassedOperands passed =
      PassedAsDeclared(unit, block, *declared, receiver, operands);
  return MakeCallExpr(
      Direct{.target = target, .receiver = passed.receiver},
      std::move(passed.arguments), result_type);
}

auto MakeElementAccess(
    const CompilationUnit& unit, Builder block, const ElementAccess& access,
    ExprId receiver, TypeId element) -> Expr {
  const support::BuiltinFn answers =
      EntryOver(unit, access.entry, block.Get(receiver).type);
  if (std::optional<Expr> own = ContainerOperationCall(
          unit, block, answers, receiver, {access.coordinate},
          BorrowedPointerTo(unit.types, element, access.mutability))) {
    return *std::move(own);
  }
  return MakeCallExpr(
      Direct{.target = answers, .receiver = receiver}, {access.coordinate},
      unit.types.Intern(
          Type{ReferenceType{
              .referent = element, .mutability = access.mutability}}));
}

auto OperationNamedByEntry(
    const CompilationUnit& unit, TypeId type, support::BuiltinFn entry)
    -> std::optional<support::ValueOperation> {
  const std::optional<TypeInterface> interface = TypeInterfaceOf(unit, type);
  if (!interface.has_value()) {
    return std::nullopt;
  }
  const auto named = [&](const support::ValueOperation& operation) {
    return std::visit(
        Overloaded{
            [&](support::LibraryAnsweredItem item) {
              return support::LibraryEntryOf(item) == entry;
            },
            [&](support::BuiltinFn method) { return method == entry; },
            [](support::EqualityItem) { return false; },
            [](support::ValueStep) { return false; },
            [](support::IntegralOp) { return false; }},
        operation);
  };
  for (const std::vector<support::ValueOperation>* declared :
       {&interface->operations, &interface->families}) {
    const auto found = std::ranges::find_if(*declared, named);
    if (found != declared->end()) {
      return *found;
    }
  }
  return std::nullopt;
}

auto ImplementsLanguageTrait(
    const CompilationUnit& unit, TypeId type,
    const support::LanguageTrait& trait) -> bool {
  const std::optional<TypeInterface> interface = TypeInterfaceOf(unit, type);
  return interface.has_value() &&
         std::ranges::all_of(
             trait.requirements, [&](support::BuiltinFn requirement) {
               return Declares(*interface, requirement);
             });
}

auto TypeOperationKindOf(
    const CompilationUnit& unit, TypeId type, support::ValueOperation answers)
    -> std::optional<TypeOperationKind> {
  using Kind = std::optional<TypeOperationKind>;
  // An operation a type has by declaring it: a record's default alone, which
  // its declaration states; what its interface declares; and the default of a
  // data type no interface states, which code holding an array asks by the
  // element type alone.
  const auto declared = [&](bool is_default) -> Kind {
    if (RecordKindOf(unit, type).has_value()) {
      return is_default ? Kind{TypeOperationKind::kDefault} : std::nullopt;
    }
    // An integral type's operators are bodies of its own, and its default is
    // a data type's, which its interface states nothing about.
    if (IsExpandedIntegral(unit.types, type)) {
      if (is_default) {
        return TypeOperationKind::kDefault;
      }
      return Declares(WordsInterface(type), answers)
                 ? Kind{TypeOperationKind::kExpandedIntegral}
                 : std::nullopt;
    }
    if (const std::optional<TypeInterface> interface =
            TypeInterfaceOf(unit, type)) {
      if (!Declares(*interface, answers)) {
        return std::nullopt;
      }
      return IsLaidOutContainer(unit.types, type)
                 ? Kind{TypeOperationKind::kContainer}
                 : Kind{TypeOperationKind::kStructural};
    }
    if (is_default && IsDataType(unit.types, type)) {
      return TypeOperationKind::kDefault;
    }
    return std::nullopt;
  };
  return std::visit(
      Overloaded{
          [&](support::LibraryAnsweredItem item) -> Kind {
            return declared(std::holds_alternative<support::DefaultItem>(item));
          },
          [&](support::EqualityItem) -> Kind { return declared(false); },
          [&](support::BuiltinFn) -> Kind { return declared(false); },
          [&](support::ValueStep) -> Kind { return declared(false); },
          [&](support::IntegralOp) -> Kind { return declared(false); }},
      answers);
}

auto ClosureAnswerType(const CompilationUnit& unit, TypeId closure) -> TypeId {
  const auto* type = unit.types.Get(closure).As<ClosureType>();
  if (type == nullptr) {
    throw InternalError(
        "mir: what a closure answers is asked of a type that is no closure -- "
        "please report this as a bug");
  }
  return unit.callables.Get(unit.BodyOf(type->closure_id)).code.result_type;
}

auto ElementIndexType(const TypePool& types, TypeId array) -> TypeId {
  return types.Get(array).IndexType().value_or(PositionType(types));
}

auto IndexExpressionType(const TypePool& types, TypeId index) -> TypeId {
  const Type& stated = types.Get(index);
  if (!stated.IsIntegral() || IsFourState(stated.Integral().state_kind)) {
    return index;
  }
  IntegralType holding_unknowns = stated.Integral();
  holding_unknowns.state_kind = IntegralStateKind::kFourState;
  return types.Intern(Type{holding_unknowns});
}

auto SeenIndexType(const CompilationUnit& unit, TypeId array) -> TypeId {
  return unit.types.Get(array).IndexType().value_or(unit.builtins.int_type);
}

auto OrderType(const TypePool& types) -> TypeId {
  return DynamicArrayOf(
      types, types.Intern(
                 Type{IntegralType{
                     .bit_width = 64,
                     .signedness = Signedness::kSigned,
                     .state_kind = IntegralStateKind::kTwoState}}));
}

auto ChangedRangeType(const TypePool& types) -> TypeId {
  const TypeId position = PositionType(types);
  return types.Intern(Type{TupleType{.elements = {position, position}}});
}

auto BitCountControlType(const TypePool& types) -> TypeId {
  return PackedVectorOf(types, kBitValueCount, IntegralStateKind::kFourState);
}

}  // namespace lyra::mir
