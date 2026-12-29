#include "lyra/lowering/hir_to_mir/associative_bodies.hpp"

#include <array>
#include <cstdint>
#include <functional>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/concatenated.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/array_method_bodies.hpp"
#include "lyra/lowering/hir_to_mir/bitstream.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/operation_bodies.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/mir/array_impls.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/integral_operation.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"
#include "lyra/value/container_core.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The kind of index the core of an associative array indexed by `index`
// orders its entries by (LRM 7.8.1 -- 7.8.5): an integral value, an enumeration
// included, by its number; a string; a class handle and a `chandle` by what
// they name; a wildcard index by the number it names; and any other type by
// nothing the core knows.
auto IndexKindOf(const mir::CompilationUnit& unit, mir::TypeId index)
    -> value::IndexKind {
  const mir::Type& type = unit.types.Get(index);
  if (type.IsIntegral()) {
    return value::IndexKind::kIntegral;
  }
  if (type.IsDeclaredBy(support::LibraryDecl::kString)) {
    return value::IndexKind::kString;
  }
  if (type.IsDeclaredBy(support::LibraryDecl::kWildcardIndex)) {
    return value::IndexKind::kWildcard;
  }
  if (type.Is<mir::ManagedRefType>()) {
    return value::IndexKind::kClassHandle;
  }
  if (type.Is<mir::UnmanagedRefType>()) {
    return value::IndexKind::kChandle;
  }
  return value::IndexKind::kOther;
}

// The bodies built over the entries of one associative array type (LRM 7.8):
// each a program over the element type's and the index type's own operations
// and the library's core, which keeps the entries' storage and, for an index
// whose order the language fixes, their order. Where an index names an entry
// is found by the core for such an index, and by these bodies, comparing each
// entry's index by the index type's equality, for any other (LRM 7.8.5).
class AssociativeBodies : public ArrayMethodBodies<AssociativeBodies> {
  friend class OperationBodies;
  friend class ArrayMethodBodies<AssociativeBodies>;
  friend struct AssociativeOperationBodies;

 public:
  AssociativeBodies(
      const mir::CompilationUnit& unit, mir::TypeId array, mir::TypeId element,
      mir::TypeId index)
      : ArrayMethodBodies(
            unit, array, {element},
            [array](support::ValueOperation answers) -> mir::DirectTarget {
              return mir::TypeOperationTarget{
                  .type = array, .answers = answers};
            }),
        index_(index),
        index_expression_(mir::IndexExpressionType(unit.types, index)),
        kind_(IndexKindOf(unit, index)) {
  }

  // Every operation an associative array of this type answers with a body,
  // each its type's interface declares.
  auto Build(const mir::TypeOperationTarget& source) -> mir::CallableCode {
    return std::visit(
        Overloaded{
            [&](support::ValueStep step) -> mir::CallableCode {
              return Step(step);
            },
            [](support::IntegralOp) -> mir::CallableCode { NoBodyBuilt(); },
            [&](support::EqualityItem item) {
              return AnswerEquality(*this, item);
            },
            [&](support::LibraryAnsweredItem trait_item) {
              return std::visit(
                  Overloaded{
                      [&](support::ChangeTestItem item) {
                        return AnswerChangeTest(*this, item);
                      },
                      [&](support::UnknownItem item) -> mir::CallableCode {
                        switch (item) {
                          case support::UnknownItem::kHasUnknown:
                            return HasUnknown();
                          case support::UnknownItem::kMergeConditional:
                            NoBodyBuilt();
                        }
                        throw InternalError(
                            "hir_to_mir: unknown unknown-bit item");
                      },
                      [&](support::StreamItem item) -> mir::CallableCode {
                        switch (item) {
                          case support::StreamItem::kBitstreamWidth:
                            return BitWidth();
                          case support::StreamItem::kCountBits:
                            return CountBits();
                          case support::StreamItem::kToBitVec:
                            return ToBitVec();
                          case support::StreamItem::kToBitstream:
                          case support::StreamItem::kFromBitstream:
                          case support::StreamItem::kFromBitVec:
                            NoBodyBuilt();
                        }
                        throw InternalError("hir_to_mir: unknown stream item");
                      },
                      [&](support::PositionsItem item) -> mir::CallableCode {
                        switch (item) {
                          case support::PositionsItem::kTakePositions:
                            return TakePositions();
                          case support::PositionsItem::kPositionCount:
                          case support::PositionsItem::kToPositions:
                          case support::PositionsItem::kFromPositions:
                          case support::PositionsItem::kWritePositions:
                            NoBodyBuilt();
                        }
                        throw InternalError(
                            "hir_to_mir: unknown positions item");
                      },
                      [&](support::DefaultItem item) -> mir::CallableCode {
                        switch (item) {
                          case support::DefaultItem::kDeclaredDefault:
                            return Default();
                        }
                        throw InternalError("hir_to_mir: unknown default item");
                      },
                      [&](support::ElementAccessItem item)
                          -> mir::CallableCode {
                        switch (item) {
                          case support::ElementAccessItem::kElementPlace:
                            return ElementPlace();
                          case support::ElementAccessItem::kGetUnchecked:
                          case support::ElementAccessItem::kGetUncheckedMut:
                            NoBodyBuilt();
                        }
                        throw InternalError(
                            "hir_to_mir: unknown element-access item");
                      },
                      [](support::ResizeItem item) -> mir::CallableCode {
                        NoResize(item);
                      }},
                  trait_item);
            },
            [&](support::BuiltinFn fn) -> mir::CallableCode {
              return OperationBodyOf(fn).build(*this, source);
            }},
        source.answers);
  }

  // One of the array's own methods or an item of a language trait it
  // implements, and how its body is built.
  struct OperationBody {
    support::BuiltinFn name;
    mir::CallableCode (*build)(
        AssociativeBodies& bodies, const mir::TypeOperationTarget& source);
  };

 private:
  // The row of this kind's table building the operation `name`, which this
  // kind's interface declares.
  [[nodiscard]] static auto OperationBodyOf(support::BuiltinFn name)
      -> const OperationBody&;

  auto Step(support::ValueStep step) -> mir::CallableCode {
    switch (step) {
      case support::ValueStep::kCopy:
        return Copy();
      // A relocation is no operation of a type's: it moves a value's bytes
      // whatever the type.
      case support::ValueStep::kRelocate:
        throw InternalError(
            "hir_to_mir: an associative array is asked a relocation as an "
            "operation of its type -- please report this as a bug");
      case support::ValueStep::kAssign:
        return Assign();
      case support::ValueStep::kEnd:
        return End();
    }
    throw InternalError("hir_to_mir: unknown value step");
  }

  // The index the parameter `local` refers to, as the place it is.
  auto IndexAt(mir::Builder block, mir::LocalId local) -> mir::ExprId {
    return Referent(block, local, index_);
  }

  // The index expression the parameter `local` refers to, as the place it is,
  // which an access is handed before anything says it names an entry.
  auto IndexExpressionAt(mir::Builder block, mir::LocalId local)
      -> mir::ExprId {
    return Referent(block, local, index_expression_);
  }

  // What answers, in the block it is handed, the place of the index that
  // expression is cast to (LRM 7.8.4), once it is known to hold no x or z: a
  // local declared in `block`, or the expression's own place where it is
  // already of the index type.
  auto CastToIndex(
      mir::CallableCode& code, mir::Builder block, mir::LocalId local)
      -> std::function<mir::ExprId(mir::Builder)> {
    if (index_expression_ == index_) {
      return [this, local](mir::Builder at) { return IndexAt(at, local); };
    }
    const mir::LocalId index = Declared(
        code, block, index_,
        ConvertToType(Unit(), block, IndexExpressionAt(block, local), index_));
    return
        [this, index](mir::Builder at) { return at.LocalPlace(index, index_); };
  }

  // An address owning nothing, to read or to write, of storage holding no
  // known type, and where an element and an index lie.
  [[nodiscard]] auto Address(support::Mutability mutability) const
      -> mir::TypeId {
    return Unit().types.Intern(
        mir::Type{mir::PointerType{
            .pointee = Unit().types.Intern(mir::Type{mir::VoidType{}}),
            .ownership = mir::PointerOwnership::kBorrowed,
            .mutability = mutability}});
  }
  [[nodiscard]] auto ElementPointer(support::Mutability mutability) const
      -> mir::TypeId {
    return mir::BorrowedPointerTo(Unit().types, ElementType(), mutability);
  }
  [[nodiscard]] auto IndexPointer(support::Mutability mutability) const
      -> mir::TypeId {
    return mir::BorrowedPointerTo(Unit().types, index_, mutability);
  }

  // Whether the address `address` is one.
  auto IsSome(mir::Builder block, mir::ExprId address) -> mir::ExprId {
    return BuildConditionNot(Unit(), block, IsNull(block, address));
  }
  static auto NoAddress(mir::Builder block, mir::TypeId pointer)
      -> mir::ExprId {
    return block.Add(mir::Expr{.data = mir::NullLiteral{}, .type = pointer});
  }

  auto CoreAddress(
      mir::Builder block, support::BuiltinFn fn, mir::ExprId array,
      std::vector<mir::ExprId> arguments) -> mir::ExprId {
    return Core(
        block, fn, array, std::move(arguments),
        Address(support::Mutability::kMutable));
  }
  void CoreStatement(
      mir::Builder block, support::BuiltinFn fn, mir::ExprId array,
      std::vector<mir::ExprId> arguments) {
    Statement(
        block,
        Core(
            block, fn, array, std::move(arguments), Unit().builtins.void_type));
  }

  // The element and the index of the entry whose element lies at the address
  // `entry`, as places.
  auto ElementOf(
      mir::Builder block, mir::ExprId entry, support::Mutability mutability)
      -> mir::ExprId {
    return block.Deref(
        Unit().types, CastTo(block, entry, ElementPointer(mutability)),
        ElementType());
  }
  auto IndexOf(mir::Builder block, mir::ExprId array, mir::ExprId entry)
      -> mir::ExprId {
    return block.Deref(
        Unit().types,
        CastTo(
            block,
            CoreAddress(
                block, support::BuiltinFn::kAssociativeArrayIndexOf, array,
                {entry}),
            IndexPointer(support::Mutability::kReadOnly)),
        index_);
  }
  // Where the index the place `index` names lies, as the core reads it.
  auto AddressOfIndex(mir::Builder block, mir::ExprId index) -> mir::ExprId {
    return block.Add(
        mir::MakeAddressOfExpr(
            index, IndexPointer(support::Mutability::kReadOnly)));
  }

  // Whether the index expression the place `index` names names an entry at all:
  // one holding x or z names none (LRM 7.8.4, 7.8.6), which is asked only
  // where its type can hold one.
  auto Names(mir::Builder block, mir::ExprId index)
      -> std::optional<mir::ExprId> {
    if (kind_ == value::IndexKind::kWildcard) {
      return BuildConditionNot(
          Unit(), block,
          block.Add(
              mir::MakeBuiltinCall(
                  Unit(), block.Body(),
                  support::BuiltinFn::kWildcardIndexHasUnknown, std::nullopt,
                  {block.AsValue(Unit().types, index)},
                  Unit().builtins.machine_bool)));
    }
    if (!mir::CarriesUnknowns(Unit(), index_expression_)) {
      return std::nullopt;
    }
    return BuildConditionNot(
        Unit(), block,
        BuildValueOperation(
            Unit(), block, support::UnknownItem::kHasUnknown, index, {},
            Unit().builtins.machine_bool));
  }

  // A local holding where the element of the entry the index the place
  // `index(block)` names lies in the array the place `array(block)` names, or
  // no address, the index holding no x or z: found by the core where it orders
  // the index, and otherwise by comparing each entry's index by the index
  // type's equality, which answers known where neither holds x or z (LRM
  // 7.8.5).
  template <typename ArrayAt, typename IndexAt>
  auto Found(
      mir::CallableCode& code, mir::Builder block, ArrayAt array, IndexAt index)
      -> mir::LocalId {
    const mir::TypeId address = Address(support::Mutability::kMutable);
    if (kind_ != value::IndexKind::kOther) {
      return Declared(
          code, block, address,
          CoreAddress(
              block, support::BuiltinFn::kAssociativeArrayFind, array(block),
              {AddressOfIndex(block, index(block))}));
    }
    // A cursor from the first entry, advanced while the entry it is at holds
    // an index unequal to this one; no two entries hold equal indices, so it
    // stops at the one found, or past the last.
    const mir::LocalId found = Declared(
        code, block, address,
        CoreAddress(
            block, support::BuiltinFn::kAssociativeArrayFirst, array(block),
            {}));
    const mir::ExprId unequal = BuildConditionNot(
        Unit(), block,
        ReduceToCondition(
            Unit(), block,
            PartEqual(
                block,
                IndexOf(block, array(block), block.ReadLocal(found, address)),
                index(block), index_)));
    block.AppendStmt(
        mir::ForStmt{
            .init = {},
            .condition = Chosen(
                block, IsSome(block, block.ReadLocal(found, address)), unequal,
                BuildMachineBool(Unit(), block, false),
                Unit().builtins.machine_bool),
            .step = {block.Add(
                mir::MakeAssignExpr(
                    Unit().builtins, block.LocalPlace(found, address),
                    CoreAddress(
                        block, support::BuiltinFn::kAssociativeArrayNext,
                        array(block), {block.ReadLocal(found, address)})))},
            .scope = block.AddScope(mir::Block{})});
    return found;
  }

  // A loop over the entries of the array the place `array(block)` names, in
  // its order, after what `block` holds, whose body `each(body, entry)`
  // states, `entry` the local holding where each one's element lies.
  template <typename ArrayAt, typename Each>
  void ForEachEntry(
      mir::CallableCode& code, mir::Builder block, ArrayAt array, Each each) {
    const mir::TypeId address = Address(support::Mutability::kMutable);
    const mir::LocalId entry = code.AddLocal(address);
    mir::Block body;
    mir::Builder body_builder = block.Into(body);
    each(body_builder, entry);
    const mir::BlockId scope = block.AddScope(std::move(body));
    std::vector<mir::ForInit> init;
    init.emplace_back(
        mir::ForInitDecl{
            .induction_var = entry,
            .init = CoreAddress(
                block, support::BuiltinFn::kAssociativeArrayFirst, array(block),
                {})});
    block.AppendStmt(
        mir::ForStmt{
            .init = std::move(init),
            .condition = IsSome(block, block.ReadLocal(entry, address)),
            .step = {block.Add(
                mir::MakeAssignExpr(
                    Unit().builtins, block.LocalPlace(entry, address),
                    CoreAddress(
                        block, support::BuiltinFn::kAssociativeArrayNext,
                        array(block), {block.ReadLocal(entry, address)})))},
            .scope = scope});
  }

  // How an LRM 7.12 method's body walks this array's entries: by index, in
  // the array's order from either end, until `until`, where there is one, is
  // raised or as many entries are visited as the array held when the walk
  // began, the next index asked of the one held, so nothing reached through an
  // entry outlives a call of the clause, and entries a clause adds do not
  // lengthen the walk.
  template <typename Each>
  void WalkEntries(
      mir::CallableCode& code, mir::Builder block, mir::LocalId array,
      WalkFrom from, std::optional<mir::LocalId> until, Each each) {
    const mir::TypeId pointer = IndexPointer(support::Mutability::kReadOnly);
    const auto [edge, step] = [&] {
      switch (from) {
        case WalkFrom::kFirst:
          return std::pair{
              support::BuiltinFn::kAssocFirst, support::BuiltinFn::kAssocNext};
        case WalkFrom::kLast:
          return std::pair{
              support::BuiltinFn::kAssocLast, support::BuiltinFn::kAssocPrev};
      }
      throw InternalError("hir_to_mir: unknown walk start");
    }();
    const auto read = [&](mir::Builder at) { return Read(at, array); };
    const mir::LocalId count =
        DeclaredCount(code, block, CountOf(block, read(block)));
    const mir::LocalId index = DeclaredAtDefault(code, block, index_);
    const mir::LocalId found = Declared(
        code, block, pointer, Own(block, edge, read(block), {}, pointer));
    const mir::TypeId machine = Unit().builtins.machine_int64;
    const mir::LocalId visited = code.AddLocal(machine);
    mir::Block body;
    mir::Builder body_builder = block.Into(body);
    AssignLocal(
        Unit(), body_builder, index,
        body_builder.AsValue(
            Unit().types,
            body_builder.Deref(
                Unit().types, body_builder.ReadLocal(found, pointer), index_)));
    each(body_builder, EntryAt(code, array, index));
    const mir::BlockId scope = block.AddScope(std::move(body));
    const std::array within{
        IsSome(block, block.ReadLocal(found, pointer)),
        mir::BuildMachineIntComparison(
            Unit(), block, mir::BinaryOp::kLessThan, CountNow(block, visited),
            CountNow(block, count))};
    std::vector<mir::ForInit> init;
    init.emplace_back(
        mir::ForInitDecl{
            .induction_var = visited, .init = CountLiteral(block, 0)});
    block.AppendStmt(
        mir::ForStmt{
            .init = std::move(init),
            .condition = GoesOn(block, AllHold(Unit(), block, within), until),
            .step =
                {block.Add(
                     mir::MakeAssignExpr(
                         Unit().builtins, block.LocalPlace(found, pointer),
                         Own(block, step, read(block),
                             {block.LocalPlace(index, index_)}, pointer))),
                 block.Add(
                     mir::MakeAssignExpr(
                         Unit().builtins, block.LocalPlace(visited, machine),
                         mir::BuildMachineIntBinary(
                             Unit(), block, mir::BinaryOp::kAdd,
                             CountNow(block, visited),
                             CountLiteral(block, 1))))},
            .scope = scope});
  }

  // The element at an entry's index, where it lies: the value an index naming
  // no entry reads, where a clause took the entry away (LRM 7.8.6).
  auto EntryElement(mir::Builder at, const HeldEntry& entry) -> mir::ExprId {
    return at.Deref(
        Unit().types,
        Own(at, support::BuiltinFn::kAssocElement, ArrayOfEntry(at, entry),
            {AsIndexExpression(
                Unit(), at, at.LocalPlace(entry.index, entry.index_type),
                index_)},
            ElementPointer(support::Mutability::kReadOnly)),
        ElementType());
  }

  // LRM 7.12.5 `map`: an associative array of the same index type holding
  // each entry's key at the entry's index, an entry made at each.
  auto Mapped(const mir::TypeOperationTarget& source) -> mir::CallableCode {
    return Defined(
        Declaration(source), [&](mir::CallableCode& code, mir::Builder block,
                                 const std::vector<mir::LocalId>& p) {
          const std::optional<KeyClosure> key = KeyClosureOf(source, p);
          const mir::TypeId result = code.result_type;
          const mir::TypeId mapped_element =
              Unit().types.Get(result).ContainerElementType().value();
          AssociativeBodies into(Unit(), result, mapped_element, index_);
          const mir::LocalId mapped = DeclaredAtDefault(code, block, result);
          Walk(
              code, block, p[0], WalkFrom::kFirst, std::nullopt,
              [&](mir::Builder body, const HeldEntry& entry) {
                const mir::LocalId held = Declared(
                    code, body, mapped_element,
                    ConvertToType(
                        Unit(), body, KeyOf(body, key, entry), mapped_element));
                into.Committed(
                    code, body,
                    [&](mir::Builder at) {
                      return at.LocalPlace(mapped, result);
                    },
                    [&](mir::Builder at) { return IndexOfEntry(at, entry); },
                    body.ReadLocal(held, mapped_element));
              });
          block.AppendStmt(
              mir::ReturnStmt{.value = AnsweredLocal(block, mapped, result)});
        });
  }

  // Where the value an index naming no entry reads lies (LRM 7.8.6, 7.9.11):
  // the one a `default:` clause gave the array, or the element type's default.
  auto Absent(mir::CallableCode& code, mir::Builder block, mir::ExprId array)
      -> mir::ExprId {
    return DefaultOf(block, StatedDefaultOf(code, block, array));
  }

  // The same, read by the design (LRM 7.8.6): where the array was given no
  // `default:` value, the read is said with `report`, where it was written.
  auto Unwritten(
      mir::CallableCode& code, mir::Builder block, mir::ExprId array,
      support::BuiltinFn report) -> mir::ExprId {
    const mir::TypeId pointer = ElementPointer(support::Mutability::kReadOnly);
    const mir::LocalId stated = StatedDefaultOf(code, block, array);
    mir::Block said;
    mir::Builder said_builder = block.Into(said);
    Statement(
        said_builder,
        said_builder.Add(
            mir::MakeCallExpr(
                mir::Direct{.target = report}, {}, Unit().builtins.void_type)));
    block.AppendIfThen(
        IsNull(block, block.ReadLocal(stated, pointer)), std::move(said));
    return DefaultOf(block, stated);
  }

  // A local holding where the `default:` value the array the place `array`
  // names was given lies, or no address.
  auto StatedDefaultOf(
      mir::CallableCode& code, mir::Builder block, mir::ExprId array)
      -> mir::LocalId {
    return Declared(
        code, block, ElementPointer(support::Mutability::kReadOnly),
        StatedDefaultAt(block, array));
  }
  // Where the `default:` value the array the place `array` names was given
  // lies, or no address.
  auto StatedDefaultAt(mir::Builder block, mir::ExprId array) -> mir::ExprId {
    return CastTo(
        block,
        Core(
            block, support::BuiltinFn::kAssociativeArrayStatedDefault, array,
            {}, Address(support::Mutability::kReadOnly)),
        ElementPointer(support::Mutability::kReadOnly));
  }

  // Where the `default:` value the local `stated` holds lies, or the element
  // default where it holds no address.
  auto DefaultOf(mir::Builder block, mir::LocalId stated) -> mir::ExprId {
    const mir::TypeId pointer = ElementPointer(support::Mutability::kReadOnly);
    return Chosen(
        block, IsNull(block, block.ReadLocal(stated, pointer)),
        block.Add(
            mir::MakeBuiltinCall(
                Unit(), block.Body(), support::BuiltinFn::kElementDefault,
                std::nullopt, std::nullopt, {ElementType()}, {}, pointer)),
        block.ReadLocal(stated, pointer), pointer);
  }

  // `value(block)` built in the storage `storage` points at, of `type`.
  template <typename Value>
  auto BuiltAt(
      mir::Builder block, mir::ExprId storage, mir::TypeId type, Value value)
      -> mir::ExprId {
    const mir::TypeId pointer = mir::BorrowedPointerTo(
        Unit().types, type, support::Mutability::kMutable);
    return block.Add(
        mir::MakePlacementNewExpr(
            value(block),
            mir::PlacementAllocation{
                .allocate = support::BuiltinFn::kDefaultPlacementNew,
                .arguments = {CastTo(block, storage, pointer)}},
            pointer));
  }

  // The bounds the array the place `array` names is held to (LRM 7.10.5), and
  // the same named afresh for each use in a block.
  auto BoundsOf(mir::Builder block, mir::ExprId array) -> mir::ExprId {
    return block.Read(
        mir::LibraryRecordMemberPlace(
            Unit(), block, array, &value::AssociativeArrayCore::bounds));
  }
  template <typename ArrayAt>
  auto BoundsAtEachUse(ArrayAt array) {
    return [this, array](mir::Builder at) { return BoundsOf(at, array(at)); };
  }

  // An entry of the array the place `array(block)` names, its index a copy of
  // what `index(block)` names and its element holding `value`, made and
  // committed; where its element lies.
  template <typename ArrayAt, typename IndexAt>
  auto Committed(
      mir::CallableCode& code, mir::Builder block, ArrayAt array, IndexAt index,
      mir::ExprId value) -> mir::LocalId {
    const mir::ExprId element =
        BoundedElement(block, BoundsAtEachUse(array), value);
    const mir::TypeId address = Address(support::Mutability::kMutable);
    const mir::LocalId entry = Declared(
        code, block, address,
        CoreAddress(
            block, support::BuiltinFn::kAssociativeArrayPrepare, array(block),
            {}));
    Statement(
        block, BuiltAt(
                   block,
                   CoreAddress(
                       block, support::BuiltinFn::kAssociativeArrayIndexOf,
                       array(block), {block.ReadLocal(entry, address)}),
                   index_, [&](mir::Builder at) {
                     return at.AsValue(Unit().types, index(at));
                   }));
    Statement(
        block, BuiltAt(
                   block, block.ReadLocal(entry, address), ElementType(),
                   [&](mir::Builder) { return element; }));
    CoreStatement(
        block, support::BuiltinFn::kAssociativeArrayCommit, array(block),
        {block.ReadLocal(entry, address)});
    return entry;
  }

  // LRM Table 7-1: an array of no entries, told its index kind, the records of
  // its index and element types, and the bounds it is held to.
  auto Default() -> mir::CallableCode {
    return BodyOf(
        support::DefaultItem::kDeclaredDefault,
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          return Empty(
              block, block.ReadLocal(p[0], code.locals.Get(p[0]).type));
        });
  }
  auto Empty(mir::Builder block, mir::ExprId bounds) -> mir::ExprId {
    const auto record = [&](mir::TypeId of) {
      return TypeRecordOf(Unit(), block, of);
    };
    return block.Add(
        mir::MakeBuiltinCall(
            Unit(), block.Body(),
            support::BuiltinFn::kAssociativeArrayConstruct, std::nullopt,
            std::nullopt, {WholeType()},
            {mir::BuildMachineIntLiteral(
                 Unit(), block, static_cast<std::int64_t>(kind_)),
             record(index_), record(ElementType()), bounds},
            WholeType()));
  }

  // A local holding what an array held to `bounds` holds once the array the
  // parameter `source` refers to is assigned to it: the value a `default:`
  // clause gave that array and each of its entries, in order.
  auto DeclareCopyWithBounds(
      mir::CallableCode& code, mir::Builder block, mir::ExprId bounds,
      mir::LocalId source) -> mir::LocalId {
    const mir::LocalId made =
        Declared(code, block, WholeType(), Empty(block, bounds));
    const auto into = [&](mir::Builder at) {
      return at.LocalPlace(made, WholeType());
    };
    const auto from = [&](mir::Builder at) { return Read(at, source); };
    const mir::TypeId stated_pointer =
        ElementPointer(support::Mutability::kReadOnly);
    const mir::LocalId stated = StatedDefaultOf(code, block, from(block));
    mir::Block given;
    mir::Builder given_builder = block.Into(given);
    SetDefaultTo(
        given_builder, into,
        given_builder.Deref(
            Unit().types, given_builder.ReadLocal(stated, stated_pointer),
            ElementType()));
    block.AppendIfThen(
        IsSome(block, block.ReadLocal(stated, stated_pointer)),
        std::move(given));
    ForEachEntry(code, block, from, [&](mir::Builder body, mir::LocalId entry) {
      const mir::TypeId address = Address(support::Mutability::kMutable);
      Committed(
          code, body, into,
          [&](mir::Builder at) {
            return IndexOf(at, from(at), at.ReadLocal(entry, address));
          },
          body.AsValue(
              Unit().types, ElementOf(
                                body, body.ReadLocal(entry, address),
                                support::Mutability::kReadOnly)));
    });
    return made;
  }

  // LRM 7.9.9: a copy of the array the parameter refers to, answered as a
  // value, as Rust's `Clone::clone` answers one, held to what it is held to.
  auto Copy() -> mir::CallableCode {
    return Defined(
        Declaration(support::ValueStep::kCopy),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::LocalId made = DeclareCopyWithBounds(
              code, block, BoundsOf(block, Read(block, p[0])), p[0]);
          block.AppendStmt(
              mir::ReturnStmt{.value = TakenOutOf(block, made, WholeType())});
        });
  }

  // The same, held to the bounds the second parameter holds (LRM 7.10.5).
  auto CopyWithBounds() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kCopyWithBounds),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::LocalId made = DeclareCopyWithBounds(
              code, block, block.ReadLocal(p[1], code.locals.Get(p[1]).type),
              p[0]);
          block.AppendStmt(
              mir::ReturnStmt{.value = TakenOutOf(block, made, WholeType())});
        });
  }

  // LRM 7.9.9: the array written over clears its entries and takes a copy of
  // each of the source's, as much of it as its own bounds admit (LRM 7.10.5);
  // the copy is made first, so writing an array over itself copies its entries
  // before ending them, and the array then takes the copy's entries as its own.
  auto Assign() -> mir::CallableCode {
    return Defined(
        Declaration(support::ValueStep::kAssign),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::LocalId made = DeclareCopyWithBounds(
              code, block, BoundsOf(block, Written(block, p[0])), p[1]);
          CoreStatement(
              block, support::BuiltinFn::kAssociativeArrayAdopt,
              Written(block, p[0]),
              {block.Add(
                  mir::Expr{
                      .data =
                          mir::BorrowExpr{
                              .operand = block.LocalPlace(made, WholeType())},
                      .type = Unit().types.Intern(
                          mir::Type{mir::ReferenceType{
                              .referent = WholeType(),
                              .mutability =
                                  support::Mutability::kMutable}})})});
          block.AppendStmt(
              mir::ReturnStmt{
                  .value = block.ReadLocal(p[0], code.locals.Get(p[0]).type)});
        });
  }

  // The array ended: the core ends each entry through its types' records,
  // leaving one a call leases to the last lease (LRM 13.5.2).
  auto End() -> mir::CallableCode {
    return Defined(
        Declaration(support::ValueStep::kEnd),
        [&](mir::CallableCode&, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          CoreStatement(
              block, support::BuiltinFn::kAssociativeArrayEnd,
              Written(block, p[0]), {});
        });
  }

  // The value a `default:` clause gives the array the place `array(block)`
  // names set to a copy of what the place `source` names (LRM 7.9.11).
  template <typename ArrayAt>
  void SetDefaultTo(mir::Builder block, ArrayAt array, mir::ExprId source) {
    const mir::ExprId element = BoundedElement(
        block, BoundsAtEachUse(array), block.AsValue(Unit().types, source));
    const mir::TypeId address = Address(support::Mutability::kMutable);
    const mir::ExprId storage = CoreAddress(
        block, support::BuiltinFn::kAssociativeArrayPrepareDefault,
        array(block), {});
    const mir::ExprId built = BuiltAt(
        block, storage, ElementType(), [&](mir::Builder) { return element; });
    CoreStatement(
        block, support::BuiltinFn::kAssociativeArraySetDefault, array(block),
        {CastTo(block, built, address)});
  }

  // LRM 7.9.1: how many entries the array holds, as an `int`.
  auto Size() -> mir::CallableCode {
    return Body(
        support::BuiltinFn::kSize,
        [&](mir::Builder block, const std::vector<mir::LocalId>& p) {
          return CountAsInt(block, Read(block, p[0]));
        });
  }
  auto CountAsInt(mir::Builder block, mir::ExprId array) -> mir::ExprId {
    return block.Add(
        mir::MakeBuiltinCall(
            Unit(), block.Body(), support::BuiltinFn::kIntegralFromInt,
            std::nullopt, {CountOf(block, array)}, Unit().builtins.int_type));
  }

  // LRM 7.9.3: 1 where the index names an entry, 0 otherwise.
  auto Exists() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kExists),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          ReturnWhereNamesNone(block, p[1], [&](mir::Builder at) {
            return mir::BuildIntLiteral(Unit(), at, 0);
          });
          const mir::LocalId found = Found(
              code, block, [&](mir::Builder at) { return Read(at, p[0]); },
              CastToIndex(code, block, p[1]));
          block.AppendStmt(
              mir::ReturnStmt{
                  .value = Chosen(
                      block,
                      IsNull(
                          block,
                          block.ReadLocal(
                              found, Address(support::Mutability::kMutable))),
                      mir::BuildIntLiteral(Unit(), block, 0),
                      mir::BuildIntLiteral(Unit(), block, 1),
                      Unit().builtins.int_type)});
        });
  }

  // `return` of what `answer` builds where the index expression the parameter
  // `index` refers to names no entry (LRM 7.8.6), stated where its type can
  // hold x or z.
  template <typename Answer>
  void ReturnWhereNamesNone(
      mir::Builder block, mir::LocalId index, Answer answer) {
    const std::optional<mir::ExprId> names =
        Names(block, IndexExpressionAt(block, index));
    if (!names.has_value()) {
      return;
    }
    ReturnWhere(block, BuildConditionNot(Unit(), block, *names), answer);
  }

  // LRM 7.8.6: where the element the index names lies, and where the value an
  // index naming no entry reads lies where it names none, which a read
  // answers without the array gaining an entry, saying so where the array was
  // given no `default:` value.
  auto ElementRead() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kAssocElement),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::TypeId pointer =
              ElementPointer(support::Mutability::kReadOnly);
          ReturnWhereNamesNone(block, p[1], [&](mir::Builder at) {
            return Unwritten(
                code, at, Read(at, p[0]),
                support::BuiltinFn::kAssociativeArrayReadAtAnInvalidIndex);
          });
          const mir::TypeId address = Address(support::Mutability::kMutable);
          const mir::LocalId found = Found(
              code, block, [&](mir::Builder at) { return Read(at, p[0]); },
              CastToIndex(code, block, p[1]));
          ReturnWhere(
              block, IsSome(block, block.ReadLocal(found, address)),
              [&](mir::Builder at) {
                return CastTo(at, at.ReadLocal(found, address), pointer);
              });
          block.AppendStmt(
              mir::ReturnStmt{
                  .value = Unwritten(
                      code, block, Read(block, p[0]),
                      support::BuiltinFn::
                          kAssociativeArrayReadAtAMissingEntry)});
        });
  }

  // What a write's step finds: where the element lies, or no address, and
  // whether the write made it.
  auto FoundElement(mir::Builder block, mir::ExprId element, mir::ExprId made)
      -> mir::ExprId {
    return block.Add(
        mir::Expr{
            .data = mir::CompositeExpr{.parts = {element, made}},
            .type = mir::FoundElementType(Unit(), ElementType())});
  }

  // LRM 7.8.6, 7.8.7: where a write through the index lands: the element of
  // the entry it names, or one made for it holding the value an index naming
  // no entry reads, and nowhere where it holds x or z, which ignores the
  // write and says so.
  auto ElementPlace() -> mir::CallableCode {
    return Defined(
        Declaration(support::ElementAccessItem::kElementPlace),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::TypeId pointer =
              ElementPointer(support::Mutability::kMutable);
          const mir::TypeId address = Address(support::Mutability::kMutable);
          ReturnWhereNamesNone(block, p[1], [&](mir::Builder at) {
            Statement(
                at, at.Add(
                        mir::MakeCallExpr(
                            mir::Direct{
                                .target = support::BuiltinFn::
                                    kAssociativeArrayWrittenAtAnInvalidIndex},
                            {}, Unit().builtins.void_type)));
            return FoundElement(
                at, NoAddress(at, pointer),
                BuildMachineBool(Unit(), at, false));
          });
          const auto array = [&](mir::Builder at) { return Written(at, p[0]); };
          const auto index = CastToIndex(code, block, p[1]);
          const mir::LocalId found = Found(code, block, array, index);
          ReturnWhere(
              block, IsSome(block, block.ReadLocal(found, address)),
              [&](mir::Builder at) {
                return FoundElement(
                    at, CastTo(at, at.ReadLocal(found, address), pointer),
                    BuildMachineBool(Unit(), at, false));
              });
          const mir::TypeId absent_pointer =
              ElementPointer(support::Mutability::kReadOnly);
          const mir::LocalId absent = Declared(
              code, block, absent_pointer, Absent(code, block, array(block)));
          const mir::LocalId made = Committed(
              code, block, array, index,
              block.AsValue(
                  Unit().types,
                  block.Deref(
                      Unit().types, block.ReadLocal(absent, absent_pointer),
                      ElementType())));
          block.AppendStmt(
              mir::ReturnStmt{
                  .value = FoundElement(
                      block,
                      CastTo(block, block.ReadLocal(made, address), pointer),
                      BuildMachineBool(Unit(), block, true))});
        });
  }

  // The lowest and the highest number of the index type, in its own order (LRM
  // 7.8.4), which are the ends of the addresses a memory task has in an array
  // of this type (LRM 21.4.1). An address is 64 bits, so each is the 64 bits of
  // its number, and the index type of an array a task takes has no more.
  auto AddressEnds(mir::Builder block) -> std::vector<mir::ExprId> {
    const mir::IntegralType index = Unit().types.Get(index_).Integral();
    constexpr std::uint64_t kAddressBits = 64;
    const std::uint64_t beyond = kAddressBits - index.bit_width;
    const bool is_signed = index.signedness == mir::Signedness::kSigned;
    const auto end = [&](std::uint64_t bits) {
      return mir::BuildMachineIntLiteral(
          Unit(), block, static_cast<std::int64_t>(bits));
    };
    const std::uint64_t lowest_signed = ~std::uint64_t{0}
                                        << (kAddressBits - 1 - beyond);
    return is_signed ? std::vector{end(lowest_signed), end(~lowest_signed)}
                     : std::vector{end(0), end(~std::uint64_t{0} >> beyond)};
  }

  // LRM 21.4.1: an associative memory loaded from the words a memory task
  // read, each landing on the entry its address names, built as an ordinary
  // access is handed an index so it is the entry that access reaches, and made
  // where there is none.
  auto LoadWords() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kLoadWords),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          TellWords(
              block, p[1], support::BuiltinFn::kMemoryWordsReadKeyed,
              AddressEnds(block));
          const mir::TypeId machine = Unit().builtins.machine_int64;
          const mir::TypeId found_type =
              mir::FoundElementType(Unit(), ElementType());
          const mir::TypeId pointer =
              ElementPointer(support::Mutability::kMutable);
          ForEachIndex(
              code, block,
              AskWords(
                  block, p[1], support::BuiltinFn::kMemoryWordsCount, {},
                  machine),
              [&](mir::Builder body, mir::LocalId k) {
                const mir::LocalId key = Declared(
                    code, body, index_expression_,
                    body.Add(
                        mir::MakeBuiltinCall(
                            Unit(), body.Body(),
                            support::BuiltinFn::kIntegralFromInt, std::nullopt,
                            {AskWords(
                                body, p[1], support::BuiltinFn::kMemoryWordsKey,
                                {CountNow(body, k)}, machine)},
                            index_expression_)));
                const mir::LocalId found = Declared(
                    code, body, found_type,
                    Own(body, support::ElementAccessItem::kElementPlace,
                        Written(body, p[0]),
                        {body.LocalPlace(key, index_expression_)}, found_type));
                const mir::ExprId element = body.Read(body.Add(
                    mir::MakeFieldAccessExpr(
                        body.LocalPlace(found, found_type),
                        mir::ComponentFieldTarget{
                            .position = base::ComponentIndex{0}},
                        pointer)));
                Statement(
                    body, body.Add(BuildStoreExpr(
                              Unit(), body,
                              AccessPath{
                                  .owner = body.Deref(
                                      Unit().types, element, ElementType()),
                                  .descent = {}},
                              ElementAt(
                                  body, support::BuiltinFn::kMemoryWordsWord,
                                  Words(body, p[1]), CountNow(body, k),
                                  ElementType()))));
              });
          block.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
        });
  }

  // LRM 21.5.3: each entry of an associative memory handed to a memory task's
  // dump in the array's index order, then the dump written.
  auto StoreWords() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kStoreWords),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::TypeId address = Address(support::Mutability::kMutable);
          const auto array = [&](mir::Builder at) { return Read(at, p[0]); };
          TellWords(
              block, p[1], support::BuiltinFn::kMemoryWordsPlanKeyed,
              AddressEnds(block));
          ForEachEntry(
              code, block, array, [&](mir::Builder body, mir::LocalId entry) {
                TellWords(
                    body, p[1], support::BuiltinFn::kMemoryWordsPutKeyed,
                    {BuildToInt64Call(
                         Unit(), body,
                         body.AsValue(
                             Unit().types,
                             IndexOf(
                                 body, array(body),
                                 body.ReadLocal(entry, address)))),
                     body.AsValue(
                         Unit().types, ElementOf(
                                           body, body.ReadLocal(entry, address),
                                           support::Mutability::kReadOnly))});
              });
          TellWords(block, p[1], support::BuiltinFn::kMemoryWordsCommit, {});
          block.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
        });
  }

  // LRM 18.4: an associative array of this type, named by the reference the
  // first parameter holds, walked for a call of `randomize()` whose problem the
  // second holds: the array named to the problem as one whose size stays as it
  // is, since neither its size nor its indices are random, then each entry in
  // the array's order entered by where its index lies, its index type and the
  // kind that orders it, its element named by a reference formed from the
  // array's as a write through it would form one, walked as its own type is,
  // and left. The array is only read here; what the call chooses is written
  // later through the references the problem keeps.
  auto WalkRandom() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kWalkRandom),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::TypeId problem_type = Unit().builtins.constraint_problem;
          const mir::TypeId reference_type = mir::VariableReferenceTo(
              Unit().types, support::LibraryDecl::kVariableReference,
              WholeType(), support::Mutability::kMutable);
          const mir::TypeId address = Address(support::Mutability::kMutable);
          const auto problem = [&](mir::Builder at) {
            return at.ReadLocal(p[1], problem_type);
          };
          const auto reference = [&](mir::Builder at) {
            return at.ReadLocal(p[0], reference_type);
          };
          const auto array = [&](mir::Builder at) {
            return at.Add(
                at.WrapperContents(Unit().types, reference(at), WholeType()));
          };
          const auto tell = [&](mir::Builder at, support::BuiltinFn fn,
                                std::vector<mir::ExprId> operands) {
            operands.insert(operands.begin(), problem(at));
            Statement(
                at, at.Add(
                        mir::MakeBuiltinCall(
                            Unit(), at.Body(), fn, std::nullopt,
                            std::move(operands), Unit().builtins.void_type)));
          };
          tell(block, support::BuiltinFn::kRandomWalkArray, {reference(block)});
          ForEachEntry(
              code, block, array, [&](mir::Builder body, mir::LocalId entry) {
                const RandomWalkCall enter = RandomWalkEnterEntry(
                    Unit(), body, WholeType(),
                    CoreAddress(
                        body, support::BuiltinFn::kAssociativeArrayIndexOf,
                        array(body), {body.ReadLocal(entry, address)}));
                tell(body, enter.entry, enter.operands);
                AppendRandomWalkStep(
                    Unit(), body, ElementType(),
                    [&] {
                      return LentStep(
                          Unit(), body,
                          LendableStep{
                              .to =
                                  StepToAssocElement{
                                      .key = AsIndexExpression(
                                          Unit(), body,
                                          IndexOf(
                                              body, array(body),
                                              body.ReadLocal(entry, address)),
                                          index_)},
                              .part_type = ElementType()},
                          reference(body));
                    },
                    [&] { return problem(body); });
                tell(body, support::BuiltinFn::kRandomWalkLeave, {});
              });
          block.AppendStmt(mir::ReturnStmt{.value = std::nullopt});
        });
  }

  // LRM 7.8.7: where the element the index names lies, to write it, made where
  // it names none, and storage no read reaches where it holds x or z.
  auto ElementWrite() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kAssocElementMut),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::TypeId found_type =
              mir::FoundElementType(Unit(), ElementType());
          const mir::TypeId pointer =
              ElementPointer(support::Mutability::kMutable);
          const mir::LocalId found = Declared(
              code, block, found_type,
              Own(block, support::ElementAccessItem::kElementPlace,
                  Written(block, p[0]), {IndexExpressionAt(block, p[1])},
                  found_type));
          const auto element = [&](mir::Builder at) {
            return at.Read(at.Add(
                mir::MakeFieldAccessExpr(
                    at.LocalPlace(found, found_type),
                    mir::ComponentFieldTarget{
                        .position = base::ComponentIndex{0}},
                    pointer)));
          };
          block.AppendStmt(
              mir::ReturnStmt{
                  .value = Chosen(
                      block, IsNull(block, element(block)),
                      block.Add(
                          mir::MakeBuiltinCall(
                              Unit(), block.Body(),
                              support::BuiltinFn::kDiscardedWrite, std::nullopt,
                              std::nullopt, {ElementType()}, {}, pointer)),
                      element(block), pointer)});
        });
  }

  // LRM 7.9.2: every entry removed, and the one the index names; an index
  // naming none removes nothing and says nothing.
  auto Delete() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kDelete),
        [&](mir::CallableCode&, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          CoreStatement(
              block, support::BuiltinFn::kAssociativeArrayClear,
              Written(block, p[0]), {});
        });
  }
  auto DeleteIndex() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kAssocDeleteIndex),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::TypeId address = Address(support::Mutability::kMutable);
          const std::optional<mir::ExprId> names =
              Names(block, IndexExpressionAt(block, p[1]));
          mir::Block named;
          mir::Builder named_builder = block.Into(named);
          const auto array = [&](mir::Builder at) { return Written(at, p[0]); };
          const mir::LocalId found = Found(
              code, named_builder, array,
              CastToIndex(code, named_builder, p[1]));
          mir::Block removed;
          mir::Builder removed_builder = named_builder.Into(removed);
          CoreStatement(
              removed_builder, support::BuiltinFn::kAssociativeArrayRemove,
              array(removed_builder),
              {removed_builder.ReadLocal(found, address)});
          named_builder.AppendIfThen(
              IsSome(named_builder, named_builder.ReadLocal(found, address)),
              std::move(removed));
          if (names.has_value()) {
            block.AppendIfThen(
                ReduceToCondition(Unit(), block, *names), std::move(named));
            return;
          }
          block.AppendStmt(
              mir::BlockStmt{.scope = block.AddScope(std::move(named))});
        });
  }

  // LRM 7.9.4, 7.9.5: where the least or the greatest index the array holds
  // lies, none where it holds none.
  auto Edge(support::BuiltinFn method, support::BuiltinFn edge)
      -> mir::CallableCode {
    return Defined(
        Declaration(method), [&, edge](
                                 mir::CallableCode& code, mir::Builder block,
                                 const std::vector<mir::LocalId>& p) {
          const mir::LocalId entry = Declared(
              code, block, Address(support::Mutability::kMutable),
              CoreAddress(block, edge, Read(block, p[0]), {}));
          block.AppendStmt(
              mir::ReturnStmt{.value = IndexAnswered(block, p[0], entry)});
        });
  }

  // LRM 7.9.6, 7.9.7: where the least index after the one the parameter
  // `index` refers to lies, or the greatest before it, none where there is
  // none: found by the core where it orders the index, and otherwise as the
  // entry made after or before the one the index names, an index naming none
  // having no place in that order.
  auto Neighbour(
      support::BuiltinFn method, support::BuiltinFn by_order,
      support::BuiltinFn by_entry) -> mir::CallableCode {
    return Defined(
        Declaration(method), [&, by_order, by_entry](
                                 mir::CallableCode& code, mir::Builder block,
                                 const std::vector<mir::LocalId>& p) {
          const mir::TypeId address = Address(support::Mutability::kMutable);
          const auto array = [&](mir::Builder at) { return Read(at, p[0]); };
          if (kind_ != value::IndexKind::kOther) {
            const mir::LocalId entry = Declared(
                code, block, address,
                CoreAddress(
                    block, by_order, array(block),
                    {AddressOfIndex(block, IndexAt(block, p[1]))}));
            block.AppendStmt(
                mir::ReturnStmt{.value = IndexAnswered(block, p[0], entry)});
            return;
          }
          const mir::LocalId found = Found(
              code, block, array,
              [&](mir::Builder at) { return IndexAt(at, p[1]); });
          ReturnWhere(
              block, IsNull(block, block.ReadLocal(found, address)),
              [&](mir::Builder at) {
                return NoAddress(
                    at, IndexPointer(support::Mutability::kReadOnly));
              });
          const mir::LocalId entry = Declared(
              code, block, address,
              CoreAddress(
                  block, by_entry, array(block),
                  {block.ReadLocal(found, address)}));
          block.AppendStmt(
              mir::ReturnStmt{.value = IndexAnswered(block, p[0], entry)});
        });
  }

  // Where the index of the entry whose element lies where the local `entry`
  // says lies, or none where it says none, in the array the parameter `array`
  // refers to.
  auto IndexAnswered(mir::Builder block, mir::LocalId array, mir::LocalId entry)
      -> mir::ExprId {
    const mir::TypeId address = Address(support::Mutability::kMutable);
    const mir::TypeId pointer = IndexPointer(support::Mutability::kReadOnly);
    return Chosen(
        block, IsNull(block, block.ReadLocal(entry, address)),
        NoAddress(block, pointer),
        CastTo(
            block,
            CoreAddress(
                block, support::BuiltinFn::kAssociativeArrayIndexOf,
                Read(block, array), {block.ReadLocal(entry, address)}),
            pointer),
        pointer);
  }

  // LRM 7.9.11: where the value a `default:` clause gave the array lies, none
  // where none did; and that value set to a copy of another.
  auto StatedDefault() -> mir::CallableCode {
    return Body(
        support::BuiltinFn::kAssocStatedDefault,
        [&](mir::Builder block, const std::vector<mir::LocalId>& p) {
          return StatedDefaultAt(block, Read(block, p[0]));
        });
  }
  auto SetStatedDefault() -> mir::CallableCode {
    return Defined(
        Declaration(support::BuiltinFn::kAssocSetStatedDefault),
        [&](mir::CallableCode&, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          SetDefaultTo(
              block, [&](mir::Builder at) { return Written(at, p[0]); },
              Referent(block, p[1], ElementType()));
        });
  }

  // A value taken whole is one position, so taking any of it takes all of it.
  auto TakePositions() -> mir::CallableCode {
    return Body(
        support::PositionsItem::kTakePositions,
        [&](mir::Builder block, const std::vector<mir::LocalId>& p) {
          return block.AsValue(Unit().types, Read(block, p[1]));
        });
  }

  // For each entry of the array the first parameter refers to, in order, the
  // element of the entry the second's index names, where the two hold as many
  // entries: `pair(body, element, other)` builds whether the pair holds,
  // `other` where the second array's element lies, or no address where it
  // holds none, and `answer(at, holds)` what the whole answers.
  template <typename Pair, typename Answer>
  void EveryPairHolds(
      mir::CallableCode& code, mir::Builder block,
      const std::vector<mir::LocalId>& p, Pair pair, Answer answer) {
    const mir::TypeId address = Address(support::Mutability::kMutable);
    ReturnWhere(
        block,
        mir::BuildMachineIntComparison(
            Unit(), block, mir::BinaryOp::kInequality,
            CountOf(block, Read(block, p[0])),
            CountOf(block, Read(block, p[1]))),
        [&](mir::Builder at) { return answer(at, false); });
    ForEachEntry(
        code, block, [&](mir::Builder at) { return Read(at, p[0]); },
        [&](mir::Builder body, mir::LocalId entry) {
          const mir::LocalId other = Found(
              code, body, [&](mir::Builder at) { return Read(at, p[1]); },
              [&](mir::Builder at) {
                return IndexOf(
                    at, Read(at, p[0]), at.ReadLocal(entry, address));
              });
          ReturnWhere(
              body, IsNull(body, body.ReadLocal(other, address)),
              [&](mir::Builder at) { return answer(at, false); });
          ReturnWhere(
              body,
              BuildConditionNot(
                  Unit(), body,
                  pair(
                      body,
                      ElementOf(
                          body, body.ReadLocal(entry, address),
                          support::Mutability::kReadOnly),
                      ElementOf(
                          body, body.ReadLocal(other, address),
                          support::Mutability::kReadOnly))),
              [&](mir::Builder at) { return answer(at, false); });
        });
    block.AppendStmt(mir::ReturnStmt{.value = answer(block, true)});
  }
  // How many entries the array the place `array` names holds, as a machine
  // count.
  auto CountOf(mir::Builder block, mir::ExprId array) -> mir::ExprId {
    return CastTo(
        block,
        block.Read(
            mir::LibraryRecordMemberPlace(
                Unit(), block, array, &value::AssociativeArrayCore::count)),
        Unit().builtins.machine_int64);
  }

  // LRM 11.4.5: equal where both hold one set of indices and every pair of
  // elements is equal, unknown where no pair is unequal and some pair is
  // unknown.
  auto Equality() -> mir::CallableCode {
    const mir::TypeId answer = EqualityAnswer();
    const mir::TypeId boolean = Unit().builtins.machine_bool;
    // An element that holds no x or z compares known, so the answer is too.
    if (!mir::IsFourState(Unit().types.Get(answer).Integral().state_kind)) {
      return Defined(
          Declaration(support::EqualityItem::kEqual),
          [&](mir::CallableCode& code, mir::Builder block,
              const std::vector<mir::LocalId>& p) {
            EveryPairHolds(
                code, block, p,
                [&](mir::Builder pair, mir::ExprId lhs, mir::ExprId rhs) {
                  return ReduceToCondition(
                      Unit(), pair, PartEqual(pair, lhs, rhs, ElementType()));
                },
                [&](mir::Builder at, bool holds) {
                  return KnownBit(at, answer, holds);
                });
          });
    }
    return Defined(
        Declaration(support::EqualityItem::kEqual),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::LocalId unknown = DeclaredFlag(code, block);
          EveryPairHolds(
              code, block, p,
              [&](mir::Builder pair, mir::ExprId lhs, mir::ExprId rhs) {
                const mir::LocalId equal = Declared(
                    code, pair, answer,
                    PartEqual(pair, lhs, rhs, ElementType()));
                Statement(
                    pair,
                    pair.Add(
                        mir::MakeAssignExpr(
                            Unit().builtins, pair.LocalPlace(unknown, boolean),
                            pair.Add(
                                mir::MakeBinary(
                                    Unit(), pair.Body(),
                                    mir::BinaryOp::kBitwiseOr,
                                    pair.ReadLocal(unknown, boolean),
                                    BuildValueOperation(
                                        Unit(), pair,
                                        support::UnknownItem::kHasUnknown,
                                        pair.ReadLocal(equal, answer), {},
                                        boolean),
                                    boolean)))));
                return BuildConditionNot(
                    Unit(), pair,
                    ReduceToCondition(
                        Unit(), pair,
                        pair.Add(
                            mir::MakeUnary(
                                Unit(), pair.Body(), mir::UnaryOp::kLogicalNot,
                                pair.ReadLocal(equal, answer), answer))));
              },
              [&](mir::Builder at, bool holds) -> mir::ExprId {
                if (!holds) {
                  return KnownBit(at, answer, false);
                }
                return Chosen(
                    at, at.ReadLocal(unknown, boolean),
                    mir::BuildIntegralLiteral(
                        Unit(), at, answer,
                        mir::IntegralConstant{
                            .value_words = {1U}, .state_words = {1U}}),
                    KnownBit(at, answer, true), answer);
              });
        });
  }

  // LRM 11.4.5 `===`, which is never unknown.
  auto CaseEqual() -> mir::CallableCode {
    return Defined(
        Declaration(support::EqualityItem::kCaseEqual),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          EveryPairHolds(
              code, block, p,
              [&](mir::Builder pair, mir::ExprId lhs, mir::ExprId rhs) {
                return ReduceToCondition(
                    Unit(), pair, BuildCaseEquality(Unit(), pair, lhs, rhs));
              },
              [&](mir::Builder at, bool holds) {
                return mir::BuildBit1Literal(Unit(), at, holds);
              });
        });
  }

  // LRM 9.4.2: whether a write over the array changed nothing: the value an
  // index naming no entry reads is the array's, so it is compared too.
  auto BitIdentical() -> mir::CallableCode {
    return Defined(
        Declaration(support::ChangeTestItem::kBitIdentical),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const auto absent = [&](mir::Builder at, mir::LocalId array) {
            return at.Deref(
                Unit().types, Absent(code, at, Read(at, array)), ElementType());
          };
          ReturnWhere(
              block,
              BuildConditionNot(
                  Unit(), block,
                  BuildBitIdentity(
                      Unit(), block, absent(block, p[0]), absent(block, p[1]))),
              [&](mir::Builder at) {
                return BuildMachineBool(Unit(), at, false);
              });
          EveryPairHolds(
              code, block, p,
              [&](mir::Builder pair, mir::ExprId lhs, mir::ExprId rhs) {
                return BuildBitIdentity(Unit(), pair, lhs, rhs);
              },
              [&](mir::Builder at, bool holds) {
                return BuildMachineBool(Unit(), at, holds);
              });
        });
  }

  // LRM 20.9: whether any element holds an x or a z, settled by the first that
  // does; an index never does, since a write through one holding either is
  // ignored (LRM 7.8.6).
  auto HasUnknown() -> mir::CallableCode {
    const mir::TypeId boolean = Unit().builtins.machine_bool;
    return Defined(
        Declaration(support::UnknownItem::kHasUnknown),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          ForEachEntry(
              code, block, [&](mir::Builder at) { return Read(at, p[0]); },
              [&](mir::Builder body, mir::LocalId entry) {
                ReturnWhere(
                    body,
                    BuildValueOperation(
                        Unit(), body, support::UnknownItem::kHasUnknown,
                        ElementOf(
                            body,
                            body.ReadLocal(
                                entry, Address(support::Mutability::kMutable)),
                            support::Mutability::kReadOnly),
                        {}, boolean),
                    [&](mir::Builder at) {
                      return BuildMachineBool(Unit(), at, true);
                    });
              });
          block.AppendStmt(
              mir::ReturnStmt{.value = BuildMachineBool(Unit(), block, false)});
        });
  }

  // What `combine(body, kept, each)` makes of every element's `each(body,
  // element)`, in the array's order, kept in an `int` starting at 0.
  template <typename Each>
  auto Summed(
      mir::CallableCode& code, mir::Builder block, mir::LocalId array,
      Each each) -> mir::ExprId {
    const mir::TypeId count = Unit().builtins.int_type;
    const mir::LocalId kept =
        Declared(code, block, count, mir::BuildIntLiteral(Unit(), block, 0));
    ForEachEntry(
        code, block, [&](mir::Builder at) { return Read(at, array); },
        [&](mir::Builder body, mir::LocalId entry) {
          const mir::ExprId element = ElementOf(
              body,
              body.ReadLocal(entry, Address(support::Mutability::kMutable)),
              support::Mutability::kReadOnly);
          Statement(
              body, body.Add(
                        mir::MakeAssignExpr(
                            Unit().builtins, body.LocalPlace(kept, count),
                            body.Add(
                                mir::MakeBinary(
                                    Unit(), body.Body(), mir::BinaryOp::kAdd,
                                    body.ReadLocal(kept, count),
                                    each(body, element), count)))));
        });
    return block.ReadLocal(kept, count);
  }

  // LRM 20.6.2 `$bits`: the bits every element holds, laid end to end, an
  // index being no part of the stream (LRM 11.4.14.1).
  auto BitWidth() -> mir::CallableCode {
    return Defined(
        Declaration(support::StreamItem::kBitstreamWidth),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          block.AppendStmt(
              mir::ReturnStmt{
                  .value = Summed(
                      code, block, p[0],
                      [&](mir::Builder body, mir::ExprId element) {
                        return BuildBitWidth(Unit(), body, element);
                      })});
        });
  }

  // LRM 20.9 `$countbits`: the bits of each element that hold one of the
  // control set's values.
  auto CountBits() -> mir::CallableCode {
    const mir::TypeId control = mir::BitCountControlType(Unit().types);
    return Defined(
        Declaration(support::StreamItem::kCountBits),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          block.AppendStmt(
              mir::ReturnStmt{
                  .value = Summed(
                      code, block, p[0],
                      [&](mir::Builder body, mir::ExprId element) {
                        return BuildBitCount(
                            Unit(), body, element,
                            Referent(body, p[1], control));
                      })});
        });
  }

  // LRM 11.4.14.1: the elements' streams laid end to end into a run of bits,
  // the least index's most significant. The run is as wide as the array's
  // stream before any element is written, so each element's bits are written
  // where they lie.
  auto ToBitVec() -> mir::CallableCode {
    const mir::TypeId run = Unit().builtins.bit_vec;
    const mir::TypeId machine = Unit().builtins.machine_int64;
    return Defined(
        Declaration(support::StreamItem::kToBitVec),
        [&](mir::CallableCode& code, mir::Builder block,
            const std::vector<mir::LocalId>& p) {
          const mir::LocalId bits = Declared(
              code, block, run,
              BuildRunOfZeros(
                  Unit(), block,
                  BuildToInt64Call(
                      Unit(), block,
                      BuildBitWidth(Unit(), block, Read(block, p[0])))));
          const mir::LocalId at = Declared(
              code, block, machine,
              mir::BuildMachineIntLiteral(Unit(), block, 0));
          ForEachEntry(
              code, block, [&](mir::Builder in) { return Read(in, p[0]); },
              [&](mir::Builder body, mir::LocalId entry) {
                auto element = BuildToBitstream(
                    Unit(), body,
                    ElementOf(
                        body,
                        body.ReadLocal(
                            entry, Address(support::Mutability::kMutable)),
                        support::Mutability::kReadOnly),
                    {});
                if (!element) {
                  throw InternalError(
                      "hir_to_mir: an element of an associative array holding "
                      "a stream has none -- please report this as a bug");
                }
                const mir::LocalId part = Declared(
                    code, body, run,
                    BuildRunOf(
                        Unit(), body, body.AsValue(Unit().types, *element)));
                InsertIntoRun(
                    Unit(), body, bits, body.ReadLocal(at, machine),
                    body.ReadLocal(part, run));
                Statement(
                    body, body.Add(
                              mir::MakeAssignExpr(
                                  Unit().builtins, body.LocalPlace(at, machine),
                                  mir::BuildMachineIntBinary(
                                      Unit(), body, mir::BinaryOp::kAdd,
                                      body.ReadLocal(at, machine),
                                      BuildRunLength(
                                          Unit(), body,
                                          body.ReadLocal(part, run))))));
              });
          block.AppendStmt(
              mir::ReturnStmt{.value = block.ReadLocal(bits, run)});
        });
  }

  mir::TypeId index_;
  // The type an access is handed an index at.
  mir::TypeId index_expression_;
  value::IndexKind kind_;
};

// The bodies an associative array is called by, each row naming the operation
// it builds: its own methods, the LRM 7.12 methods every kind of array has,
// and the items of its language traits.
struct AssociativeOperationBodies {
  using OperationBody = AssociativeBodies::OperationBody;

  // Its own methods.
  static constexpr auto kOwnMethodBodies = std::to_array<OperationBody>({
      {.name = support::BuiltinFn::kSize,
       .build = [](AssociativeBodies& b,
                   const mir::TypeOperationTarget&) { return b.Size(); }},
      {.name = support::BuiltinFn::kExists,
       .build = [](AssociativeBodies& b,
                   const mir::TypeOperationTarget&) { return b.Exists(); }},
      {.name = support::BuiltinFn::kAssocElement,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.ElementRead();
           }},
      {.name = support::BuiltinFn::kAssocElementMut,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.ElementWrite();
           }},
      {.name = support::BuiltinFn::kDelete,
       .build = [](AssociativeBodies& b,
                   const mir::TypeOperationTarget&) { return b.Delete(); }},
      {.name = support::BuiltinFn::kAssocDeleteIndex,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.DeleteIndex();
           }},
      {.name = support::BuiltinFn::kAssocFirst,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.Edge(
                 support::BuiltinFn::kAssocFirst,
                 support::BuiltinFn::kAssociativeArrayFirst);
           }},
      {.name = support::BuiltinFn::kAssocLast,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.Edge(
                 support::BuiltinFn::kAssocLast,
                 support::BuiltinFn::kAssociativeArrayLast);
           }},
      {.name = support::BuiltinFn::kAssocNext,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.Neighbour(
                 support::BuiltinFn::kAssocNext,
                 support::BuiltinFn::kAssociativeArrayAfter,
                 support::BuiltinFn::kAssociativeArrayNext);
           }},
      {.name = support::BuiltinFn::kAssocPrev,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.Neighbour(
                 support::BuiltinFn::kAssocPrev,
                 support::BuiltinFn::kAssociativeArrayBefore,
                 support::BuiltinFn::kAssociativeArrayPrevious);
           }},
      {.name = support::BuiltinFn::kAssocStatedDefault,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.StatedDefault();
           }},
      {.name = support::BuiltinFn::kAssocSetStatedDefault,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.SetStatedDefault();
           }},
      {.name = support::BuiltinFn::kCopyWithBounds,
       .build =
           [](AssociativeBodies& b, const mir::TypeOperationTarget&) {
             return b.CopyWithBounds();
           }},
  });

  // A memory's (LRM 21.4.1), and a random variable's (LRM 18.4).
  static constexpr auto kLanguageTraitBodies = std::to_array<OperationBody>({
      {.name = support::BuiltinFn::kLoadWords,
       .build = [](AssociativeBodies& b,
                   const mir::TypeOperationTarget&) { return b.LoadWords(); }},
      {.name = support::BuiltinFn::kStoreWords,
       .build = [](AssociativeBodies& b,
                   const mir::TypeOperationTarget&) { return b.StoreWords(); }},
      {.name = support::BuiltinFn::kWalkRandom,
       .build = [](AssociativeBodies& b,
                   const mir::TypeOperationTarget&) { return b.WalkRandom(); }},
  });

  static constexpr auto kOperationBodies = Concatenated(
      kOwnMethodBodies, AssociativeBodies::ArrayMethodRows(),
      kLanguageTraitBodies);
};

// The table builds exactly the operations MIR declares an associative array is
// called by.
static_assert(mir::NamesTheSameOperations(
    mir::kAssociativeArrayOperations,
    AssociativeOperationBodies::kOperationBodies));

auto AssociativeBodies::OperationBodyOf(support::BuiltinFn name)
    -> const OperationBody& {
  for (const OperationBody& row :
       AssociativeOperationBodies::kOperationBodies) {
    if (row.name == name) {
      return row;
    }
  }
  NoBodyBuilt();
}

}  // namespace

auto BuildAssociativeOperationBody(
    const mir::CompilationUnit& unit, const mir::TypeOperationTarget& source)
    -> mir::CallableCode {
  const mir::Type& type = unit.types.Get(source.type);
  const std::optional<mir::TypeId> element = type.ContainerElementType();
  const std::optional<mir::TypeId> index = type.IndexType();
  if (!element.has_value() || !index.has_value()) {
    throw InternalError(
        "hir_to_mir: an associative array's operation is asked of a type that "
        "is no associative array -- please report this as a bug");
  }
  return AssociativeBodies(unit, source.type, *element, *index).Build(source);
}

auto RandomWalkEnterEntry(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId array,
    mir::ExprId index) -> RandomWalkCall {
  const std::optional<mir::TypeId> index_type =
      unit.types.Get(array).IndexType();
  if (!index_type.has_value()) {
    throw InternalError(
        "hir_to_mir: an entry is entered of a type that is no associative "
        "array -- please report this as a bug");
  }
  return RandomWalkCall{
      .entry = support::BuiltinFn::kRandomWalkEnterEntry,
      .operands = {
          index, TypeRecordOf(unit, block, *index_type),
          mir::BuildMachineIntLiteral(
              unit, block,
              static_cast<std::int64_t>(IndexKindOf(unit, *index_type)))}};
}

}  // namespace lyra::lowering::hir_to_mir
