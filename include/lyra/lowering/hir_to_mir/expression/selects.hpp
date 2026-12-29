#pragma once

// LRM 11.5 select expressions: element-, range-, and member-select.
// LRM 7.2.1: a packed struct / union field access lowers as a slice over
// the aggregate's bit plane -- MIR carries no struct-specific node.

#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// The step `receiver[idx]` takes (LRM 7.4.5 / 7.5 / 7.8 / 7.10 / 11.5.1), with
// `idx` an index of the range `receiver_type` states. A packed value is
// reached by the bits one element of its outermost dimension occupies, an
// associative array by the key itself, and every other array by the element's
// position. Every site that reaches an element states the step
// the same way, whether the source wrote a select or an assignment pattern
// named the element by key, so what a container needs is answered from its
// type in one place.
[[nodiscard]] auto ElementStep(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId receiver_type,
    mir::ExprId idx_id, mir::TypeId part_type) -> DescentStep;

// The expression an access of an associative array evaluates for `index`,
// naming one of its entries where `frame` stands: `index` without the cast to a
// 2-state index type the language puts on one that can hold x or z, since that
// cast makes either a 0 and an index holding one names no entry (LRM 7.8.4). A
// cast the source writes is part of the index, and an index the frame holds a
// value for is that value.
[[nodiscard]] auto IndexAsWritten(
    const ExprLowerer& lowerer, const WalkFrame& frame, hir::ExprId index)
    -> hir::ExprId;

// The step `sel` takes from its base, landing on a part of `result_type`, with
// what it computes evaluated where `frame` stands and the base left to the
// caller.
[[nodiscard]] auto LowerSelectStep(
    ExprLowerer& lowerer, WalkFrame frame, const hir::ElementSelectExpr& sel,
    mir::TypeId result_type) -> diag::Result<DescentStep>;

[[nodiscard]] auto LowerSelectStep(
    ExprLowerer& lowerer, WalkFrame frame, const hir::RangeSelectExpr& sel,
    mir::TypeId result_type) -> diag::Result<DescentStep>;

// The step one selector of a published path takes in a value of `receiver_type`
// (LRM 23.2.2.2, 25.5.4). A signature carries the indices the declaring unit
// wrote and the members it named, and each resolves against the value it
// descends into as a select written in a body does.
[[nodiscard]] auto PublishedSelectorStep(
    UnitLowerer& unit_lowerer, mir::Builder block,
    const hir::PublishedSelector& selector, hir::TypeId receiver_type)
    -> DescentStep;

// The part one selector of a published path reaches, read from `receiver`, a
// value of `receiver_type`: the place it lies in where it is storage of its
// own, and otherwise its value at the type it is declared with (LRM 7.2.1).
[[nodiscard]] auto ReadPublishedSelector(
    UnitLowerer& unit_lowerer, mir::Builder block,
    const hir::PublishedSelector& selector, hir::TypeId receiver_type,
    mir::ExprId receiver) -> mir::Expr;

// The step `aggregate.member` takes as the source selects it (LRM 7.2, 7.3).
// An unpacked aggregate's member is named by its declaration-order position: a
// structure's is a component, storage of its own, and a union's lies at the
// union's own start, with no identity of its own; a tagged union's is there
// only while the tag names it, which its access checks (LRM 11.9). A packed
// aggregate's member is bits of the one vector the aggregate is.
[[nodiscard]] auto MemberStep(
    UnitLowerer& unit_lowerer, mir::Builder block, const hir::Type& aggregate,
    base::ComponentIndex index, mir::TypeId part_type) -> DescentStep;

// The step to member `index` of the unpacked structure or union `aggregate`
// where whoever takes it has already found the member there: a pattern behind
// its own test of the tag (LRM 12.6), a print reading the member the tag names
// (LRM 21.2.1.1, 21.2.1.6). A tagged union's member is then the component at
// the union's start with nothing to check, as rustc's downcast after a match
// is.
[[nodiscard]] auto TestedMemberStep(
    const UnitLowerer& unit_lowerer, const hir::Type& aggregate,
    base::ComponentIndex index, mir::TypeId part_type) -> DescentStep;

// The types of the members of the unpacked structure or union `aggregate`, in
// declared order, each the type of the part `MemberStep` reaches.
[[nodiscard]] auto MemberTypesOf(
    const UnitLowerer& unit_lowerer, const hir::Type& aggregate)
    -> std::vector<hir::TypeId>;

// The step to the elements a `with` names of an array of `array_type` (LRM
// 11.4.14.4), what it is handed evaluated once however often it is read.
// `frame` is where the range is evaluated, as a select of the array, so a `$`
// in it names a queue's last element.
[[nodiscard]] auto LowerArrayRangeStep(
    ExprLowerer& lowerer, const WalkFrame& frame, hir::TypeId array_type,
    const hir::StreamRange& range) -> diag::Result<StepToArrayRange>;

// The elements `operand`'s `with` names of the array it streams, as a dynamic
// array of them, an element outside the array being the element default (LRM
// 11.4.14.4); the operand streams as that array does. The array and its range
// are evaluated once.
[[nodiscard]] auto LowerArrayRange(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::StreamOperand& operand) -> diag::Result<mir::Expr>;

// `arr[i]` read as a value: the read the element step takes from `base_id`, a
// value of `base_type`.
[[nodiscard]] auto BuildElementAccessCallExpr(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId base_id,
    hir::TypeId base_type, mir::ExprId idx_id, mir::TypeId result_type)
    -> mir::Expr;

// The tag a step into member `index` of `aggregate` needs the union to hold
// (LRM 11.9): none outside a tagged union, nor in a packed one of one member,
// whose tag has no bits (LRM 7.3.2).
[[nodiscard]] auto TagRequiredByMember(
    const UnitLowerer& unit_lowerer, const hir::Type& aggregate,
    base::ComponentIndex index) -> std::optional<mir::TagRequirement>;

// Whether `subject`, a tagged union of type `subject_type`, holds the member at
// `index`, as a machine boolean, its tag compared as `keyword` compares; a
// packed union of one member carries a tag of no bits (LRM 7.3.2) and always
// holds it. A pattern asks it under the keyword of the case statement
// governing it (LRM 12.6), and a print reading the member the tag names (LRM
// 21.2.1.1, 21.2.1.6) asks it exactly.
[[nodiscard]] auto BuildHoldsMember(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId subject,
    hir::TypeId subject_type, base::ComponentIndex index,
    hir::CaseKeyword keyword) -> mir::ExprId;

// The two below read bits of a packed value's vector by position, for a
// consumer that has no source-level select to lower: pattern matching (LRM
// 12.6) destructures a value the source named only as a whole.

// The bits starting at `bit_offset`, as many as `result_type` is wide, as a
// value of that type. Nothing is checked: the caller states which bits it
// wants.
[[nodiscard]] auto BuildPackedBitsRead(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId base,
    std::uint64_t bit_offset, mir::TypeId result_type) -> mir::Expr;

// Member `index` of the aggregate `layout` describes, at `result_type`.
// Nothing is checked: a caller reaching a member of a tagged union this way
// has already tested the tag names it (LRM 11.9, 12.6).
[[nodiscard]] auto BuildPackedMemberRead(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId base,
    const hir::PackedLayout& layout, base::ComponentIndex index,
    mir::TypeId result_type) -> mir::Expr;

auto LowerHirElementSelectExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::ElementSelectExpr& sel,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;
auto LowerHirRangeSelectExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::RangeSelectExpr& sel,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;
auto LowerHirMemberAccessExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::MemberAccessExpr& sel,
    mir::TypeId result_type) -> diag::Result<mir::Expr>;
auto LowerHirClassPropertyAccessExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const hir::ClassPropertyAccessExpr& sel, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

// A select named as a part rather than read: the path its base names, one step
// deeper. Each adds the same step the read of it takes, so what comes back is
// rooted at the cell itself rather than at the storage it stands for, and is
// the one statement of the part every use of it is given. A select taken from
// a queue has what its base computes evaluated where it is reached, once: `$`
// in its index or bounds reads that queue again (LRM 7.10.1).
auto LowerHirElementSelectExprPath(
    ExprLowerer& lowerer, WalkFrame frame, const hir::ElementSelectExpr& sel,
    mir::TypeId result_type) -> diag::Result<AccessPath>;
auto LowerHirRangeSelectExprPath(
    ExprLowerer& lowerer, WalkFrame frame, const hir::RangeSelectExpr& sel,
    mir::TypeId result_type) -> diag::Result<AccessPath>;
// The indices of its array a slice holds, at its left and at its right, as
// machine integers.
struct SliceIndices {
  mir::ExprId left;
  mir::ExprId right;
};

// The memory a task loads or dumps by its indices (LRM 21.3.4.4, 21.4, 21.5):
// the part it is, and, where the source names a slice of a fixed-size or
// dynamic array, the indices of that array the slice holds, which are the
// addresses the task reaches it by. Any other memory is addressed by its
// type's ranges.
struct NamedMemory {
  AccessPath path;
  std::optional<SliceIndices> slice;
};

// A slice of fixed size, taken of a fixed-size or a dynamic array, named as
// such a memory. The slice's type numbers its elements from zero, since its
// range may follow the instance or the run, so the indices are the select's
// own; the index the slice starts at is evaluated once for the part and both
// indices.
auto LowerHirArraySliceWithIndices(
    ExprLowerer& lowerer, WalkFrame frame, const hir::RangeSelectExpr& sel,
    mir::TypeId result_type) -> diag::Result<NamedMemory>;
auto LowerHirMemberAccessExprPath(
    ExprLowerer& lowerer, WalkFrame frame, const hir::MemberAccessExpr& sel,
    mir::TypeId result_type) -> diag::Result<AccessPath>;
// A property of the object `object` reaches, as the target of a write: the
// property's own place, lying in that object, which the write is opened on.
auto PropertyPath(
    ExprLowerer& lowerer, const WalkFrame& frame, mir::ExprId object,
    ObjectIs object_is, const hir::ClassPropertyTarget& target,
    mir::TypeId result_type) -> AccessPath;
auto LowerHirClassPropertyAccessExprPath(
    ExprLowerer& lowerer, WalkFrame frame,
    const hir::ClassPropertyAccessExpr& sel, mir::TypeId result_type)
    -> diag::Result<AccessPath>;

// The value a construct reads through more than once, as evaluated once for it.
struct SelectedBase {
  SettledPath path;
  // Whether the value lies in storage that outlives the block of steps it is
  // evaluated in, rather than in a local of that block or in an object only
  // that block holds a handle to.
  bool outlives_the_steps = false;
};

// `base`, evaluated here, once, because what reads it names it more than once
// (LRM 11.4.1): a queue for the part and for each `$` under a select (LRM
// 7.10.1), an array for each dimension of a `foreach` (LRM 12.7.3).
auto EvaluateSelectedBase(
    ExprLowerer& lowerer, const WalkFrame& at, hir::ExprId base)
    -> diag::Result<SelectedBase>;

// The object a method changes (LRM 6.16, 7.5.3, 7.9, 7.10.2, 7.12.2): the place
// the change lands in, and the place it is written back to once the method has
// run, where there is one.
struct ChangedObject {
  AccessPath changed;
  std::optional<AccessPath> written_back;
};

// The object a method changes that lies at `object`: changed where it lies,
// and where that is a view of storage -- a member of an untagged union, a run
// of elements (LRM 7.3, 7.4.5) -- in a copy read out of it and written back
// there once the method has run, since the method reads what it changes.
[[nodiscard]] auto ChangedAt(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath object)
    -> ChangedObject;

// The object a method changes that lies at `object`, changed in a copy read
// out of it and written back there once the method has run.
[[nodiscard]] auto CopiedChangedObject(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath object)
    -> ChangedObject;

// The storage of `member` of the object `object` points at, as a place a wait
// is told of where one is under way: `object` is whichever instance a virtual
// interface held, of the class `scope_class` records (LRM 25.9).
[[nodiscard]] auto HeldMemberPlace(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId object,
    hir::ScopeClassId scope_class, hir::PublishedMemberId member) -> mir::Expr;

// What `place` holds where it is named to be read: for a capability wrapper the
// storage it stands for, as of the region the frame reads in, unless the place
// keeps no sampled value of its own, and otherwise the place itself.
[[nodiscard]] auto PlaceContents(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::Expr place,
    bool keeps_sampled_value) -> mir::Expr;

// A component of the interface instance a virtual interface holds (LRM 25.9),
// in either context: a member as its own storage, where a read takes the value
// it holds and a write lands in it, the way a member reached through a port is;
// a name a view defines as what it stands for.
auto LowerHirInterfaceMemberAccessExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const hir::InterfaceMemberAccessExpr& sel, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

// An interface instance declared inside the one a virtual interface holds, as
// the value a virtual interface of its own type would hold (LRM 25.9).
auto LowerHirInterfaceInstanceAccessExpr(
    ExprLowerer& lowerer, WalkFrame frame,
    const hir::InterfaceInstanceAccessExpr& sel, mir::TypeId result_type)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
