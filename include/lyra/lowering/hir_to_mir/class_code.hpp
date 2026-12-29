#pragma once

#include <optional>
#include <span>
#include <string>

#include "lyra/base/arena.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/declared_method.hpp"
#include "lyra/hir/method_id.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/class_shape.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/library_callback.hpp"

namespace lyra::lowering::hir_to_mir {

// A prototype taking `params`, in order, and answering `result`, entered on no
// object of its own: what the code of one operation of a class takes, the
// object the operation runs on among the rest.
[[nodiscard]] auto OperationPrototype(
    std::span<const mir::TypeId> params, mir::TypeId result)
    -> mir::CallableCode;

// What the code of each operation of the class `cls` takes and answers, read
// off the class's declaration alone, so it is the same to every body of the
// unit and to a unit that only reaches the class. One run on an object takes it
// as its receiver. The construction (LRM 8.7) takes the object and its formals;
// a method, or the form a waited evaluation calls of a function (LRM 9.4.2),
// what its prototype states after its object, or for a static one (LRM 8.10)
// after the run-time class, where its class is a type of instances; what
// `randomize()` asks of the class (LRM 18.6), the object and, where constraints
// are stated to it, the problem; and a shallow copy of an object (LRM 8.12),
// the object, where the handle to the copy goes and where the copy was
// written.
[[nodiscard]] auto ClassConstructorPrototype(
    UnitLowerer& unit_lowerer, hir::ClassId cls) -> mir::CallableCode;
[[nodiscard]] auto ClassMethodPrototype(
    UnitLowerer& unit_lowerer, hir::ClassId cls, hir::MethodId method)
    -> mir::CallableCode;
[[nodiscard]] auto ClassHookPrototype(
    UnitLowerer& unit_lowerer, hir::ClassId cls,
    support::LibraryCallback callback) -> mir::CallableCode;
// What completes a run-time class of a class of instances, and what gives its
// static properties their declared values (LRM 6.22, 10.5): each handed the
// run-time class and run on no object.
[[nodiscard]] auto RunTimeClassOperationPrototype(
    const mir::CompilationUnit& unit) -> mir::CallableCode;
// What answers, of an object reached as `self_pointer_type`, the run-time
// class it was made of (LRM 6.22, 8.25); and what records, in a new object of
// a covergroup's class, the instance it belongs to, of the type `instance`,
// handed the object and that (LRM 19.3).
[[nodiscard]] auto ClassRunTimeClassPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type)
    -> mir::CallableCode;
[[nodiscard]] auto ClassDeclaringInstanceRecorderPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type,
    mir::TypeId instance) -> mir::CallableCode;
// What assigns to an object reached as `self_pointer_type` what each property
// holds in another reached alike (LRM 8.12), handed the one assigned to and
// then the one copied.
[[nodiscard]] auto ClassCopyAssignmentPrototype(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type)
    -> mir::CallableCode;

// The body answering, of an object whose class a pointer of
// `self_pointer_type` reaches, the run-time class it was made of, read off the
// member `member` it is recorded in. It reads only the layout, so it is stated
// whole from the declaration wherever the class's code is.
[[nodiscard]] auto RunTimeClassBody(
    const mir::CompilationUnit& unit, mir::TypeId self_pointer_type,
    const mir::ClassFieldTarget& member) -> mir::CallableCode;

// The body answering what a property declared at `type` begins with, held to
// the bounds the declaration states. It reads nothing of the object, which is
// being created as it runs, and is stated whole from the declaration too.
[[nodiscard]] auto PropertyInitializerBody(
    const UnitLowerer& unit_lowerer, hir::TypeId type) -> mir::CallableCode;

// The class each run-time class of the class of instances `cls` holds its
// static properties in an object of, or of a class extending it (LRM 8.25): a
// cell for each, at the property's position, named by the class's path and a
// step saying the compiler made it. `defining_unit` is the unit defining it,
// none where it is this one.
[[nodiscard]] auto StaticsClassFromDeclaration(
    const UnitLowerer& unit_lowerer, hir::ClassId cls,
    std::optional<std::string> defining_unit) -> mir::Class;

// Defines that class for `cls`, a class this unit declares, with the
// construction that makes an object of it holding every cell as its type
// starts, unless another lowering of `cls` defined it already (LRM 27.3).
void DefineStaticsClass(UnitLowerer& unit_lowerer, hir::ClassId cls);

// Defines `id` as the class each run-time class of `cls`, a class of instances
// a namespace this unit compiles declares, makes the object holding its static
// properties as: that class extended by `kept`, the cells the bodies of `cls`
// keep for themselves -- what a `disable` or an assertion control acts on
// (LRM 9.6.2, 20.11) -- which only the unit compiling those bodies knows of.
void DefineOwnStaticsClass(
    UnitLowerer& unit_lowerer, hir::ClassId cls, mir::ClassId id,
    base::Arena<mir::FieldDecl, mir::FieldId> kept);

// The method a scope's published class introduces for an operation whose code
// takes and answers what `operation` does, entered on an object reached as
// `self`: the object of the scope, then everything the operation takes.
[[nodiscard]] auto SlotPrototype(
    const mir::CallableCode& operation, mir::TypeId self) -> mir::CallableCode;

// A method's form, as its dispatch states it: a static method (LRM 8.10)
// belongs to the class and runs on no object, and every other runs on the
// object it was called through.
auto CallableFormOf(const hir::MethodDispatch& dispatch) -> CallableForm;

// The operation `operation_of`, a callable of a class, as the class states it:
// taking what the operation does, it reads the run-time class the operation
// runs for -- the one a body of the form `form` is handed where it runs on no
// object (LRM 8.10), and otherwise the one at the class's super depth in the
// one the object recorded where `recorded` says, absent for an interface class,
// which has no object (LRM 8.26) -- and enters the code the body of the first
// instance it is applied to compiled, through the method `published`, the
// class published of the scope declaring the class, introduced for it. The
// class of a covergroup a scope declares (LRM 19.3) records the instance itself
// where `instance` says, and its operation enters that instance's code. The
// record of what an entry a call can name accesses is defined here, since it
// reads the code it enters through the place the entry reaches the instance
// by, which only the entry built here holds.
[[nodiscard]] auto EntryOf(
    UnitLowerer& unit_lowerer,
    const std::optional<RunTimeClassThroughMember>& recorded,
    mir::CallableId operation_of, CallableForm form, mir::ClassId published)
    -> mir::CallableCode;
[[nodiscard]] auto EntryOf(
    UnitLowerer& unit_lowerer, const DeclaringInstance& instance,
    mir::CallableId operation_of, CallableForm form, mir::ClassId published)
    -> mir::CallableCode;

// The class `cls` a design element's unit declares, as every body naming it
// states it: its layout, what it answers of the interface classes it
// implements, and for each of its operations an entry into the code of the
// body of the first instance its run-time class is applied to (LRM 6.22,
// 8.25), all read off its declaration and nothing off any code, so a body
// whose construction did not build the scope declaring it (LRM 27.5) states it
// alike.
[[nodiscard]] auto StateClassFromDeclaration(
    UnitLowerer& unit_lowerer, hir::ClassId cls) -> mir::Class;

// Defines the class `id`, `cls`, with what its body compiled for it, unless
// another lowering of the class defined it already (LRM 27.3): each callable
// the class took and its constructor.
void DefineCompiledClass(
    UnitLowerer& unit_lowerer, mir::ClassId id, mir::Class cls,
    CompiledClassCode compiled);

// Moves the code a body compiled for each operation of the class `id`, which
// a structural scope declares (LRM 6.22), out of `compiled` and into the body
// class `declaring_frame` stands in, whose published class is `published`: each
// becomes that body class's answer to the method `published` introduced for
// it, with the instance as its object and what the operation took after it.
// Which body's code runs is then the instance's (LRM 8.25).
void MoveCodeIntoBody(
    UnitLowerer& unit_lowerer, mir::ClassId id, CompiledClassCode compiled,
    const WalkFrame& declaring_frame, mir::ClassId published);

}  // namespace lyra::lowering::hir_to_mir
