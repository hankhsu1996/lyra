#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lowering/mir_to_lir/unit_lowerer.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lowering::mir_to_lir {

namespace {

auto TranslateStateKind(mir::IntegralStateKind s) -> lir::IntegralStateKind {
  switch (s) {
    case mir::IntegralStateKind::kTwoState:
      return lir::IntegralStateKind::kTwoState;
    case mir::IntegralStateKind::kFourState:
      return lir::IntegralStateKind::kFourState;
  }
  throw InternalError("TranslateStateKind: unknown IntegralStateKind");
}

auto TranslateSignedness(mir::Signedness s) -> lir::Signedness {
  return s == mir::Signedness::kSigned ? lir::Signedness::kSigned
                                       : lir::Signedness::kUnsigned;
}

auto TranslateMachineIntWidth(mir::MachineIntWidth w) -> lir::MachineIntWidth {
  switch (w) {
    case mir::MachineIntWidth::k8:
      return lir::MachineIntWidth::k8;
    case mir::MachineIntWidth::k16:
      return lir::MachineIntWidth::k16;
    case mir::MachineIntWidth::k32:
      return lir::MachineIntWidth::k32;
    case mir::MachineIntWidth::k64:
      return lir::MachineIntWidth::k64;
    case mir::MachineIntWidth::k128:
      return lir::MachineIntWidth::k128;
  }
  throw InternalError("TranslateMachineIntWidth: unknown MachineIntWidth");
}

auto TranslatePointerOwnership(mir::PointerOwnership o)
    -> lir::PointerOwnership {
  switch (o) {
    case mir::PointerOwnership::kUnique:
      return lir::PointerOwnership::kUnique;
    case mir::PointerOwnership::kShared:
      return lir::PointerOwnership::kShared;
    case mir::PointerOwnership::kBorrowed:
      return lir::PointerOwnership::kBorrowed;
  }
  throw InternalError("TranslatePointerOwnership: unknown PointerOwnership");
}

auto TranslateIntegral(const mir::IntegralType& integral) -> lir::IntegralType {
  return lir::IntegralType{
      .bit_width = integral.bit_width,
      .signedness = TranslateSignedness(integral.signedness),
      .state_kind = TranslateStateKind(integral.state_kind)};
}

}  // namespace

auto UnitLowerer::TranslateType(mir::TypeId id) -> lir::TypeId {
  if (const auto it = type_memo_.find(id); it != type_memo_.end()) {
    return it->second;
  }
  const lir::TypeId lir_id =
      out_.types.Intern(TranslateType(mir_->types.Get(id)));
  type_memo_.emplace(id, lir_id);
  mir_type_of_.try_emplace(lir_id, id);
  if (std::optional<mir::Impl> impl = mir::ImplOf(*mir_, id)) {
    out_.implemented_traits.try_emplace(lir_id, std::move(impl->traits));
  }
  return lir_id;
}

auto UnitLowerer::TranslateTypes(std::span<const mir::TypeId> source)
    -> std::vector<lir::TypeId> {
  std::vector<lir::TypeId> types;
  types.reserve(source.size());
  for (const mir::TypeId type : source) {
    types.push_back(TranslateType(type));
  }
  return types;
}

auto UnitLowerer::TranslateType(const mir::Type& ty) -> lir::Type {
  return ty.Visit(
      Overloaded{
          [&](const mir::IntegralType& integral) -> lir::Type {
            return lir::Type{TranslateIntegral(integral)};
          },
          // What an enumeration answers about a value is asked of the member
          // list the unit states for it, so below MIR nothing distinguishes an
          // enumeration from its base.
          [&](const mir::EnumType& e) -> lir::Type {
            return lir::Type{TranslateIntegral(e.base)};
          },
          [&](const mir::UnpackedArrayType& ua) -> lir::Type {
            return lir::Type{lir::UnpackedArrayType{
                .element_type = TranslateType(ua.element_type),
                .size = ua.Size()}};
          },
          [](const mir::MachineCStringType&) -> lir::Type {
            return lir::Type{lir::MachineCStringType{}};
          },
          [](const mir::MachineBoolType&) -> lir::Type {
            return lir::Type{lir::MachineBoolType{}};
          },
          [](const mir::MachineIntType& mi) -> lir::Type {
            return lir::Type{lir::MachineIntType{
                .width = TranslateMachineIntWidth(mi.width),
                .signedness = TranslateSignedness(mi.signedness)}};
          },
          [](const mir::MachineFloatType& mf) -> lir::Type {
            return lir::Type{lir::MachineFloatType{.width = mf.width}};
          },
          [&](const mir::MachineArrayType& ma) -> lir::Type {
            return lir::Type{lir::MachineArrayType{
                .element = TranslateType(ma.element), .size = ma.size}};
          },
          [&](const mir::MachineSpanType& ms) -> lir::Type {
            return lir::Type{
                lir::MachineSpanType{.element = TranslateType(ms.element)}};
          },
          [&](const mir::MachineFunctionType& mf) -> lir::Type {
            return lir::Type{lir::MachineFunctionType{
                .params = TranslateTypes(mf.params),
                .result = TranslateType(mf.result)}};
          },
          [](const mir::RealType& r) -> lir::Type {
            return lir::Type{lir::RealType{.width = r.width}};
          },
          [](const mir::VoidType&) -> lir::Type {
            return lir::Type{lir::VoidType{}};
          },
          [&](const mir::ObjectType& ob) -> lir::Type {
            return Types().Get(ClassValueType(ob.of));
          },
          [&](const mir::LibraryType& l) -> lir::Type {
            std::vector<lir::LibraryType::Arg> args;
            args.reserve(l.args.size());
            for (const mir::LibraryType::Arg& arg : l.args) {
              args.push_back(
                  std::visit(
                      Overloaded{
                          [&](mir::TypeId type) -> lir::LibraryType::Arg {
                            return TranslateType(type);
                          },
                          [](const support::QueueBound& bound)
                              -> lir::LibraryType::Arg { return bound; },
                          [](support::Mutability mutability)
                              -> lir::LibraryType::Arg { return mutability; }},
                      arg));
            }
            // A reference held as a member is bound later than one created
            // bound, and is the same object of the library's, read and
            // written alike, so below MIR it is that reference.
            const support::LibraryDecl executed =
                l.decl == support::LibraryDecl::kReferenceWrapper
                    ? support::LibraryDecl::kVariableReference
                    : l.decl;
            return lir::Type{
                lir::LibraryType{.decl = executed, .args = std::move(args)}};
          },
          [&](const mir::CoroutineType& co) -> lir::Type {
            return lir::Type{
                lir::CoroutineType{.payload = TranslateType(co.payload)}};
          },
          [&](const mir::PointerType& pt) -> lir::Type {
            return lir::Type{lir::PointerType{
                .pointee = TranslateType(pt.pointee),
                .ownership = TranslatePointerOwnership(pt.ownership),
                .mutability = pt.mutability}};
          },
          // Executed, a reference is the address of its referent, as a C++
          // reference is to clang's code generation: what sets it apart from a
          // borrowed pointer -- bound once, never null -- is a rule its holder
          // keeps, not something the address carries.
          [&](const mir::ReferenceType& r) -> lir::Type {
            return lir::Type{lir::PointerType{
                .pointee = TranslateType(r.referent),
                .ownership = lir::PointerOwnership::kBorrowed,
                .mutability = r.mutability}};
          },
          [&](const mir::ManagedRefType& mr) -> lir::Type {
            return lir::Type{
                lir::ManagedRefType{.pointee = TranslateType(mr.pointee)}};
          },
          [&](const mir::UnmanagedRefType& u) -> lir::Type {
            return lir::Type{
                lir::UnmanagedRefType{.pointee = TranslateType(u.pointee)}};
          },
          [&](const mir::TupleType& t) -> lir::Type {
            return lir::Type{
                lir::TupleType{.elements = TranslateTypes(t.elements)}};
          },
          // A record of the language's own values is the declaration it
          // names; one C code reads is plain machine data, which only how its
          // members lie distinguishes, and which has no operations of its own.
          [&](const mir::RecordType& r) -> lir::Type {
            const mir::RecordDecl& decl = mir_->GetRecord(r.declaration);
            return std::visit(
                Overloaded{
                    [&](const mir::LanguageLayout&) {
                      return lir::Type{lir::RecordType{
                          .declaration = RecordDeclaration(r.declaration)}};
                    },
                    [&](const mir::CLayout&) {
                      return lir::Type{lir::MachineStructType{
                          .elements = TranslateTypes(mir::ComponentsOf(decl))}};
                    }},
                decl.layout);
          },
          [&](const mir::ClosureType& c) -> lir::Type {
            return lir::Type{lir::ClosureType{
                .closure_id = ClosureDeclaration(c.closure_id)}};
          },
          [&](const mir::ErasedCallableType& e) -> lir::Type {
            return lir::Type{lir::ErasedCallableType{
                .params = TranslateTypes(e.params),
                .result = TranslateType(e.result)}};
          }});
}

auto UnitLowerer::ControlEffectType() const -> lir::TypeId {
  return out_.types.Intern(
      lir::Type{lir::LibraryType{
          .decl = support::LibraryDecl::kControlEffect, .args = {}}});
}

}  // namespace lyra::lowering::mir_to_lir
