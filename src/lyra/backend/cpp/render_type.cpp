#include "lyra/backend/cpp/render_type.hpp"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/backend/cpp/naming.hpp"
#include "lyra/backend/cpp/precedence.hpp"
#include "lyra/backend/cpp/render_type_operations.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_declaration_ref.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::backend::cpp {

auto BodyCleanupExtentCppType() -> std::string_view {
  return "lyra::runtime::ScopeExit";
}

namespace {

// Whether a value of `type` is an object of the root, named as its own class
// or as a class of the library it extends: what is ended through its class's
// definition.
auto IsObjectOfTheRoot(const mir::TypePool& types, mir::TypeId type) -> bool {
  const mir::Type& t = types.Get(type);
  return t.Is<mir::ObjectType>() || t.LibraryClassOf().has_value();
}

// The spelling the library's declaration of `decl` gives it.
auto LibraryCppType(support::LibraryDecl decl) -> std::string_view {
  return support::DeclarationOf(decl).cpp_spelling;
}

void WriteTypeList(
    TargetText& out, const mir::CompilationUnit& unit,
    std::span<const mir::TypeId> types) {
  WriteSeparated(out, types, ", ", [&](mir::TypeId type) {
    Write(out, CppType(unit, type));
  });
}

auto MachineIntCppType(const mir::MachineIntType& m) -> std::string_view {
  const bool is_signed = m.signedness == mir::Signedness::kSigned;
  switch (m.width) {
    case mir::MachineIntWidth::k8:
      return is_signed ? "std::int8_t" : "std::uint8_t";
    case mir::MachineIntWidth::k16:
      return is_signed ? "std::int16_t" : "std::uint16_t";
    case mir::MachineIntWidth::k32:
      return is_signed ? "std::int32_t" : "std::uint32_t";
    case mir::MachineIntWidth::k64:
      return is_signed ? "std::int64_t" : "std::uint64_t";
    // The two-word integer both compilers that build the project name
    // outright, as GCC and clang spell it.
    case mir::MachineIntWidth::k128:
      return is_signed ? "__int128" : "unsigned __int128";
  }
  throw InternalError("backend::cpp: unknown MachineIntWidth");
}

// The library's family of vectors of one signedness and state domain.
auto IntegralFamilyName(
    mir::Signedness signedness, mir::IntegralStateKind state)
    -> std::string_view {
  switch (state) {
    case mir::IntegralStateKind::kTwoState:
      switch (signedness) {
        case mir::Signedness::kSigned:
          return "SignedBitVector";
        case mir::Signedness::kUnsigned:
          return "BitVector";
      }
      break;
    case mir::IntegralStateKind::kFourState:
      switch (signedness) {
        case mir::Signedness::kSigned:
          return "SignedLogicVector";
        case mir::Signedness::kUnsigned:
          return "LogicVector";
      }
      break;
  }
  throw InternalError("backend::cpp: unknown integral signedness or states");
}

// An integral type is the library's value of its width, signedness and state
// domain, spelled as the three facts the type states: the vector of its width
// in the family of its signedness and domain. A type the language predefines
// under a name (LRM 6.11) is the same type as the vector it abbreviates, so it
// has the same spelling.
void WriteIntegralCppType(TargetText& out, const mir::IntegralType& t) {
  Write(
      out, "lyra::value::", IntegralFamilyName(t.signedness, t.state_kind), "<",
      t.bit_width, ">");
}

auto MachineFloatCppType(const mir::MachineFloatType& m) -> std::string_view {
  switch (m.width) {
    case support::FloatWidth::k32:
      return "float";
    case support::FloatWidth::k64:
      return "double";
  }
  throw InternalError("backend::cpp: unknown FloatWidth");
}

auto RealCppType(const mir::RealType& r) -> std::string_view {
  switch (r.width) {
    case support::FloatWidth::k32:
      return "lyra::value::ShortReal";
    case support::FloatWidth::k64:
      return "lyra::value::Real";
  }
  throw InternalError("backend::cpp: unknown FloatWidth");
}

}  // namespace

void WriteOne(TargetText& out, const CppConstQualifier& qualifier) {
  switch (qualifier.of) {
    case support::Mutability::kReadOnly:
      out += " const";
      return;
    case support::Mutability::kMutable:
      return;
  }
  throw InternalError("backend::cpp: unknown mutability");
}

namespace {

// The library's class a library type stands for, at the type's arguments
// where they make it different classes.
void WriteLibraryClass(
    TargetText& out, const mir::CompilationUnit& unit,
    const mir::LibraryType& type) {
  const support::LibraryDeclData& declaration =
      support::DeclarationOf(type.decl);
  out += declaration.cpp_spelling;
  if (declaration.cpp_spelling_takes_args) {
    std::vector<const mir::LibraryType::Arg*> written;
    for (const mir::LibraryType::Arg& arg : type.args) {
      if (!std::holds_alternative<support::Mutability>(arg)) {
        written.push_back(&arg);
      }
    }
    out += "<";
    WriteSeparated(out, written, ", ", [&](const mir::LibraryType::Arg* arg) {
      std::visit(
          Overloaded{
              [&](mir::TypeId t) { Write(out, CppType(unit, t)); },
              [](support::Mutability) {
                throw InternalError(
                    "backend::cpp: a mutability is written as a template "
                    "argument -- please report this as a bug");
              }},
          *arg);
    });
    out += ">";
  }
}

// Whether a reference may be written through qualifies the reference object
// rather than naming another class; one its binding writes after its object is
// built is never a const object, whatever it may write through.
auto ObjectQualifierOf(const mir::LibraryType& type)
    -> std::optional<support::Mutability> {
  if (!support::ParamOf(type.decl, support::LibraryParam::kMutability)
           .has_value() ||
      support::MayBeRebound(type.decl)) {
    return std::nullopt;
  }
  return type.MutabilityArg();
}

}  // namespace

void WriteOne(TargetText& out, const CppType& spelling) {
  const mir::CompilationUnit& unit = spelling.Unit();
  const mir::TypeId type_id = spelling.Type();
  const auto type = [&unit](mir::TypeId t) { return CppType(unit, t); };
  // A struct or a union is named by its declaration, wherever it is declared.
  const auto record = [&](mir::RecordId declaration) {
    const mir::TypeDeclarationRef ref =
        mir::RecordDeclarationOf(unit, declaration);
    Write(out, CppRecordQualifiedName(ref.unit_name, ref.path));
  };
  unit.types.Get(type_id).Visit(
      Overloaded{
          [&](const mir::IntegralType& t) { WriteIntegralCppType(out, t); },
          // An enum holds a value of its base type; its member names do not
          // change how the value is stored.
          [&](const mir::EnumType& e) { WriteIntegralCppType(out, e.base); },
          [&](const mir::MachineCStringType&) { out += "const char*"; },
          [&](const mir::MachineBoolType&) { out += "bool"; },
          [&](const mir::MachineIntType& m) { out += MachineIntCppType(m); },
          [&](const mir::MachineFloatType& m) {
            out += MachineFloatCppType(m);
          },
          [&](const mir::MachineArrayType& m) {
            Write(out, "std::array<", type(m.element), ", ", m.size, ">");
          },
          [&](const mir::MachineSpanType& m) {
            Write(out, "lyra::value::ConstantSpan<", type(m.element), ">");
          },
          [&](const mir::MachineFunctionType& m) {
            // A pointer to a function type, spelled so that a declaration
            // names it as it names any other type. The erased function type
            // is the runtime's alias.
            if (mir::IsErasedFunction(unit.types, type_id)) {
              out += "lyra::abi::ErasedEntry";
              return;
            }
            Write(out, "std::add_pointer_t<", type(m.result), "(");
            WriteTypeList(out, unit, m.params);
            out += ")>";
          },
          [&](const mir::RealType& r) { out += RealCppType(r); },
          // The library's class of a fixed-size array at its element type, its
          // count and the struct holding the type's implementation of the
          // library's traits, `lyra::value::UnpackedArray<E, 4,
          // sv_type_1a2b_impl>`, which the type's own header declares.
          [&](const mir::UnpackedArrayType& ua) {
            Write(
                out, "lyra::value::UnpackedArray<", type(ua.element_type), ", ",
                ua.Size(), ", ", CppImplStruct{.unit = &unit, .type = type_id},
                ">");
          },
          // No C++ class is every object implementing an interface,
          // so an object seen as one is the root every object is.
          [&](const mir::ObjectType& o) {
            if (unit.GetClass(o.of).is_interface) {
              out += LibraryCppType(support::LibraryDecl::kObjectRoot);
              return;
            }
            Write(out, CppClassRef(unit, o.of));
          },
          [&](const mir::RecordType& r) { record(r.declaration); },
          // The class its declaration names, written over its arguments
          // where they make it different classes; a run-time-sized
          // container's is the library's class over its core and the struct
          // holding the type's implementation of the library's traits,
          // `lyra::value::Container<lyra::value::QueueCore,
          // sv_type_1a2b_impl>`, which the type's own header declares.
          [&](const mir::LibraryType& l) {
            if (!mir::IsLaidOutContainer(unit.types, type_id)) {
              WriteLibraryClass(out, unit, l);
              if (const std::optional<support::Mutability> qualified =
                      ObjectQualifierOf(l)) {
                Write(out, CppConstQualifier{*qualified});
              }
              return;
            }
            Write(
                out, "lyra::value::Container<",
                support::DeclarationOf(l.decl).cpp_spelling, ", ",
                CppImplStruct{.unit = &unit, .type = type_id}, ">");
          },
          [&](const mir::CoroutineType& c) {
            Write(out, "lyra::runtime::Coroutine<", type(c.payload), ">");
          },
          [&](const mir::VoidType&) { out += "void"; },
          // Whether the holder may write through it qualifies the pointee,
          // whoever owns it.
          [&](const mir::PointerType& p) {
            const CppConstQualifier pointee_qualifier{p.mutability};
            switch (p.ownership) {
              // A box of a closure of no known type is the library's, which
              // calls the closure at the signature the type states and ends
              // it, both through the definition it opens with.
              case mir::PointerOwnership::kUnique:
                if (unit.types.Get(p.pointee).Is<mir::ErasedCallableType>()) {
                  Write(
                      out, "lyra::runtime::OwnedClosure<",
                      CppCallSignature(unit, p.pointee), ">");
                  return;
                }
                // An object one owner holds alone is ended through its
                // class's definition, which knows the class it was created
                // as.
                if (IsObjectOfTheRoot(unit.types, p.pointee)) {
                  Write(
                      out, "lyra::runtime::OwnedObject<", type(p.pointee),
                      pointee_qualifier, ">");
                  return;
                }
                Write(
                    out, "std::unique_ptr<", type(p.pointee), pointee_qualifier,
                    ">");
                return;
              case mir::PointerOwnership::kShared:
                Write(
                    out, "std::shared_ptr<", type(p.pointee), pointee_qualifier,
                    ">");
                return;
              // A borrowed pointer is a plain pointer to the pointee's type, a
              // `Var<T>` included.
              case mir::PointerOwnership::kBorrowed:
                Write(out, type(p.pointee), pointee_qualifier, "*");
                return;
            }
            throw InternalError("backend::cpp: unknown PointerOwnership");
          },
          [&](const mir::ReferenceType& r) {
            // A borrow of a closure of no known type is where the closure lies
            // and how to call it, as Rust's `&dyn Fn` is, at the signature the
            // type states.
            if (unit.types.Get(r.referent).Is<mir::ErasedCallableType>()) {
              Write(
                  out, "lyra::base::FunctionRef<",
                  CppCallSignature(unit, r.referent), ">");
              return;
            }
            Write(out, type(r.referent), CppConstQualifier{r.mutability}, "&");
          },
          // Every object reference is one type, whatever class it is seen as.
          // The class is written where the reference is used, because two
          // units may hold one cell as different classes, and a type per
          // class would give that cell two types.
          [&](const mir::ManagedRefType&) { out += "lyra::value::ObjectRef"; },
          // One type too, for the same reason.
          [&](const mir::UnmanagedRefType&) {
            out += "lyra::value::UnmanagedRef";
          },
          // A tuple is its components, so it is the library's product of them.
          [&](const mir::TupleType& t) {
            Write(out, CppTupleComponents{.unit = &unit, .of = t.elements});
          },
          [&](const mir::ClosureType& c) {
            Write(out, CppClosureQualifiedName(unit.name, c.closure_id));
          },
          // A closure of no known type is held only through a box or a borrow,
          // each of which is spelled whole above.
          [&](const mir::ErasedCallableType&) {
            throw InternalError(
                "backend::cpp: a closure of no known type is named apart from "
                "the box or the borrow holding it -- please report this as a "
                "bug");
          },
      });
}

namespace {

void WritePlane(TargetText& out, std::span<const std::uint64_t> words) {
  out += "{";
  WriteSeparated(out, words, ", ", [&](std::uint64_t word) {
    Write(
        out, CppMachineIntLiteral{
                 .value = static_cast<std::int64_t>(word),
                 .signedness = mir::Signedness::kUnsigned});
  });
  out += "}";
}

}  // namespace

void WriteOne(TargetText& out, const CppMachineIntLiteral& literal) {
  switch (literal.signedness) {
    case mir::Signedness::kUnsigned:
      out += "0x";
      WriteNumber(out, static_cast<std::uint64_t>(literal.value), 16);
      out += "ULL";
      return;
    case mir::Signedness::kSigned:
      WriteInt64Constant(out, literal.value);
      return;
  }
  throw InternalError("backend::cpp: unknown signedness");
}

auto PrecedenceOf(const CppMachineIntLiteral& literal) -> Precedence {
  switch (literal.signedness) {
    case mir::Signedness::kUnsigned:
      return Precedence::kPostfix;
    case mir::Signedness::kSigned:
      return literal.value < 0 ? Precedence::kPrefix : Precedence::kPostfix;
  }
  throw InternalError("backend::cpp: unknown signedness");
}

void WriteOne(TargetText& out, const CppIntegralLiteral& literal) {
  const auto zero = [](std::uint64_t word) { return word == 0U; };
  if (std::ranges::all_of(literal.value_words, zero) &&
      std::ranges::all_of(literal.state_words, zero)) {
    Write(out, literal.type, "::Zero()");
    return;
  }
  Write(out, literal.type, "::FromWords(");
  WritePlane(out, literal.value_words);
  out += ", ";
  WritePlane(out, literal.state_words);
  out += ")";
}

auto DerefSpellingAsCpp(const mir::CompilationUnit& unit, mir::TypeId type_id)
    -> DerefSpelling {
  const auto reaches_nothing = [] -> DerefSpelling {
    throw InternalError(
        "backend::cpp: a value of this type reaches nothing, so there is "
        "nothing for a dereference to open -- please report this as a bug");
  };
  return unit.types.Get(type_id).Visit(
      Overloaded{
          [&](const mir::PointerType&) -> DerefSpelling {
            return DerefByOperator{};
          },
          [&](const mir::ReferenceType&) -> DerefSpelling {
            return DerefImplicit{};
          },
          // A type the library declares is dereferenced as its declaration
          // says. A `ref` is dereferenced like a pointer, which reaches the
          // cell it is bound to (LRM 23.3.3.2); a place designated within a
          // write likewise reaches where the write lands, and a write in
          // progress into an object the object, as a guard does what it
          // guards. Storage the design keeps and a driver are read through
          // their own accesses, so no dereference reaches through one, and a
          // write in progress itself names no place.
          [&](const mir::LibraryType& t) -> DerefSpelling {
            const std::optional<support::DereferenceReaches> reaches =
                support::DeclarationOf(t.decl).dereference;
            if (!reaches.has_value()) {
              return reaches_nothing();
            }
            switch (*reaches) {
              case support::DereferenceReaches::kStorage:
                if (!support::DeclarationOf(t.decl).borrows) {
                  return reaches_nothing();
                }
                return DerefByOperator{};
              case support::DereferenceReaches::kLanding:
              case support::DereferenceReaches::kWrittenObject:
                return DerefByOperator{};
            }
            throw InternalError("backend::cpp: unknown dereference");
          },
          [](const mir::ManagedRefType&) -> DerefSpelling {
            throw InternalError(
                "backend::cpp: a class handle is opened by the library's call, "
                "so no dereference reaches one -- please report this as a bug");
          },
          [&](const mir::UnmanagedRefType& u) -> DerefSpelling {
            return DerefAsClass{.pointee = u.pointee};
          },
          // Every other type is a value that reaches nothing, so there is
          // nothing to dereference.
          [&](const mir::IntegralType&) { return reaches_nothing(); },
          [&](const mir::EnumType&) { return reaches_nothing(); },
          [&](const mir::UnpackedArrayType&) { return reaches_nothing(); },
          [&](const mir::MachineCStringType&) { return reaches_nothing(); },
          [&](const mir::MachineBoolType&) { return reaches_nothing(); },
          [&](const mir::MachineIntType&) { return reaches_nothing(); },
          [&](const mir::MachineFloatType&) { return reaches_nothing(); },
          [&](const mir::MachineArrayType&) { return reaches_nothing(); },
          [&](const mir::MachineSpanType&) { return reaches_nothing(); },
          [&](const mir::MachineFunctionType&) { return reaches_nothing(); },
          [&](const mir::RealType&) { return reaches_nothing(); },
          [&](const mir::VoidType&) { return reaches_nothing(); },
          [&](const mir::ObjectType&) { return reaches_nothing(); },
          [&](const mir::CoroutineType&) { return reaches_nothing(); },
          [&](const mir::TupleType&) { return reaches_nothing(); },
          [&](const mir::RecordType&) { return reaches_nothing(); },
          [&](const mir::ClosureType&) { return reaches_nothing(); },
          [&](const mir::ErasedCallableType&) { return reaches_nothing(); },
      });
}

auto ReceiverSpellingAsCpp(
    const mir::CompilationUnit& unit, mir::TypeId receiver_type)
    -> ReceiverSpelling {
  const auto holds_no_object = [] -> ReceiverSpelling {
    throw InternalError(
        "backend::cpp: a body's receiver is of a type that holds no object "
        "for the body to run against -- please report this as a bug");
  };
  return unit.types.Get(receiver_type)
      .Visit(
          Overloaded{
              [&](const mir::PointerType& p) -> ReceiverSpelling {
                switch (p.ownership) {
                  case mir::PointerOwnership::kBorrowed:
                    return ReceiverFromThis{
                        .object = p.mutability, .bound_from = "this"};
                  case mir::PointerOwnership::kUnique:
                    return ReceiverAsParameter{};
                  // A body shares its object with no one else, so nothing
                  // hands one over shared.
                  case mir::PointerOwnership::kShared:
                    return holds_no_object();
                }
                throw InternalError(
                    "ReceiverSpellingAsCpp: unknown PointerOwnership");
              },
              [&](const mir::ReferenceType& r) -> ReceiverSpelling {
                return ReceiverFromThis{
                    .object = r.mutability, .bound_from = "*this"};
              },
              [&](const mir::ManagedRefType&) { return holds_no_object(); },
              [&](const mir::UnmanagedRefType&) { return holds_no_object(); },
              [&](const mir::IntegralType&) { return holds_no_object(); },
              [&](const mir::EnumType&) { return holds_no_object(); },
              [&](const mir::UnpackedArrayType&) { return holds_no_object(); },
              [&](const mir::MachineCStringType&) { return holds_no_object(); },
              [&](const mir::MachineBoolType&) { return holds_no_object(); },
              [&](const mir::MachineIntType&) { return holds_no_object(); },
              [&](const mir::MachineFloatType&) { return holds_no_object(); },
              [&](const mir::MachineArrayType&) { return holds_no_object(); },
              [&](const mir::MachineSpanType&) { return holds_no_object(); },
              [&](const mir::MachineFunctionType&) {
                return holds_no_object();
              },
              [&](const mir::RealType&) { return holds_no_object(); },
              [&](const mir::VoidType&) { return holds_no_object(); },
              [&](const mir::ObjectType&) { return holds_no_object(); },
              [](const mir::LibraryType&) -> ReceiverSpelling {
                return ReceiverOfNonMemberFunction{};
              },
              [&](const mir::CoroutineType&) { return holds_no_object(); },
              [&](const mir::TupleType&) { return holds_no_object(); },
              [&](const mir::RecordType&) { return holds_no_object(); },
              [&](const mir::ClosureType&) { return holds_no_object(); },
              [&](const mir::ErasedCallableType&) { return holds_no_object(); },
          });
}

auto MemberReceiverOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& code)
    -> std::optional<ReceiverSpelling> {
  if (!code.TakesReceiver()) return std::nullopt;
  return ReceiverSpellingAsCpp(unit, code.locals.Get(*code.receiver).type);
}

auto NullSpellingAsCpp(const mir::CompilationUnit& unit, mir::TypeId type)
    -> diag::Result<NullSpelling> {
  const mir::Type& t = unit.types.Get(type);
  if (t.Is<mir::ManagedRefType>() || t.Is<mir::UnmanagedRefType>()) {
    return NullAsEmptyValue{.type = type};
  }
  if (t.Is<mir::PointerType>() || t.Is<mir::MachineFunctionType>()) {
    return NullAsNullAddress{};
  }
  return diag::Fail(
      diag::DiagCode::kUnsupportedExpressionForm,
      "a null value of type '{}' is not yet supported with '--backend cpp'",
      TextOf(CppType(unit, type)));
}

void WriteNull(
    TargetText& out, const mir::CompilationUnit& unit,
    const NullSpelling& spelling) {
  std::visit(
      Overloaded{
          [&](const NullAsEmptyValue& empty) {
            Write(out, CppType(unit, empty.type), "{}");
          },
          [&](NullAsNullAddress) { out += "nullptr"; }},
      spelling);
}

void WriteOne(TargetText& out, const CppTaggedUnionMemberTag& tag) {
  Write(out, "lyra::value::kMemberIndex<", tag.member.value, ">");
}

void WriteOne(TargetText& out, const CppInitListType& built) {
  const mir::CompilationUnit& unit = built.of.Unit();
  const auto of_parts = [&] { Write(out, built.of); };
  const auto not_of_parts = [] {
    throw InternalError(
        "backend::cpp: a value is built of its parts at a type that places "
        "none -- please report this as a bug");
  };
  unit.types.Get(built.of.Type())
      .Visit(
          Overloaded{
              [&](const mir::TupleType&) { of_parts(); },
              [&](const mir::RecordType&) { of_parts(); },
              [&](const mir::MachineArrayType&) { of_parts(); },
              [&](const mir::UnpackedArrayType&) { of_parts(); },
              // A structure the library declares, a member per part; any other
              // library type is no structure.
              [&](const mir::LibraryType& t) {
                if (unit.LibraryRecordMembers(t.decl).has_value()) {
                  of_parts();
                } else {
                  not_of_parts();
                }
              },
              [&](const mir::PointerType&) { not_of_parts(); },
              [&](const mir::ReferenceType&) { not_of_parts(); },
              [&](const mir::ManagedRefType&) { not_of_parts(); },
              [&](const mir::UnmanagedRefType&) { not_of_parts(); },
              [&](const mir::IntegralType&) { not_of_parts(); },
              [&](const mir::EnumType&) { not_of_parts(); },
              [&](const mir::MachineCStringType&) { not_of_parts(); },
              [&](const mir::MachineBoolType&) { not_of_parts(); },
              [&](const mir::MachineIntType&) { not_of_parts(); },
              [&](const mir::MachineFloatType&) { not_of_parts(); },
              [&](const mir::MachineSpanType&) { not_of_parts(); },
              [&](const mir::MachineFunctionType&) { not_of_parts(); },
              [&](const mir::RealType&) { not_of_parts(); },
              [&](const mir::VoidType&) { not_of_parts(); },
              [&](const mir::ObjectType&) { not_of_parts(); },
              [&](const mir::CoroutineType&) { not_of_parts(); },
              [&](const mir::ClosureType&) { not_of_parts(); },
              [&](const mir::ErasedCallableType&) { not_of_parts(); },
          });
}

auto ComponentSpellingAsCpp(const mir::CompilationUnit& unit, mir::TypeId type)
    -> ComponentSpelling {
  const auto has_no_components = [] -> ComponentSpelling {
    throw InternalError(
        "backend::cpp: a component is reached in a type that has none -- "
        "please report this as a bug");
  };
  return unit.types.Get(type).Visit(
      Overloaded{
          [](const mir::TupleType&) -> ComponentSpelling {
            return ComponentByAccessor{};
          },
          [&](const mir::RecordType& r) {
            return std::visit(
                Overloaded{
                    [](const mir::LanguageLayout&) -> ComponentSpelling {
                      return ComponentByAccessor{};
                    },
                    [](const mir::CLayout&) -> ComponentSpelling {
                      return ComponentByMemberName{};
                    }},
                unit.GetRecord(r.declaration).layout);
          },
          // A structure the library declares; any other library type has no
          // components.
          [&](const mir::LibraryType& t) -> ComponentSpelling {
            if (!unit.LibraryRecordMembers(t.decl).has_value()) {
              return has_no_components();
            }
            return ComponentByAccessor{};
          },
          [&](const mir::MachineArrayType&) { return has_no_components(); },
          [&](const mir::UnpackedArrayType&) { return has_no_components(); },
          [&](const mir::PointerType&) { return has_no_components(); },
          [&](const mir::ReferenceType&) { return has_no_components(); },
          [&](const mir::ManagedRefType&) { return has_no_components(); },
          [&](const mir::UnmanagedRefType&) { return has_no_components(); },
          [&](const mir::IntegralType&) { return has_no_components(); },
          [&](const mir::EnumType&) { return has_no_components(); },
          [&](const mir::MachineCStringType&) { return has_no_components(); },
          [&](const mir::MachineBoolType&) { return has_no_components(); },
          [&](const mir::MachineIntType&) { return has_no_components(); },
          [&](const mir::MachineFloatType&) { return has_no_components(); },
          [&](const mir::MachineSpanType&) { return has_no_components(); },
          [&](const mir::MachineFunctionType&) { return has_no_components(); },
          [&](const mir::RealType&) { return has_no_components(); },
          [&](const mir::VoidType&) { return has_no_components(); },
          [&](const mir::ObjectType&) { return has_no_components(); },
          [&](const mir::CoroutineType&) { return has_no_components(); },
          [&](const mir::ClosureType&) { return has_no_components(); },
          [&](const mir::ErasedCallableType&) { return has_no_components(); },
      });
}

void WriteOne(TargetText& out, const CppConstructorName& constructor) {
  const mir::CompilationUnit& unit = constructor.of.Unit();
  const mir::TypeId type_id = constructor.of.Type();
  // Most types are constructed by naming them, `T(args)`, with the name the
  // type mapping gives.
  const auto by_naming_itself = [&](const auto&) {
    Write(out, constructor.of);
  };
  unit.types.Get(type_id).Visit(
      Overloaded{
          // A shared pointer is made by the function that allocates and
          // constructs what it holds, `std::make_shared<T>(args)`. Storage a
          // unique pointer or a class handle owns is allocated by a
          // new-expression, and a borrowed pointer points at storage that
          // already exists, so neither is constructed.
          [&](const mir::PointerType& p) {
            switch (p.ownership) {
              case mir::PointerOwnership::kShared:
                Write(out, "std::make_shared<", CppType(unit, p.pointee), ">");
                return;
              case mir::PointerOwnership::kUnique:
                throw InternalError(
                    "backend::cpp: what a unique pointer owns is allocated by "
                    "a new-expression, so none is constructed");
              case mir::PointerOwnership::kBorrowed:
                throw InternalError(
                    "backend::cpp: a borrowed pointer is bound to storage "
                    "that already exists, so none is constructed");
            }
            throw InternalError("backend::cpp: unknown PointerOwnership");
          },
          [](const mir::ManagedRefType&) {
            throw InternalError(
                "backend::cpp: the object a class handle owns is allocated by "
                "a new-expression, so no handle is constructed");
          },
          [](const mir::ReferenceType&) {
            throw InternalError(
                "backend::cpp: a reference is bound to what already exists, so "
                "none is constructed");
          },
          [&](const mir::IntegralType& t) { by_naming_itself(t); },
          [&](const mir::EnumType& t) { by_naming_itself(t); },
          [&](const mir::MachineCStringType& t) { by_naming_itself(t); },
          [&](const mir::MachineBoolType& t) { by_naming_itself(t); },
          [&](const mir::MachineIntType& t) { by_naming_itself(t); },
          [&](const mir::MachineFloatType& t) { by_naming_itself(t); },
          [&](const mir::MachineArrayType& t) { by_naming_itself(t); },
          [&](const mir::MachineSpanType& t) { by_naming_itself(t); },
          [&](const mir::MachineFunctionType& t) { by_naming_itself(t); },
          [&](const mir::UnmanagedRefType& t) { by_naming_itself(t); },
          [&](const mir::RealType& t) { by_naming_itself(t); },
          // An array given fewer elements than it has repeats them, which is
          // an operation of its class rather than a list of its parts.
          [&](const mir::UnpackedArrayType&) {
            Write(out, constructor.of, "::Filled");
          },
          [&](const mir::ObjectType& t) { by_naming_itself(t); },
          [&](const mir::RecordType& t) { by_naming_itself(t); },
          // A library type is constructed by naming its class: whether the
          // object made may be written through qualifies an object, which a
          // functional cast cannot spell, and the value made converts to it.
          [&](const mir::LibraryType& t) {
            if (mir::IsLaidOutContainer(unit.types, type_id)) {
              by_naming_itself(t);
              return;
            }
            WriteLibraryClass(out, unit, t);
          },
          [&](const mir::CoroutineType& t) { by_naming_itself(t); },
          [&](const mir::VoidType& t) { by_naming_itself(t); },
          [&](const mir::TupleType& t) { by_naming_itself(t); },
          [&](const mir::ClosureType& t) { by_naming_itself(t); },
          [](const mir::ErasedCallableType&) {
            throw InternalError(
                "backend::cpp: a closure of no known type is made by a cast "
                "of the box or the borrow holding it, so none is constructed");
          },
      });
}

void WriteOne(TargetText& out, const CppBitsView& view) {
  Write(out, "lyra::value::SliceOf<", view.part, ">");
}

void WriteOne(TargetText& out, const CppBitsRead& read) {
  Write(out, "lyra::value::Slice<", read.part, ">");
}

void WriteOne(TargetText& out, const CppNewOwner& owner) {
  const mir::Type& type = owner.of.Unit().types.Get(owner.of.Type());
  if (const auto* pointer = type.As<mir::PointerType>()) {
    switch (pointer->ownership) {
      case mir::PointerOwnership::kUnique:
        Write(out, owner.of);
        return;
      case mir::PointerOwnership::kShared:
      case mir::PointerOwnership::kBorrowed:
        break;
    }
  }
  throw InternalError(
      "backend::cpp: storage a new-expression allocates for a value is owned "
      "by a unique pointer -- please report this as a bug");
}

namespace {

// The class an object of the type `built` is of.
auto ClassOfObject(const CppType& built) -> CppClassRef {
  const auto* object =
      built.Unit().types.Get(built.Type()).As<mir::ObjectType>();
  if (object == nullptr) {
    throw InternalError(
        "backend::cpp: a creation builds a value that is no object -- please "
        "report this as a bug");
  }
  return {built.Unit(), object->of};
}

// What text naming the class `id` needs to have the class declared. A class
// some other unit may name is declared forward by the text naming it, as the
// unit declaring it spells it; one no other unit names is declared in the
// unit's code file, the one file that names it.
void DeclareClass(
    TargetText& out, const mir::CompilationUnit& unit, mir::ClassId id) {
  if (support::PathOf(unit.GetClass(id).identity) == nullptr) return;
  out.DeclareForward(CppForwardDeclarationOf(unit, id));
}

// Makes the text `out` have the class `ref` complete. A class with a path is
// defined in a file of the unit defining it, which the text includes; one no
// other unit names is defined in the unit's code file, ahead of every body and
// every class deriving from it; the library's roots are defined by the
// library.
void RequireCompleteClass(TargetText& out, const CppClassRef& ref) {
  const mir::CompilationUnit& unit = ref.Unit();
  std::visit(
      Overloaded{
          [&](const mir::ClassId& id) {
            const mir::Class& cls = unit.GetClass(id);
            if (const support::DefPath* path = support::PathOf(cls.identity)) {
              out.Require(ClassDefinitionFileOf(
                  mir::DefiningUnitOf(unit, cls.defining_unit), *path));
            }
          },
          [](const mir::ObjectTreeRootRef&) {},
          [](const mir::ClassObjectRootRef&) {},
          [](const mir::ObjectRootRef&) {}},
      ref.Ref());
}

}  // namespace

void WriteOne(TargetText& out, const CppUnconstructedObject& creation) {
  Write(
      out, "lyra::runtime::CreateUnconstructedObject<", creation.built, ">(&",
      CppDefinitionOf{.of = ClassOfObject(creation.built)}, ")");
}

void WriteOne(TargetText& out, const CppObjectCreation& creation) {
  const mir::Type& type = creation.of.Unit().types.Get(creation.of.Type());
  const auto head = [&](std::string_view function) {
    Write(
        out, function, "<", creation.built, ">(&",
        CppDefinitionOf{.of = ClassOfObject(creation.built)}, ", &",
        creation.built, "::", CppConstructorMemberName());
  };
  if (type.Is<mir::ManagedRefType>()) {
    head("lyra::runtime::CreateObject");
    return;
  }
  if (const auto* pointer = type.As<mir::PointerType>()) {
    switch (pointer->ownership) {
      case mir::PointerOwnership::kUnique:
        head("lyra::runtime::CreateOwned");
        return;
      case mir::PointerOwnership::kShared:
      case mir::PointerOwnership::kBorrowed:
        break;
    }
  }
  throw InternalError(
      "backend::cpp: an object a new-expression creates is owned by a unique "
      "pointer or a class handle -- please report this as a bug");
}

void WriteOne(TargetText& out, const CppObjectCreator& creator) {
  Write(out, "lyra::runtime::CreateObjectOf<", creator.of, ">");
}

void WriteOne(TargetText& out, const CppObjectEnd& end) {
  Write(out, "lyra::runtime::EndObjectOf<", end.of, ">");
}

void WriteOne(TargetText& out, const CppNoDestructor& holder) {
  Write(out, "lyra::runtime::NoDestructor<", holder.of, ">");
}

auto CppNoDestructorMember() -> std::string_view {
  return "value";
}

void WriteOne(TargetText& out, const CppStaticDatumRef& datum) {
  std::visit(
      Overloaded{
          [](const mir::SourceLocation&) {},
          [](const mir::CallableAccesses&) {},
          // A member of its class, which naming one needs defined.
          [&](const mir::MethodAccesses& of) {
            RequireCompleteClass(out, CppClassRef(*datum.unit, of.cls));
          },
          [&](const mir::ClassDefinition& of) {
            DeclareClass(out, *datum.unit, of.cls);
          },
          [&](const mir::ProgramRunTimeClass& of) {
            out.DeclareForward(CppForwardDeclarationOf(*datum.unit, of));
          },
          [&](const mir::RunTimeClassPattern& of) {
            out.DeclareForward(CppForwardDeclarationOf(*datum.unit, of));
          },
          [&](const mir::TypedefTypespec& of) {
            out.DeclareForward(CppForwardDeclarationOf(*datum.unit, of));
          },
          [&](const mir::NamespaceDeclarations& of) {
            out.DeclareForward(CppForwardDeclarationOf(*datum.unit, of));
          }},
      datum.key);
  Write(out, CppStaticDatumOf(*datum.unit, datum.key));
}

void WriteOne(TargetText& out, const CppDefinitionOf& definition) {
  const mir::CompilationUnit& unit = definition.of.Unit();
  const auto no_definition = [] {
    throw InternalError(
        "backend::cpp: a definition of a root every object or scope extends is "
        "named, which no unit declares -- please report this as a bug");
  };
  std::visit(
      Overloaded{
          [&](const mir::ClassId& id) {
            Write(
                out,
                CppStaticDatumRef{
                    .unit = &unit, .key = mir::ClassDefinition{.cls = id}});
          },
          [&](const mir::ObjectTreeRootRef&) { no_definition(); },
          [&](const mir::ClassObjectRootRef&) { no_definition(); },
          [&](const mir::ObjectRootRef&) { no_definition(); }},
      definition.of.Ref());
}

void WriteOne(TargetText& out, const CppEntryPointerType& type) {
  Write(
      out, "std::add_pointer_t<", CppType(*type.unit, type.code->result_type),
      "(", LibraryCppType(support::LibraryDecl::kObjectRoot), "*");
  for (const mir::LocalId param : type.code->ParamsAfterReceiver()) {
    Write(out, ", ", CppType(*type.unit, type.code->locals.Get(param).type));
  }
  out += ")>";
}

namespace {

// The table type the introducer of `behavior` declares, and the member of it
// for the behavior, `B::sv_table, &B::sv_table::f`.
void WriteTableAndMember(
    TargetText& out, const mir::CompilationUnit& unit,
    const mir::VirtualSlot& behavior) {
  const mir::ClassId introducer =
      mir::DeclaringClassOf(unit, behavior.introduced_by);
  const CppDispatchTableOf table{.of = CppClassRef(unit, introducer)};
  Write(
      out, table, ", &", table,
      "::", CppTableMemberName(unit, behavior.introduced_by));
}

}  // namespace

void WriteOne(TargetText& out, const CppDispatchCallee& callee) {
  out += "lyra::runtime::Dispatch<";
  WriteTableAndMember(out, *callee.unit, callee.behavior);
  out += ">";
}

void WriteOne(TargetText& out, const CppInterfaceDispatchCallee& callee) {
  out += "lyra::runtime::InterfaceDispatch<";
  WriteTableAndMember(out, *callee.unit, callee.requirement);
  Write(
      out, ", &",
      CppDefinitionOf{
          .of = CppClassRef(
              *callee.unit,
              mir::DeclaringClassOf(
                  *callee.unit, callee.requirement.introduced_by))},
      ">");
}

void WriteOne(TargetText& out, const CppTupleComponents& components) {
  out += "lyra::value::Tuple<";
  WriteTypeList(out, *components.unit, components.of);
  out += ">";
}

void WriteOne(TargetText& out, const CppRecordBase& base) {
  const std::span<const mir::TypeId> components = mir::ComponentsOf(*base.of);
  switch (mir::KindOf(*base.of)) {
    case mir::RecordKind::kStruct:
    case mir::RecordKind::kUnion:
      Write(out, CppTupleComponents{.unit = base.unit, .of = components});
      return;
    case mir::RecordKind::kTaggedUnion:
      out += "lyra::value::TaggedUnion<";
      WriteTypeList(out, *base.unit, components);
      out += ">";
      return;
  }
  throw InternalError("backend::cpp: unknown record kind");
}

void WriteOne(TargetText& out, const CppClosureBase& base) {
  Write(out, "lyra::runtime::ClosureBase<", base.closure, ">");
}

void WriteOne(TargetText& out, const CppCallSignature& signature) {
  const mir::CompilationUnit& unit = signature.Unit();
  const auto& erased =
      unit.types.Get(signature.Erased()).Get<mir::ErasedCallableType>();
  Write(out, CppType(unit, erased.result), "(");
  WriteTypeList(out, unit, erased.params);
  out += ")";
}

void WriteOne(TargetText& out, const CppImplStruct& impl) {
  out += ImplStructName(*impl.unit, impl.type);
  out.Require(ImplHeaderFile(*impl.unit, impl.type));
}

void WriteOne(TargetText& out, const CppClassRef& ref) {
  const mir::CompilationUnit& unit = ref.Unit();
  std::visit(
      Overloaded{
          [&](const mir::ClassId& id) {
            DeclareClass(out, unit, id);
            Write(out, CppClassPath(unit, id));
          },
          // The tree's root is the library's scope class, spelled as a value
          // of that class's type is.
          [&](const mir::ObjectTreeRootRef&) {
            out += LibraryCppType(support::LibraryDecl::kScope);
          },
          [&](const mir::ClassObjectRootRef&) {
            out += LibraryCppType(support::LibraryDecl::kClassObject);
          },
          [&](const mir::ObjectRootRef&) {
            out += LibraryCppType(support::LibraryDecl::kObjectRoot);
          }},
      ref.Ref());
}

namespace {

// The class a pointer of the type `type` points at, where it points at one.
auto ClassPointedAt(const CppType& type) -> std::optional<CppClassRef> {
  const mir::TypePool& types = type.Unit().types;
  const auto* pointer = types.Get(type.Type()).As<mir::PointerType>();
  if (pointer == nullptr) return std::nullopt;
  const auto* object = types.Get(pointer->pointee).As<mir::ObjectType>();
  if (object == nullptr) return std::nullopt;
  return CppClassRef(type.Unit(), object->of);
}

}  // namespace

void WriteOne(TargetText& out, const CppBaseClass& base) {
  RequireCompleteClass(out, base.of);
  Write(out, base.of);
}

void WriteOne(TargetText& out, const CppCastType& cast) {
  for (const CppType& end : {cast.from, cast.to}) {
    if (const std::optional<CppClassRef> cls = ClassPointedAt(end)) {
      RequireCompleteClass(out, *cls);
    }
  }
  Write(out, cast.to);
}

void WriteOne(TargetText& out, const CppMethodEntry& entry) {
  Write(
      out, "lyra::runtime::MethodEntry<&", CppBaseClass{.of = entry.of},
      "::", entry.method, ">::kCode");
}

void WriteOne(TargetText& out, const CppDispatchTableOf& table) {
  Write(out, CppBaseClass{.of = table.of}, "::", CppDispatchTableTypeName());
}

}  // namespace lyra::backend::cpp
