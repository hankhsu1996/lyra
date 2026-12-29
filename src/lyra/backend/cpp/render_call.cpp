#include "lyra/backend/cpp/render_call.hpp"

#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/backend/cpp/naming.hpp"
#include "lyra/backend/cpp/precedence.hpp"
#include "lyra/backend/cpp/render_expr.hpp"
#include "lyra/backend/cpp/render_type.hpp"
#include "lyra/backend/cpp/render_type_operations.hpp"
#include "lyra/backend/cpp/scope_view.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/closure_signature.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_declaration_ref.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::backend::cpp {

namespace {

// Where a call's receiver is written: before a method, `obj.f(args)`, or first
// in the argument list of a free function, `f(obj, args)`. A call with no
// receiver has nothing to place and ignores this.
enum class ReceiverPlacement : std::uint8_t {
  kIntoCalleeName,
  kIntoArgumentList
};

// Whether a templated method name follows a value or a type. After a value,
// `v.template Component<2>()` needs the `template` keyword, because C++ cannot
// yet tell whether `<` starts an argument list or a comparison; after a type,
// `T::FromBitstream<R>(bits)` does not.
enum class NameReachedThrough : std::uint8_t { kAValue, kAType };

// What a callee states beside its target, as one template argument where C++
// resolves types: the type the callee is called at, or the signature of a
// closure of no known type it names, or the part it names -- a component by
// its position, `Component<2>`, a property by a pointer to it,
// `ReferProperty<&C::x>`.
using TemplateArgument = std::variant<CppType, CppCallSignature, mir::CallPart>;

// The template arguments a callee states, in the order the library declares
// its template parameters: the type, then the part.
auto TemplateArgumentsOf(
    const mir::CompilationUnit& unit, std::span<const mir::TypeId> types,
    const std::optional<mir::CallPart>& part) -> std::vector<TemplateArgument> {
  std::vector<TemplateArgument> arguments;
  for (const mir::TypeId type : types) {
    arguments.emplace_back(CppType(unit, type));
  }
  if (part.has_value()) {
    arguments.emplace_back(*part);
  }
  return arguments;
}

// A runtime function name, followed by the template arguments its callee
// states, `<A, B>`; none writes nothing.
struct OperationName {
  const mir::CompilationUnit* unit;
  std::string_view identifier;
  std::span<const TemplateArgument> arguments;
  NameReachedThrough reached;
};

void WriteOne(TargetText& out, const OperationName& name) {
  if (!name.arguments.empty() && name.reached == NameReachedThrough::kAValue) {
    out += "template ";
  }
  out += name.identifier;
  if (name.arguments.empty()) {
    return;
  }
  out += "<";
  std::string_view separator;
  for (const TemplateArgument& argument : name.arguments) {
    out += separator;
    separator = ", ";
    std::visit(
        Overloaded{
            [&](const CppType& type) { Write(out, type); },
            [&](const CppCallSignature& signature) {
              WriteOne(out, signature);
            },
            [&](const mir::CallPart& part) {
              std::visit(
                  Overloaded{
                      [&](base::ComponentIndex position) {
                        Write(out, position.value);
                      },
                      [&](const mir::ClassFieldTarget& property) {
                        WriteMemberPointer(out, *name.unit, property);
                      },
                      [](const mir::TagCheckedMemberTarget&) {
                        throw InternalError(
                            "render: a member of a tagged union still owes its "
                            "check of the tag, which a legalized unit has "
                            "stated -- please report this as a bug");
                      }},
                  part);
            }},
        argument);
  }
  out += ">";
}

// Writes one call. Each callee form states, in the same `Named` call, the
// callee's name and where the receiver goes, so the two cannot disagree; the
// writer remembers the second so the argument list can start with the receiver
// when that is where it goes.
class CallWriter {
 public:
  CallWriter(
      const ScopeView& view, std::optional<mir::ExprId> receiver,
      TargetText& out)
      : view_(&view), receiver_(receiver), out_(&out) {
  }

  [[nodiscard]] auto HasReceiver() const -> bool {
    return receiver_.has_value();
  }

  // A callee with a name: a method, a factory on a type, a free function, or a
  // constructor.
  template <typename... Pieces>
  void Named(ReceiverPlacement placement, const Pieces&... pieces) {
    if (HasReceiver()) {
      switch (placement) {
        case ReceiverPlacement::kIntoCalleeName:
          WriteMemberReceiver(*view_, *out_, *receiver_);
          break;
        case ReceiverPlacement::kIntoArgumentList:
          receiver_leads_arguments_ = true;
          break;
      }
    }
    Write(*view_, *out_, pieces...);
  }

  // A callee that is a value, such as a function pointer: `f(args)`, or
  // `(&C::f)(args)` when the value needs parentheses. MIR gives such a call no
  // receiver, so one arriving with a receiver is a compiler bug.
  void Computed(mir::ExprId code) {
    if (HasReceiver()) {
      throw InternalError(
          "RenderCallExpr: a call reaching a computed callee names an object "
          "to dispatch on, which MIR states for no such call -- please report "
          "this as a bug");
    }
    Write(
        *view_, *out_, Operand{.expr = code, .at_least = Precedence::kPostfix});
  }

  // The argument list, led by the receiver when the callee form puts it there.
  void Arguments(std::span<const mir::ExprId> arguments) {
    std::vector<mir::ExprId> operands;
    if (receiver_leads_arguments_) {
      operands.push_back(*receiver_);
    }
    operands.insert(operands.end(), arguments.begin(), arguments.end());
    *out_ += "(";
    WriteCommaSeparated(*view_, *out_, operands);
    *out_ += ")";
  }

 private:
  const ScopeView* view_;
  std::optional<mir::ExprId> receiver_;
  TargetText* out_;
  bool receiver_leads_arguments_ = false;
};

// The type a factory is reached on: the one its callee states where the entry
// is generic over the type it builds, and otherwise the single type it builds,
// which the call answers with.
auto FactoryType(
    const support::RuntimeEntry& entry, const mir::Direct& direct,
    mir::TypeId result_type) -> mir::TypeId {
  switch (entry.type_parameters) {
    case support::TypeParameters::kNone:
      return result_type;
    case support::TypeParameters::kOne:
      if (direct.type_arguments.size() != 1) {
        throw InternalError(
            "Direct call: a factory generic over one type is called with "
            "another number of type arguments");
      }
      return direct.type_arguments.front();
    case support::TypeParameters::kPack:
      throw InternalError(
          "Direct call: a factory is generic over a list of types");
  }
  std::unreachable();
}

// A runtime library function, spelled the way its shared declaration says: a
// free function, a method on the receiver, or a factory on the type it builds.
// Nothing about the call itself is read to decide which.
void WriteEntryCallee(
    const ScopeView& view, const support::RuntimeEntry& entry,
    const mir::Direct& direct, mir::TypeId result_type, CallWriter& callee) {
  const mir::CompilationUnit& unit = view.Unit();
  std::visit(
      Overloaded{
          // `lyra::value::Slice<lyra::value::BitVector<4>>(v, at)`.
          [&](const support::FreeFunction& f) {
            const std::vector<TemplateArgument> stated = [&] {
              switch (entry.type_argument_named) {
                case support::TypeArgumentNamed::kTheType:
                  return TemplateArgumentsOf(
                      unit, direct.type_arguments, direct.part);
                case support::TypeArgumentNamed::kTheCallSignature:
                  return std::vector<TemplateArgument>{CppCallSignature(
                      unit, FactoryType(entry, direct, result_type))};
              }
              throw InternalError("Direct call: unknown TypeArgumentNamed");
            }();
            callee.Named(
                ReceiverPlacement::kIntoArgumentList, f.scope, "::",
                OperationName{
                    .unit = &unit,
                    .identifier = f.identifier,
                    .arguments = stated,
                    .reached = NameReachedThrough::kAType});
          },
          // A method is called on something, so a call with no receiver
          // cannot be written.
          [&](const support::Method& m) {
            if (!callee.HasReceiver()) {
              throw InternalError(
                  "Direct call: the instance form of a runtime entry is "
                  "reached through the object it acts on, and this call names "
                  "none -- please report this as a bug");
            }
            const auto stated =
                TemplateArgumentsOf(unit, direct.type_arguments, direct.part);
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                OperationName{
                    .unit = &unit,
                    .identifier = m.identifier,
                    .arguments = stated,
                    .reached = NameReachedThrough::kAValue});
          },
          // A factory is called on the type it builds, so that type is no
          // template argument of its name: `T::FromBitstream(bits)`. One
          // generic over the type it builds is called at the type its callee
          // states, and one building a single type answers with it.
          [&](const support::StaticFactory& s) {
            const auto stated = TemplateArgumentsOf(unit, {}, direct.part);
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                CppType(unit, FactoryType(entry, direct, result_type)), "::",
                OperationName{
                    .unit = &unit,
                    .identifier = s.identifier,
                    .arguments = stated,
                    .reached = NameReachedThrough::kAType});
          },
          // A placement new-expression reaches an allocation function, and a
          // construction a constructor; no call reaches either.
          [](const support::AllocationFunction&) {
            throw InternalError(
                "Direct call: a call names an allocation function, which only "
                "a placement new-expression reaches -- please report this as "
                "a bug");
          },
          [](const support::ReservedPlacementForm&) {
            throw InternalError(
                "Direct call: a call names the reserved placement form, which "
                "only a placement new-expression reaches -- please report "
                "this as a bug");
          },
          [](const support::Constructor&) {
            throw InternalError(
                "Direct call: a call names a constructor, which only a "
                "construction reaches -- please report this as a bug");
          }},
      entry.declaration);
}

// The name of a callable this unit declares, by who declares it, which also
// decides where a receiver goes.
void WriteCallableCallee(
    const mir::CompilationUnit& unit, mir::CallableId callable,
    CallWriter& callee) {
  const mir::CallableDecl& decl = unit.callables.Get(callable);
  std::visit(
      Overloaded{
          // Qualified by the owning class, `obj.Base::f()`, or
          // `obj.::sv_unit_P::sv_class_c1_C::f()` for a class another unit
          // defines, found once
          // that unit's header is included. For a virtual method called
          // directly (LRM 8.15 `super`) that is what makes C++ skip virtual
          // dispatch; for any other method it changes nothing.
          [&](const mir::DeclaredByClass&) {
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                ClassCallablePath{.unit = &unit, .callable = callable});
          },
          // A base's construction on the object being constructed,
          // `(*self).Base::sv_construct(args)`, is qualified as a direct call
          // to a member is.
          [&](const mir::ConstructsClass&) {
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                ClassCallablePath{.unit = &unit, .callable = callable});
          },
          // A closure's body, as its type's call operator on the closure it
          // borrows, `c.sv_closure_3::operator()(x)`, or as the type's
          // function taking the box the closure was made in over,
          // `sv_closure_3::sv_call_once(box)`.
          [&](const mir::DeclaredByClosure& owner) {
            const MintedName name = CppClosureName(owner.closure);
            switch (mir::ClosureKindOf(unit.types, decl.code)) {
              case support::ClosureKind::kFn:
              case support::ClosureKind::kFnMut:
                callee.Named(
                    ReceiverPlacement::kIntoCalleeName, name, "::operator()");
                return;
              case support::ClosureKind::kFnOnce:
                callee.Named(
                    ReceiverPlacement::kIntoArgumentList, name,
                    "::", CppClosureCallOnceName());
                return;
            }
            throw InternalError("backend::cpp: unknown ClosureKind");
          },
          // A function of a unit's namespace is spelled as its reach says; a
          // foreign one's prototype is declared once in this artifact.
          [&](const mir::DeclaredByNamespace&) {
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                NamespaceCallablePath{.unit = &unit, .callable = callable});
          },
          // A method of a struct or a union, qualified by its type the way a
          // class method is: `v.::sv_unit_Pkg::s::IsBitIdentical(w)` on the
          // value it is asked of, `::sv_unit_Pkg::s::FromBitstream(b)` for a
          // question asked of the type. One handed its object as a reference to
          // a variable's storage, whose type needs the record complete, is the
          // function declared after the record, handed that reference first:
          // `::sv_unit_Pkg::sv_types::WalkRandom(r, p)`.
          [&](const mir::DeclaredByRecord& owner) {
            const mir::TypeDeclarationRef declaration =
                mir::RecordDeclarationOf(unit, owner.record);
            const RecordQualifiedName record =
                CppRecordQualifiedName(declaration.unit_name, declaration.path);
            const VerbatimName method =
                CppValueOperationMemberName(owner.answers);
            const std::optional<ReceiverSpelling> receiver =
                MemberReceiverOf(unit, decl.code);
            if (!receiver.has_value()) {
              callee.Named(
                  ReceiverPlacement::kIntoCalleeName, record, "::", method);
              return;
            }
            std::visit(
                Overloaded{
                    [&](const ReceiverFromThis&) {
                      callee.Named(
                          ReceiverPlacement::kIntoCalleeName, record,
                          "::", method);
                    },
                    [&](ReceiverAsParameter) {
                      callee.Named(
                          ReceiverPlacement::kIntoArgumentList, record,
                          "::", method);
                    },
                    [&](ReceiverOfNonMemberFunction) {
                      callee.Named(
                          ReceiverPlacement::kIntoArgumentList,
                          RecordNonMemberFunctionName{
                              .record = record, .method = method});
                    }},
                *receiver);
          }},
      unit.OwnerOf(callable));
}

// The name of a callee fixed at compile time: a callable of the unit, by who
// declares it, an entry of the runtime library, or an operation of a type.
void WriteDirectCallee(
    const ScopeView& view, const mir::Direct& direct, mir::TypeId result_type,
    CallWriter& callee) {
  std::visit(
      Overloaded{
          [&](const mir::CallableTarget& t) {
            WriteCallableCallee(view.Unit(), t.callable, callee);
          },
          [&](const support::BuiltinFn& id) {
            WriteEntryCallee(
                view, support::RuntimeEntryOf(id), direct, result_type, callee);
          },
          // A type's operation is a static function of the struct holding
          // the type's implementation of the library's traits, where it is
          // one of its items, handed the object first:
          // `sv_type_1a2b_impl::GetUnchecked(a, i)`; the free function built
          // for it, where MIR builds it for the type -- a container's or a
          // fixed-size array's own methods and language traits' items, a
          // tuple's operations -- named by the types it is instantiated at:
          // `sv_type_1a2b_dynamic_array_from_array_3c4d(a)`, declared in
          // every code file that calls it; and otherwise the type's default,
          // which its class declares, `S::DeclaredDefault()`. A run write
          // called on a designation within a write is the designation's own
          // write, handed that function: `d.AssignSlice<&sv_type_1a2b_...>(
          // start, v)`.
          [&](const mir::TypeOperationTarget& t) {
            if (mir::RunWrittenOnDesignation(
                    view.Unit(), view.Block(), direct) != nullptr) {
              if (!IsNonMemberBody(view.Unit(), t)) {
                throw InternalError(
                    "backend::cpp: a run written within a write is an "
                    "operation MIR builds no function for -- please report "
                    "this as a bug");
              }
              callee.Named(
                  ReceiverPlacement::kIntoCalleeName,
                  CppValueOperationMemberName(t.answers), "<&",
                  VerbatimName{.text = TypeFunctionName(view.Unit(), t)}, ">");
              return;
            }
            if (IsImplItem(view.Unit(), t)) {
              callee.Named(
                  ReceiverPlacement::kIntoArgumentList,
                  CppImplStruct{.unit = &view.Unit(), .type = t.type},
                  "::", CppImplItemName(t.answers));
              return;
            }
            if (IsNonMemberBody(view.Unit(), t)) {
              const std::string function = TypeFunctionName(view.Unit(), t);
              callee.Named(
                  ReceiverPlacement::kIntoArgumentList,
                  VerbatimName{.text = function});
              return;
            }
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                CppType(view.Unit(), t.type),
                "::", CppValueOperationMemberName(t.answers));
          },
          // One of another unit's bring-up entries:
          // `::sv_unit_P::sv_initialize_namespace_storage`.
          [&](const mir::ExternalBringUpTarget& t) {
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                CppNamespaceMemberScope(t.unit_name),
                "::", CppBringUpEntryName(t.entry));
          }},
      direct.target);
}

void WriteCallee(
    const ScopeView& view, const mir::CallExpr& call, mir::TypeId result_type,
    CallWriter& callee) {
  std::visit(
      Overloaded{
          [&](const mir::Direct& d) {
            WriteDirectCallee(view, d, result_type, callee);
          },
          [&](const mir::Indirect& i) { callee.Computed(i.code); },
          // The library's dispatch, told the introducer's table and the
          // behavior's member, handed the object first:
          // `lyra::runtime::Dispatch<B::sv_table, &B::sv_table::f>(obj, args)`;
          // for a behavior an interface introduced, the one finding
          // that interface's table among the object's.
          [&](const mir::Virtual& v) {
            if (view.Unit()
                    .GetClass(
                        mir::DeclaringClassOf(
                            view.Unit(), v.slot.introduced_by))
                    .is_interface) {
              callee.Named(
                  ReceiverPlacement::kIntoArgumentList,
                  CppInterfaceDispatchCallee{
                      .unit = &view.Unit(), .requirement = v.slot});
              return;
            }
            callee.Named(
                ReceiverPlacement::kIntoArgumentList,
                CppDispatchCallee{.unit = &view.Unit(), .behavior = v.slot});
          },
          // What a construction names comes from its result type, through the
          // type mapping.
          [&](const mir::Construct&) {
            callee.Named(
                ReceiverPlacement::kIntoCalleeName,
                CppConstructorName{.of = CppType(view.Unit(), result_type)});
          }},
      call.callee);
}

}  // namespace

void RenderCallExpr(
    const ScopeView& view, const mir::CallExpr& call, mir::TypeId result_type,
    TargetText& out) {
  CallWriter text(view, mir::CalleeReceiver(call.callee), out);
  WriteCallee(view, call, result_type, text);
  text.Arguments(call.arguments);
}

void RenderStructuralCall(
    const ScopeView& view, support::BuiltinFn fn, mir::TypeId result_type,
    TargetText& out) {
  CallWriter text(view, std::nullopt, out);
  WriteEntryCallee(
      view, support::RuntimeEntryOf(fn), mir::Direct{.target = fn}, result_type,
      text);
  text.Arguments({});
}

}  // namespace lyra::backend::cpp
