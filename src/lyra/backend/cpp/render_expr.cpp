#include "lyra/backend/cpp/render_expr.hpp"

#include <algorithm>
#include <array>
#include <charconv>
#include <cmath>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/backend/cpp/naming.hpp"
#include "lyra/backend/cpp/precedence.hpp"
#include "lyra/backend/cpp/render_call.hpp"
#include "lyra/backend/cpp/render_constant.hpp"
#include "lyra/backend/cpp/render_stmt.hpp"
#include "lyra/backend/cpp/render_type.hpp"
#include "lyra/backend/cpp/scope_view.hpp"
#include "lyra/backend/cpp/string_literal.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/support/float_width.hpp"

namespace lyra::backend::cpp {

namespace {

auto LookupLocalName(const ScopeView& view, const mir::LocalRef& ref)
    -> MintedName {
  // Every local is named the same way, the receiver `self` included.
  return CppLocalName(view.Code().named_locals, ref.var);
}

// The C++ token for an operator this target applies to two values.
auto BinaryOpToken(mir::BinaryOp op) -> std::string_view {
  switch (op) {
    case mir::BinaryOp::kAdd:
      return "+";
    case mir::BinaryOp::kSub:
      return "-";
    case mir::BinaryOp::kMul:
      return "*";
    case mir::BinaryOp::kDiv:
      return "/";
    case mir::BinaryOp::kMod:
      return "%";
    case mir::BinaryOp::kBitwiseAnd:
      return "&";
    case mir::BinaryOp::kBitwiseOr:
      return "|";
    case mir::BinaryOp::kBitwiseXor:
      return "^";
    case mir::BinaryOp::kEquality:
      return "==";
    case mir::BinaryOp::kInequality:
      return "!=";
    case mir::BinaryOp::kLessThan:
      return "<";
    case mir::BinaryOp::kLessEqual:
      return "<=";
    case mir::BinaryOp::kGreaterThan:
      return ">";
    case mir::BinaryOp::kGreaterEqual:
      return ">=";
    case mir::BinaryOp::kLogicalAnd:
      return "&&";
    case mir::BinaryOp::kLogicalOr:
      return "||";
    case mir::BinaryOp::kShl:
      return "<<";
    case mir::BinaryOp::kShr:
      return ">>";
  }
  throw InternalError("BinaryOpToken: unknown MIR BinaryOp");
}

auto UnaryOpToken(mir::UnaryOp op) -> std::string_view {
  switch (op) {
    case mir::UnaryOp::kMinus:
      return "-";
    case mir::UnaryOp::kBitwiseNot:
      return "~";
    case mir::UnaryOp::kLogicalNot:
      return "!";
  }
  throw InternalError("UnaryOpToken: unknown MIR UnaryOp");
}

auto BinaryPrecedence(mir::BinaryOp op) -> Precedence {
  switch (op) {
    case mir::BinaryOp::kMul:
    case mir::BinaryOp::kDiv:
    case mir::BinaryOp::kMod:
      return Precedence::kMultiplicative;
    case mir::BinaryOp::kAdd:
    case mir::BinaryOp::kSub:
      return Precedence::kAdditive;
    case mir::BinaryOp::kShl:
    case mir::BinaryOp::kShr:
      return Precedence::kShift;
    case mir::BinaryOp::kLessThan:
    case mir::BinaryOp::kLessEqual:
    case mir::BinaryOp::kGreaterThan:
    case mir::BinaryOp::kGreaterEqual:
      return Precedence::kRelational;
    case mir::BinaryOp::kEquality:
    case mir::BinaryOp::kInequality:
      return Precedence::kEquality;
    case mir::BinaryOp::kBitwiseAnd:
      return Precedence::kBitwiseAnd;
    case mir::BinaryOp::kBitwiseXor:
      return Precedence::kBitwiseXor;
    case mir::BinaryOp::kBitwiseOr:
      return Precedence::kBitwiseOr;
    case mir::BinaryOp::kLogicalAnd:
      return Precedence::kLogicalAnd;
    case mir::BinaryOp::kLogicalOr:
      return Precedence::kLogicalOr;
  }
  throw InternalError("BinaryPrecedence: unknown MIR BinaryOp");
}

// The operand of a prefix operator has to be postfix, not just prefix: `-(-1)`
// written as `--1` would be a decrement.
void RenderUnaryExpr(
    const ScopeView& view, const mir::UnaryExpr& u, Precedence at_least,
    TargetText& out) {
  const Enclosure enclosure(out, Precedence::kPrefix, at_least);
  Write(
      view, out, UnaryOpToken(u.op),
      Operand{.expr = u.operand, .at_least = Precedence::kPostfix});
}

void RenderBinaryExpr(
    const ScopeView& view, const mir::BinaryExpr& b, Precedence at_least,
    TargetText& out) {
  const Precedence level = BinaryPrecedence(b.op);
  const Enclosure enclosure(out, level, at_least);
  Write(
      view, out, Operand{.expr = b.lhs, .at_least = level}, " ",
      BinaryOpToken(b.op), " ",
      Operand{.expr = b.rhs, .at_least = TighterThan(level)});
}

// The machine boolean `expr` is written as, where it is one.
auto WrittenBoolean(const ScopeView& view, mir::ExprId expr)
    -> std::optional<bool> {
  const auto* literal =
      std::get_if<mir::MachineBoolLiteral>(&view.Expr(expr).data);
  return literal != nullptr ? std::optional{literal->value} : std::nullopt;
}

// `c ? a : b`. The else arm can be another conditional without parentheses,
// `c1 ? a : c2 ? b : d`, so a long chain stays flat; only the condition needs a
// tighter form.
//
// A selection that answers `true` where its condition holds, or `false` where
// it does not, is the short-circuit operator of the same meaning, `c || b` and
// `c && a`, and is written as one. A search through several hundred conditions
// is a chain of exactly those, and a compiler that folds each link of a
// boolean chain into the operator spends memory in the cube of its depth doing
// it (GCC 13 takes 3 GB for 320 links and nothing measurable for the
// operators); the operands of one operator are written side by side, so the
// chain is as shallow as its text.
void RenderConditionalExpr(
    const ScopeView& view, const mir::ConditionalExpr& c, Precedence at_least,
    TargetText& out) {
  if (WrittenBoolean(view, c.then_value) == true) {
    const Enclosure enclosure(out, Precedence::kLogicalOr, at_least);
    Write(
        view, out,
        Operand{.expr = c.condition, .at_least = Precedence::kLogicalOr},
        " || ",
        Operand{.expr = c.else_value, .at_least = Precedence::kLogicalOr});
    return;
  }
  if (WrittenBoolean(view, c.else_value) == false) {
    const Enclosure enclosure(out, Precedence::kLogicalAnd, at_least);
    Write(
        view, out,
        Operand{.expr = c.condition, .at_least = Precedence::kLogicalAnd},
        " && ",
        Operand{.expr = c.then_value, .at_least = Precedence::kLogicalAnd});
    return;
  }
  const Enclosure enclosure(out, Precedence::kAssignment, at_least);
  Write(
      view, out,
      Operand{.expr = c.condition, .at_least = Precedence::kLogicalOr}, " ? ",
      c.then_value, " : ",
      Operand{.expr = c.else_value, .at_least = Precedence::kAssignment});
}

// C++ cast notation converts among every pair a cast joins by itself, so
// naming the destination is the whole of it, `(T)x`, once every class it
// passes between is defined. It is a prefix form: in `(T)x->m` the `->`
// applies to `x`, so a position like that gets `((T)x)->m`.
void RenderCastExpr(
    const ScopeView& view, const mir::Expr& expr, mir::ExprId operand,
    Precedence at_least, TargetText& out) {
  const Enclosure enclosure(out, Precedence::kPrefix, at_least);
  Write(
      out, "(",
      CppCastType{
          .to = CppType(view.Unit(), expr.type),
          .from = CppType(view.Unit(), view.Expr(operand).type)},
      ")");
  Write(view, out, Operand{.expr = operand, .at_least = Precedence::kPostfix});
}

// A field as the class declaring it names it, `C::x`. Its name is built from
// the slot and the name the class gave the field, which a class another unit
// defines declares here as that unit published it, so both build it alike.
void WriteQualifiedField(
    TargetText& out, const mir::CompilationUnit& unit,
    const mir::ClassFieldTarget& field) {
  Write(
      out, CppClassRef(unit, field.owner),
      "::", CppFieldName(unit.GetClass(field.owner).named_fields, field.slot));
}

void RenderFieldAccessExpr(
    const ScopeView& view, const mir::FieldAccessExpr& m, TargetText& out) {
  WriteMemberReceiver(view, out, m.receiver);
  std::visit(
      Overloaded{
          // Qualified by the declaring class, `obj.Base::x`: a derived class
          // may declare its own `x` beside the base's, and which one the
          // access means was settled by the source, not by the receiver's
          // type (LRM 8.14).
          [&](const mir::ClassFieldTarget& t) {
            WriteQualifiedField(out, view.Unit(), t);
          },
          [&](const mir::ClosureFieldTarget& t) {
            Write(out, CppClosureCaptureName(t.slot));
          },
          // `p.template Component<2>()`: the position is a template argument
          // of the member, so the call is written with `template`.
          [&](const mir::ComponentFieldTarget& t) {
            std::visit(
                Overloaded{
                    [&](ComponentByAccessor) {
                      Write(
                          out, "template ", CppTupleComponentAccessor(), "<",
                          t.position.value, ">()");
                    },
                    [&](ComponentByMemberName) {
                      Write(out, CppCStructMemberName(t.position.value));
                    }},
                ComponentSpellingAsCpp(
                    view.Unit(), view.Expr(m.receiver).type));
          },
          [](const mir::TagCheckedMemberTarget&) {
            throw InternalError(
                "render: a member of a tagged union still owes its check of "
                "the tag, which a legalized unit has stated -- please report "
                "this as a bug");
          }},
      m.field);
}

// The bits a slice names, taken by `taken` -- their view, or their read --
// around what they are taken on and where they start. What they are taken on
// is the view of the bits a slice before it names, where it is one, so a
// select of a select is one place.
void WriteSlice(
    const ScopeView& view, TargetText& out, const mir::SliceExpr& slice,
    const auto& taken) {
  if (slice.required_tag.has_value()) {
    throw InternalError(
        "render: a member of a tagged union still owes its check of the tag, "
        "which a legalized unit has stated -- please report this as a bug");
  }
  Write(out, taken, "(");
  const mir::Expr& receiver = view.Expr(slice.receiver);
  if (const auto* outer = std::get_if<mir::SliceExpr>(&receiver.data)) {
    WriteSlice(
        view, out, *outer,
        CppBitsView{.part = CppType(view.Unit(), receiver.type)});
  } else {
    Write(view, out, slice.receiver);
  }
  Write(view, out, ", ", slice.start, ")");
}

// A reference is a name, or a scope and a name, `C::x`; the kinds differ only
// in which table the name comes from.
void RenderReferenceExpr(
    const ScopeView& view, const mir::ReferenceExpr& reference,
    TargetText& out) {
  if (const auto* local = std::get_if<mir::LocalRef>(&reference.target)) {
    Write(out, LookupLocalName(view, *local));
    return;
  }
  if (const auto* constant = std::get_if<mir::ConstantRef>(&reference.target)) {
    WriteConstantReference(
        view.Unit(), view.Linkage(), view.Report(), constant->constant, out);
    return;
  }
  WriteNamedEntity(view.Unit(), reference.target, out);
}

}  // namespace

void WriteNamedEntity(
    const mir::CompilationUnit& unit, const mir::ReferenceTarget& target,
    TargetText& out) {
  const auto named_where_written = [] {
    throw InternalError(
        "backend::cpp: a local or a constant is named as an entity of no text "
        "-- please report this as a bug");
  };
  std::visit(
      Overloaded{
          [&](const mir::LocalRef&) { named_where_written(); },
          [&](const mir::ConstantRef&) { named_where_written(); },
          [&](const mir::StaticDataRef& r) {
            Write(
                out, CppStaticDatumRef{
                         .unit = &unit, .key = unit.static_data.Get(r.data)});
          },
          // A cell the class's declaration lists is a member of its class (LRM
          // 8.9, 6.21); a cell the class keeps for its own bodies is a member
          // of the class's own part, which only its unit's code reads.
          [&](const mir::StaticPropertyRef& r) {
            const mir::Class& owner_cls = unit.GetClass(r.owner);
            const ClassPath owner = CppClassPath(unit, r.owner);
            if (IsKeptForItsBodies(owner_cls.named_static_properties, r.prop)) {
              Write(out, ClassDetailPath{.of = owner}, "::");
            } else {
              Write(out, owner, "::");
            }
            Write(
                out,
                CppStaticPropertyName(
                    owner_cls.named_static_properties, r.prop),
                ".", CppNoDestructorMember());
          },
          // Qualified by the unit's namespace even inside that unit, because
          // inside a class a member of the same name would be found first.
          [&](const mir::StaticVariableRef& r) {
            Write(
                out,
                CppNamespaceMemberScope(
                    mir::DefiningUnitOf(
                        unit,
                        unit.static_variables.Get(r.variable).defining_unit)),
                "::",
                CppStaticVariableName(unit.named_static_variables, r.variable),
                ".", CppNoDestructorMember());
          },
          [&](const mir::FunctionRef& r) {
            std::visit(
                Overloaded{
                    [&](const mir::DeclaredByClass&) {
                      Write(
                          out, ClassCallablePath{
                                   .unit = &unit, .callable = r.callable});
                    },
                    // `::sv_unit_P::sv_body_3`, as a call names it.
                    [&](const mir::DeclaredByNamespace&) {
                      Write(
                          out, NamespaceCallablePath{
                                   .unit = &unit, .callable = r.callable});
                    },
                    [](const mir::ConstructsClass&) {
                      throw InternalError(
                          "backend::cpp: the address of a class's "
                          "construction is taken -- please report this as a "
                          "bug");
                    },
                    [](const mir::DeclaredByClosure&) {
                      throw InternalError(
                          "backend::cpp: the address of a closure's body is "
                          "taken -- please report this as a bug");
                    },
                    [](const mir::DeclaredByRecord&) {
                      throw InternalError(
                          "backend::cpp: the address of a record's method is "
                          "taken -- please report this as a bug");
                    }},
                unit.OwnerOf(r.callable));
          },
          // `&B::sv_entry_f`.
          [&](const mir::DispatchEntryRef& r) {
            Write(
                out, "&",
                CppClassPath(unit, mir::DeclaringClassOf(unit, r.method)),
                "::", CppDispatchEntryName(unit, r.method));
          },
          // `(lyra::abi::ErasedEntry)(lyra::runtime::MethodEntry<&C::f>::kCode)`.
          [&](const mir::MethodRef& r) {
            Write(
                out, "(", CppType(unit, mir::ErasedFunction(unit.types)), ")(",
                CppMethodEntry{
                    .of = CppClassRef(unit, r.of),
                    .method = CppMethodMemberName(r.name)},
                ")");
          },
          // `C::x.value`, which needs the class defined.
          [&](const mir::NamedStaticPropertyRef& r) {
            Write(
                out, CppBaseClass{.of = CppClassRef(unit, r.of)},
                "::", CppQualifiedVariableName(r.name), ".",
                CppNoDestructorMember());
          },
          [&](const mir::BringUpRef& r) {
            Write(
                out, "&", CppNamespaceMemberScope(r.unit_name),
                "::", CppBringUpEntryName(r.entry));
          },
          // `&lyra::runtime::CreateObjectOf<C>`.
          [&](const mir::CreationRef& r) {
            Write(out, "&", CppObjectCreator{.of = CppClassRef(unit, r.of)});
          },
          // `&lyra::runtime::EndObjectOf<C>`.
          [&](const mir::DestructorRef& r) {
            Write(out, "&", CppObjectEnd{.of = CppClassRef(unit, r.of)});
          },
          // `&C::sv_methods`.
          [&](const mir::DispatchTableRef& r) {
            Write(
                out, "&", CppClassPath(unit, r.of),
                "::", CppDispatchTableName());
          },
          // `&C::sv_methods_0`, the class's table for the interface.
          [&](const mir::InterfaceTableRef& r) {
            const std::vector<mir::InterfaceTable>& tables =
                unit.GetClass(r.of).interface_tables;
            const auto row = std::ranges::find_if(
                tables, [&](const mir::InterfaceTable& table) {
                  return table.of == r.iface;
                });
            if (row == tables.end()) {
              throw InternalError(
                  "backend::cpp: a table names an interface its class "
                  "does not implement -- please report this as a bug");
            }
            Write(
                out, "&", CppClassPath(unit, r.of), "::",
                CppInterfaceTableName(
                    static_cast<std::uint32_t>(row - tables.begin())));
          },
          [&](const mir::ExternalObjectEntryRef& r) {
            Write(
                out, CppBodyScope(r.unit_name, r.body_name),
                "::", CppObjectEntryName(r.object));
          }},
      target);
}

namespace {

// A new-expression. A value is formed in the storage `new` allocates, which C++
// guarantees where it is a value of the type allocated
// ([dcl.init.general]/16.6.1), whatever that type's constructors. It is
// written `::new`, so the allocation function is found in the global scope
// only and never among the allocated type's own members ([expr.new]): the one
// MIR states is the heap's, or the library's for the placement arguments. An
// object's initializer is its construction, whose arguments the library
// function creating the object hands its constructor once the object exists
// whole and is of its class. Machine data allocated with no initializer is
// `::new T`, which leaves it with no value ([dcl.init.general]/7).
void RenderNewExpr(
    const ScopeView& view, const mir::NewExpr& n, mir::TypeId owner,
    Precedence at_least, TargetText& out) {
  if (!n.initializer.has_value()) {
    const mir::TypeId allocated = *mir::AllocatedType(view.Unit().types, owner);
    if (!view.Unit().types.Get(allocated).Is<mir::ObjectType>()) {
      Write(
          view, out, CppNewOwner{.of = CppType(view.Unit(), owner)}, "(::new ",
          CppType(view.Unit(), allocated), ")");
      return;
    }
    Write(
        view, out,
        CppUnconstructedObject{.built = CppType(view.Unit(), allocated)});
    return;
  }
  const mir::Expr& initializer = view.Expr(*n.initializer);
  const CppType built = CppType(view.Unit(), initializer.type);
  // A placement form is C++'s own, `::new (args) T(init)`, a unary
  // expression: C++ finds the allocation function by the types of the
  // arguments and hands it the size of `T`, and its alignment where `T` is
  // over-aligned ([expr.new]), and those arguments find the one the node
  // names: the library's definition of that function, or, for one address,
  // the standard's reserved `operator new(std::size_t, void*)`.
  if (n.placement.has_value()) {
    const Enclosure enclosure(out, Precedence::kPrefix, at_least);
    out += "::new (";
    WriteCommaSeparated(view, out, n.placement->arguments);
    Write(view, out, ") ", built, "(", *n.initializer, ")");
    return;
  }
  if (!view.Unit().types.Get(initializer.type).Is<mir::ObjectType>()) {
    Write(
        view, out, CppNewOwner{.of = CppType(view.Unit(), owner)}, "(::new ",
        built, "(", *n.initializer, "))");
    return;
  }
  const auto* construction = std::get_if<mir::CallExpr>(&initializer.data);
  if (construction == nullptr) {
    throw InternalError(
        "backend::cpp: an object a new-expression creates is initialized only "
        "by its constructor -- please report this as a bug");
  }
  Write(
      view, out,
      CppObjectCreation{.of = CppType(view.Unit(), owner), .built = built});
  for (const mir::ExprId argument : construction->arguments) {
    Write(view, out, ", ", argument);
  }
  out += ")";
}

// `target = value`. The target always renders as a C++ lvalue. A write yields
// nothing, so it stands only where a statement does and never needs
// parentheses.
void RenderAssignExpr(
    const ScopeView& view, const mir::AssignExpr& a, TargetText& out) {
  const mir::Expr& target_expr = view.Expr(a.target);
  if (const auto* bits = std::get_if<mir::SliceExpr>(&target_expr.data)) {
    WriteSlice(
        view, out, *bits,
        CppBitsView{.part = CppType(view.Unit(), target_expr.type)});
    Write(view, out, " = ", a.value);
    return;
  }
  const Operand target{.expr = a.target, .at_least = Precedence::kPrefix};
  Write(view, out, target, " = ", a.value);
}

// The value a closure construction gives one field. The values are listed in
// evaluation order, not field order, so each is found by the field it names.
auto FieldInitValue(
    const std::vector<mir::FieldInit>& inits, mir::FieldId field)
    -> mir::ExprId {
  for (const mir::FieldInit& init : inits) {
    if (init.target == field) return init.value;
  }
  throw InternalError(
      "FieldInitValue: the construction supplies no value for a field it "
      "declares -- please report this as a bug");
}

// C++ has no block expression, so one is a lambda called where it is written,
// in parentheses: `([&] { steps; return value; }())`. The parentheses make it
// one primary expression wherever it stands, as GCC writes its statement
// expression `({ ... })`: where a declaration may stand, clang before release
// 21 reads a `*` or `&` followed by the lambda's `[` as the start of a
// declarator, and the host compiler is whichever one the user has. Capturing by
// reference is safe because it runs immediately. MIR allows no `return` among
// the steps, so the only `return` inside is the one that yields the value. A
// block with no steps is its value written in place: the lambda would return
// it by value, copying an aggregate on every evaluation, and every arm of a
// chain of selections stands in such a block, so wrapping each would nest the
// text a lambda per link.
void RenderBlockExpr(
    const ScopeView& view, const mir::BlockExpr& block, mir::TypeId type,
    Precedence at_least, TargetText& out) {
  const ScopeView body_view =
      view.WithBlock(view.Block().child_scopes.Get(block.scope));
  if (body_view.Block().root_stmts.empty()) {
    Write(body_view, out, Operand{.expr = block.value, .at_least = at_least});
    return;
  }
  // The lambda answers the block's own type, so a block yielding a reference
  // answers the reference rather than a copy of what it refers to. A block
  // yielding nothing ends with its last step, which C++ may give a value of
  // its own that a lambda answering nothing cannot return.
  const bool yields_nothing = type == view.Unit().builtins.void_type;
  Write(out, "([&]() -> ", CppType(view.Unit(), type), " ");
  WriteBody(out, [&] {
    RenderBlockStatements(body_view, out);
    out.OpenLine();
    Write(body_view, out, yields_nothing ? "" : "return ", block.value, ";\n");
  });
  out += "())";
}

// A closure value is its type built from its captures in the type's member
// order, `sv_closure_<n>{{}, init, ...}`, each made where the closure keeps it.
// The part the library keeps leads the type and follows from it, so the list
// gives it nothing.
void RenderClosureExpr(
    const ScopeView& view, const mir::ClosureExpr& construct, TargetText& out) {
  const mir::ClosureDecl& decl = view.Unit().GetClosure(construct.closure);
  Write(out, CppClosureName(construct.closure), "{{}");
  for (const mir::FieldId field : decl.field_order) {
    Write(view, out, ", ", FieldInitValue(construct.field_inits, field));
  }
  out += "}";
}

// A tagged union is built by its type's constructor, told the member it holds
// and handed a function answering that member's value:
//
//   u_t(kMemberIndex<I>, [&]() -> M { return v; })
//
// What a function answers is made where its caller keeps it, while a parameter
// is an object of its own, so the member is made once, in the union.
void RenderTaggedUnionExpr(
    const ScopeView& view, const mir::TaggedUnionExpr& built, mir::TypeId type,
    TargetText& out) {
  Write(
      view, out, CppType(view.Unit(), type), "(",
      CppTaggedUnionMemberTag{.member = built.member}, ", [&]() -> ",
      CppType(view.Unit(), view.Expr(built.value).type), " { return ",
      built.value, "; })");
}

// The type is always written: a bare `{parts}` as an argument or inside
// another literal would be read as whatever type that position expects.
void RenderComposite(
    const ScopeView& view, mir::TypeId type, std::span<const mir::ExprId> parts,
    TargetText& out) {
  WriteInitList(out, CppType(view.Unit(), type), [&] {
    WriteCommaSeparated(view, out, parts);
  });
}

void RenderDerefExpr(
    const ScopeView& view, const mir::DerefExpr& d, TargetText& out) {
  WriteDeref(
      out, view.Unit(), view.Expr(d.pointer).type, [&](Precedence at_least) {
        Write(view, out, Operand{.expr = d.pointer, .at_least = at_least});
      });
}

// How a float literal is written so it reads back exactly: the fewest digits
// that round-trip the width (9 for 32-bit, 17 for 64-bit), and an `f` suffix
// to keep a 32-bit one single precision.
struct FloatSpelling {
  int digits;
  std::string_view suffix;
};

auto FloatSpellingOf(support::FloatWidth width) -> FloatSpelling {
  switch (width) {
    case support::FloatWidth::k32:
      return {.digits = 9, .suffix = "f"};
    case support::FloatWidth::k64:
      return {.digits = 17, .suffix = ""};
  }
  throw InternalError("FloatSpellingOf: unknown FloatWidth");
}

// A value with its sign bit set is written with a leading minus, which makes it
// a prefix form rather than a literal.
void RenderFloatingLiteral(
    double value, support::FloatWidth width, Precedence at_least,
    TargetText& out) {
  const Enclosure enclosure(
      out, std::signbit(value) ? Precedence::kPrefix : Precedence::kPostfix,
      at_least);
  const FloatSpelling spelling = FloatSpellingOf(width);
  std::array<char, 64> room{};
  const std::to_chars_result converted = std::to_chars(
      std::to_address(room.begin()), std::to_address(room.end()), value,
      std::chars_format::general, spelling.digits);
  if (converted.ec != std::errc{}) {
    throw InternalError(
        "RenderFloatingLiteral: a float did not fit the room kept for "
        "writing one -- please report this as a bug");
  }
  const std::string_view body(std::to_address(room.begin()), converted.ptr);
  out += body;
  // The general form drops a trailing decimal point, which the C++ lexer
  // rejects before a suffix, so a whole number gets one back.
  if (body.find_first_of(".eE") == std::string_view::npos) {
    out += ".0";
  }
  out += spelling.suffix;
}

}  // namespace

void WriteFloatingValue(
    const mir::CompilationUnit& unit, mir::TypeId type, double value,
    Precedence at_least, TargetText& out) {
  const mir::Type& held = unit.types.Get(type);
  if (const auto* machine = held.As<mir::MachineFloatType>()) {
    RenderFloatingLiteral(value, machine->width, at_least, out);
    return;
  }
  Write(out, CppConstructorName{.of = CppType(unit, type)}, "(");
  RenderFloatingLiteral(
      value, held.Get<mir::RealType>().width, Precedence::kAssignment, out);
  out += ")";
}

void WriteType(const ScopeView& view, TargetText& out, mir::TypeId type) {
  Write(out, CppType(view.Unit(), type));
}

void WriteMemberReceiver(
    const ScopeView& view, TargetText& out, mir::ExprId object) {
  if (const auto* through =
          std::get_if<mir::DerefExpr>(&view.Expr(object).data)) {
    WriteArrowAccess(
        out, view.Unit(), view.Expr(through->pointer).type,
        [&](Precedence at_least) {
          Write(
              view, out,
              Operand{.expr = through->pointer, .at_least = at_least});
        });
    return;
  }
  // An operator form binds less tightly than a member access, so as an object
  // it would be enclosed, and a run alternating the two -- `a ^ b ~^ c ^ d`,
  // where one is an operator here and the other a member function -- nests a
  // level per turn. The operator is the member function its first operand's
  // type declares it as ([over.match.oper]), and called as one it is a member
  // access itself, reached on that operand in turn.
  if (const auto* unary =
          std::get_if<mir::UnaryExpr>(&view.Expr(object).data)) {
    WriteMemberReceiver(view, out, unary->operand);
    Write(out, "operator", UnaryOpToken(unary->op), "().");
    return;
  }
  if (const auto* binary =
          std::get_if<mir::BinaryExpr>(&view.Expr(object).data)) {
    WriteMemberReceiver(view, out, binary->lhs);
    Write(
        view, out, "operator", BinaryOpToken(binary->op), "(", binary->rhs,
        ").");
    return;
  }
  Write(
      view, out, Operand{.expr = object, .at_least = Precedence::kPostfix},
      ".");
}

void WriteMemberPointer(
    TargetText& out, const mir::CompilationUnit& unit,
    const mir::ClassFieldTarget& property) {
  out += "&";
  WriteQualifiedField(out, unit, property);
}

void WriteCommaSeparated(
    const ScopeView& view, TargetText& out,
    std::span<const mir::ExprId> operands) {
  WriteSeparated(out, operands, ", ", [&](mir::ExprId operand) {
    Write(view, out, operand);
  });
}

void RenderExpr(
    const ScopeView& view, const mir::Expr& expr, Precedence at_least,
    TargetText& out) {
  const diag::ApplySpanId from = view.WritingFrom(expr.span);
  std::visit(
      Overloaded{
          [&](const mir::StringLiteral& s) {
            WriteCStringLiteral(s.value, out);
          },
          [&](const mir::NullLiteral&) {
            auto spelling = NullSpellingAsCpp(view.Unit(), expr.type);
            if (!spelling) {
              view.Refuse(std::move(spelling.error()));
              return;
            }
            WriteNull(out, view.Unit(), *spelling);
          },
          [&](const mir::MachineBoolLiteral& b) {
            out += b.value ? "true" : "false";
          },
          [&](const mir::FloatingLiteral& f) {
            WriteFloatingValue(view.Unit(), expr.type, f.value, at_least, out);
          },
          [&](const mir::MachineIntLiteral& h) {
            const CppMachineIntLiteral literal{
                .value = h.value,
                .signedness = view.Unit()
                                  .types.Get(expr.type)
                                  .Get<mir::MachineIntType>()
                                  .signedness};
            const Enclosure enclosure(out, PrecedenceOf(literal), at_least);
            Write(out, literal);
          },
          [&](const mir::ReferenceExpr& r) {
            RenderReferenceExpr(view, r, out);
          },
          [&](const mir::UnaryExpr& u) {
            RenderUnaryExpr(view, u, at_least, out);
          },
          [&](const mir::BinaryExpr& b) {
            RenderBinaryExpr(view, b, at_least, out);
          },
          [&](const mir::CastExpr& c) {
            RenderCastExpr(view, expr, c.operand, at_least, out);
          },
          [&](const mir::ConditionalExpr& c) {
            RenderConditionalExpr(view, c, at_least, out);
          },
          [&](const mir::BlockExpr& b) {
            RenderBlockExpr(view, b, expr.type, at_least, out);
          },
          [&](const mir::AssignExpr& a) { RenderAssignExpr(view, a, out); },
          [&](const mir::CallExpr& call) {
            RenderCallExpr(view, call, expr.type, out);
          },
          [&](const mir::NewExpr& n) {
            RenderNewExpr(view, n, expr.type, at_least, out);
          },
          [&](const mir::DerefExpr& d) { RenderDerefExpr(view, d, out); },
          [&](const mir::AddressOfExpr& a) {
            const Enclosure enclosure(out, Precedence::kPrefix, at_least);
            Write(
                view, out, "&",
                Operand{.expr = a.operand, .at_least = Precedence::kPostfix});
          },
          // A C++ reference binds to what it is initialized from, a temporary
          // included ([dcl.init.ref]), so the operand is the whole spelling.
          [&](const mir::BorrowExpr& b) {
            Write(view, out, Operand{.expr = b.operand, .at_least = at_least});
          },
          [&](const mir::MoveExpr& m) {
            Write(view, out, "std::move(", m.operand, ")");
          },
          // C++ reads an lvalue where a value is wanted ([conv.lval]), so a
          // read is the place's own spelling.
          [&](const mir::CopyExpr& c) {
            Write(view, out, Operand{.expr = c.place, .at_least = at_least});
          },
          [&](const mir::DiscriminantExpr& d) {
            Write(
                view, out,
                Operand{.expr = d.tagged, .at_least = Precedence::kPostfix},
                ".", CppDiscriminantAccessor(), "()");
          },
          [&](const mir::FieldAccessExpr& m) {
            RenderFieldAccessExpr(view, m, out);
          },
          // Bits stand where they are read as the value they hold, as clang's
          // `EmitLoadOfLValue` loads a bit-field; only an assignment's target
          // and a slice taken on them name the view of them itself.
          // C++'s subscript of an array ([expr.sub]).
          [&](const mir::IndexExpr& m) {
            Write(
                view, out,
                Operand{.expr = m.receiver, .at_least = Precedence::kPostfix},
                "[", m.index, "]");
          },
          [&](const mir::SliceExpr& m) {
            WriteSlice(
                view, out, m,
                CppBitsRead{.part = CppType(view.Unit(), expr.type)});
          },
          [&](const mir::ClosureExpr& cl) { RenderClosureExpr(view, cl, out); },
          [&](const mir::CompositeExpr& c) {
            RenderComposite(view, expr.type, c.parts, out);
          },
          [&](const mir::TaggedUnionExpr& u) {
            RenderTaggedUnionExpr(view, u, expr.type, out);
          },
          [&](const mir::AwaitExpr& a) {
            const Enclosure enclosure(out, Precedence::kPrefix, at_least);
            Write(
                view, out, "co_await ",
                Operand{.expr = a.execution, .at_least = Precedence::kPostfix});
          },
          [&](const mir::WaitExpr& w) {
            const Enclosure enclosure(out, Precedence::kPrefix, at_least);
            Write(
                view, out, "co_await ",
                Operand{.expr = w.wait, .at_least = Precedence::kPostfix});
          },
      },
      expr.data);
}

}  // namespace lyra::backend::cpp
