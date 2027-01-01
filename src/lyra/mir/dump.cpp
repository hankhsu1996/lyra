#include "lyra/mir/dump.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_body_ordinal.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/callable_table.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/foreign_linkage.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_data_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::mir {

namespace {

// What a dump calls one body: the name its owner answers it by, or what it is
// where nothing names it. A body the compiler synthesized has no name to print,
// and printing its position is what a reader can match against the arena.
auto CallableLabel(std::span<const NamedCallable> named, CallableId body)
    -> std::string {
  const std::optional<std::string_view> name = NameOf(named, body);
  return name.has_value() ? std::string{*name}
                          : std::format("<synthesized {}>", body.value);
}

// One plane of a constant's bits, most significant word first, so the text
// reads the way the value is written in source.
auto FormatWords(std::span<const std::uint64_t> words) -> std::string {
  std::string text;
  for (std::size_t i = words.size(); i > 0; --i) {
    text += std::format("{}{:016x}", text.empty() ? "" : "_", words[i - 1U]);
  }
  return text.empty() ? "0" : text;
}

auto FormatBits(const IntegralConstant& value) -> std::string {
  std::string text = std::format("'h{}", FormatWords(value.value_words));
  if (!value.state_words.empty()) {
    text += std::format(" x/z'h{}", FormatWords(value.state_words));
  }
  return text;
}

auto BreakLabelSuffix(std::optional<LabelId> label) -> std::string {
  return label.has_value() ? std::format(" break_label={}", label->value) : "";
}

auto FormatExprList(std::span<const ExprId> ids) -> std::string {
  std::string text;
  for (const ExprId id : ids) {
    if (!text.empty()) {
      text += ", ";
    }
    text += std::format("Expr[{}]", id.value);
  }
  return text;
}

auto FormatObjectOfBody(const ObjectOfBody& object) -> std::string {
  return std::visit(
      Overloaded{
          [](const RootObject&) { return std::string{}; },
          [](BlockBodyOrdinal block) {
            return std::format(" block={}", block.value);
          },
          [](const StaticsObject& statics) {
            return std::format(
                " statics={}", support::DisplayOf(statics.class_path));
          }},
      object);
}

auto FormatClass(ClassId cls) -> std::string {
  return std::format("Class[{}]", cls.value);
}

auto FormatField(const ClassFieldTarget& t) -> std::string {
  return std::format("{}::Field[{}]", FormatClass(t.owner), t.slot.value);
}

auto FormatField(const ClosureFieldTarget& t) -> std::string {
  return std::format("Closure[{}]::Field[{}]", t.owner.value, t.slot.value);
}

auto FormatField(const ComponentFieldTarget& t) -> std::string {
  return std::format("Component[{}]", t.position.value);
}

auto FormatField(const TagCheckedMemberTarget& t) -> std::string {
  return std::format("TagCheckedMember[{}]", t.position.value);
}

auto FormatCallPart(const CallPart& part) -> std::string {
  return std::visit(
      Overloaded{
          [](base::ComponentIndex position) {
            return std::format("{}", position.value);
          },
          [](const ClassFieldTarget& t) { return FormatField(t); },
          [](const TagCheckedMemberTarget& t) { return FormatField(t); }},
      part);
}

class MirDumper {
 public:
  auto DumpType(const CompilationUnit& unit, TypeId type) -> std::string {
    unit_ = &unit;
    return std::format("{} {}", type.value, FormatType(unit.types.Get(type)));
  }

  auto Dump(const CompilationUnit& unit) -> std::string {
    unit_ = &unit;
    // Named, because a dump of a design carries several units and every id
    // below indexes the pool of the one it sits in. Two units number their
    // types from zero, so an id read without knowing which unit it belongs to
    // resolves against the wrong pool and answers anyway.
    Line(std::format("CompilationUnit \"{}\"", unit.name));
    Indent();
    if (std::holds_alternative<UninstantiatedScope>(unit.content)) {
      Line("Uninstantiated: no instance is of it");
    }
    if (std::holds_alternative<SpecializationCode>(unit.content)) {
      Line("SpecializationCode");
    }
    for (const auto& [entry, object] : unit.object_entries) {
      Line(
          std::format(
              "ObjectEntry:{} <- {}", FormatObjectOfBody(object),
              FormatCallable(entry)));
    }
    Line("Types:");
    Indent();
    for (const TypeId id : unit.types.Ids()) {
      Line(std::format("[{}] {}", id.value, FormatType(unit.types.Get(id))));
    }
    Dedent();
    // The values the unit holds. A reference to one names its position, so
    // each value is printed here once rather than at every use.
    Line("Constants:");
    Indent();
    for (const ConstantId id : unit.constants.Ids()) {
      const ConstantDecl& constant = unit.constants.Get(id);
      Line(
          std::format(
              "[{}] Type[{}] {}", id.value, constant.type.value,
              FormatConstantValue(constant.value)));
    }
    Dedent();
    // The static data the unit names, which a reference names by position as it
    // names a constant, each with the value it holds where the unit defines it.
    Line("Static data:");
    Indent();
    for (const StaticDataId id : unit.static_data.Ids()) {
      const StaticDataKey& key = unit.static_data.Get(id);
      const std::string named = std::visit(
          Overloaded{
              [](const SourceLocation& at) {
                return std::format(
                    "source location of piece {}.{}", at.piece.owner.value,
                    at.piece.local_id.value);
              },
              [this](const CallableAccesses& of) {
                return std::format(
                    "accesses of {}", FormatCallable(of.callable));
              },
              [this](const MethodAccesses& of) {
                return std::format(
                    "accesses of {}::{}", FormatClassRef(of.cls), of.name);
              },
              [this](const ClassDefinition& of) {
                return std::format("definition of {}", FormatClassRef(of.cls));
              },
              [](const ProgramRunTimeClass& of) {
                return std::format(
                    "run-time class of {}::{}", of.specialization,
                    support::DisplayOf(of.class_path));
              },
              [](const RunTimeClassPattern& of) {
                return std::format(
                    "run-time class pattern of {}::{}", of.specialization,
                    support::DisplayOf(of.class_path));
              },
              [](const TypedefTypespec& of) {
                return std::format(
                    "typespec of {}::{}", of.declaration.unit_name,
                    support::DisplayOf(of.declaration.path));
              },
              [](const NamespaceDeclarations& of) {
                return std::format("scope declarations of {}", of.unit_name);
              }},
          key);
      const auto defined = unit.static_data_definitions.find(id);
      Line(
          std::format(
              "[{}] Type[{}] {}{}", id.value, StaticDataTypeOf(unit, key).value,
              named,
              defined == unit.static_data_definitions.end()
                  ? std::string{}
                  : std::format(
                        " = {}", FormatConstantValue(defined->second))));
    }
    Dedent();
    if (unit.supplied_positions.has_value()) {
      const SuppliedPositions& supplied = *unit.supplied_positions;
      std::string pieces;
      for (const source::SpanId piece : supplied.pieces) {
        pieces +=
            std::format(" {}.{}", piece.owner.value, piece.local_id.value);
      }
      Line(
          std::format(
              "Supplied positions: Class[{}]::Field[{}] pieces{}",
              supplied.member.owner.value, supplied.member.slot.value, pieces));
    }
    Line("Class:");
    Indent();
    if (const RootedTree* tree = RootedTreeOf(unit)) {
      DumpClass(tree->root, unit.GetClass(tree->root));
    }
    // The walk above descended the root's contained classes, so what is left
    // is every class no containment edge reaches -- one a handle reaches
    // instead. Which those are is what the walk just found out, so it is asked
    // rather than restated.
    for (const ClassId id : unit.classes.Ids()) {
      if (dumped_.contains(id.value)) {
        continue;
      }
      DumpClass(id, unit.GetClass(id));
    }
    Dedent();
    // A unit owns callables directly in its namespace: a package's own
    // subroutines, the program-global symbol of every DPI-C export it defines,
    // and, on a unit whose instances are a tree, the body that makes its
    // object.
    Line("Callables:");
    Indent();
    for (const CallableId id : unit.NamespaceCallables()) {
      DumpCallable(unit.named_callables, id);
    }
    Dedent();
    // A package or the compilation unit's scope states of itself what a class
    // of the design hierarchy states of its instances.
    if (const BroughtUpNamespace* brought_up = BroughtUpNamespaceOf(unit);
        brought_up != nullptr && brought_up->scope_declarations.has_value()) {
      DumpScopeDeclarations(*brought_up->scope_declarations);
    }
    // The foreign names this unit declares on a scope: a prototype no callable
    // of the unit carries, and the symbol the unit writes for it, which belongs
    // to no unit and so sits outside the pool above.
    if (!unit.foreign_scope_entries.empty()) {
      Line("ForeignScopeEntries:");
      Indent();
      for (std::size_t i = 0; i < unit.foreign_scope_entries.size(); ++i) {
        DumpForeignScopeEntry(unit.foreign_scope_entries[i], i);
      }
      Dedent();
    }
    if (!unit.records.empty()) {
      Line("Records:");
      Indent();
      for (const RecordId id : unit.records.Ids()) {
        DumpRecord(id, unit.GetRecord(id));
      }
      Dedent();
    }
    if (!unit.closures.empty()) {
      Line("Closures:");
      Indent();
      for (const ClosureId cid : unit.closures.Ids()) {
        DumpClosure(cid, unit.GetClosure(cid));
      }
      Dedent();
    }
    Dedent();
    return std::move(out_);
  }

 private:
  void Line(std::string_view text) {
    out_.append(static_cast<std::size_t>(indent_) * 2, ' ');
    out_.append(text);
    out_.push_back('\n');
  }
  void Indent() {
    ++indent_;
  }
  void Dedent() {
    if (indent_ <= 0) {
      throw InternalError("MirDumper: indent underflow");
    }
    --indent_;
  }

  static auto FormatStateKind(IntegralStateKind s) -> std::string_view {
    switch (s) {
      case IntegralStateKind::kTwoState:
        return "2";
      case IntegralStateKind::kFourState:
        return "4";
    }
    throw InternalError(
        "MirDumper::FormatStateKind: unknown IntegralStateKind");
  }

  static auto FormatSignedness(Signedness s) -> std::string_view {
    return s == Signedness::kSigned ? "signed" : "unsigned";
  }

  static auto FormatIntegral(const IntegralType& integral) -> std::string {
    return std::format(
        "Integral(width={}, {}, state={})", integral.bit_width,
        FormatSignedness(integral.signedness),
        FormatStateKind(integral.state_kind));
  }

  static auto FormatTypeList(std::span<const TypeId> types) -> std::string {
    std::string out;
    for (const TypeId type : types) {
      if (!out.empty()) out += ", ";
      out += std::format("Type[{}]", type.value);
    }
    return out;
  }

  static auto RecordKindName(RecordKind kind) -> std::string_view {
    switch (kind) {
      case RecordKind::kStruct:
        return "Struct";
      case RecordKind::kUnion:
        return "Union";
      case RecordKind::kTaggedUnion:
        return "TaggedUnion";
    }
    throw InternalError("MirDumper: unknown record kind");
  }

  [[nodiscard]] auto FormatClassRef(const ClassRef& ref) const -> std::string {
    return std::visit(
        Overloaded{
            [this](const ClassId& id) -> std::string {
              const Class& cls = unit_->GetClass(id);
              return std::format(
                  "Class[#{}]{}{}{}", id.value, FormatClassName(cls.identity),
                  cls.defining_unit.has_value()
                      ? std::format(" of {}", *cls.defining_unit)
                      : std::string{},
                  cls.specialization.has_value()
                      ? std::format(" as {}", *cls.specialization)
                      : std::string{});
            },
            [](const ObjectTreeRootRef&) -> std::string {
              return "ObjectTreeRoot";
            },
            [](const ObjectRootRef& root) -> std::string {
              switch (root.lifetime) {
                case support::ObjectLifetime::kStatic:
                  return "ObjectRoot(static)";
                case support::ObjectLifetime::kManaged:
                  return "ObjectRoot(managed)";
              }
              throw InternalError("mir::Dump: unknown ObjectLifetime");
            },
            [](const ClassObjectRootRef&) -> std::string {
              return "ClassObjectRoot";
            }},
        ref);
  }

  [[nodiscard]] auto FormatClassRef(ClassId id) const -> std::string {
    return FormatClassRef(ClassRef{id});
  }

  // A callable of the unit's table, by its identity, who declares it and the
  // name it answers to there.
  [[nodiscard]] auto FormatCallable(CallableId callable) const -> std::string {
    return std::visit(
        Overloaded{
            [&](const DeclaredByClass& owner) -> std::string {
              return std::format(
                  R"(Class[{}].Callable[{}] "{}")", owner.cls.value,
                  callable.value,
                  CallableLabel(
                      unit_->GetClass(owner.cls).named_callables, callable));
            },
            [&](const ConstructsClass& owner) -> std::string {
              return std::format(
                  R"(Class[{}].Callable[{}] "new")", owner.cls.value,
                  callable.value);
            },
            [&](const DeclaredByNamespace&) -> std::string {
              return std::format(
                  R"(Unit.Callable[{}] "{}")", callable.value,
                  CallableLabel(unit_->named_callables, callable));
            },
            [&](const DeclaredByClosure& owner) -> std::string {
              return std::format(
                  "Closure[{}].Callable[{}]", owner.closure.value,
                  callable.value);
            },
            [&](const DeclaredByRecord& owner) -> std::string {
              return std::format(
                  R"(Record[{}].Callable[{}] "{}")", owner.record.value,
                  callable.value, support::ValueOperationName(owner.answers));
            }},
        unit_->OwnerOf(callable));
  }

  [[nodiscard]] auto FormatVirtualSlot(const VirtualSlot& s) const
      -> std::string {
    return FormatCallable(s.introduced_by);
  }

  [[nodiscard]] auto FormatType(const Type& t) const -> std::string {
    return t.Visit(
        Overloaded{
            [](const IntegralType& integral) -> std::string {
              return FormatIntegral(integral);
            },
            [](const EnumType& e) -> std::string {
              std::string members;
              for (std::size_t i = 0; i < e.members.size(); ++i) {
                if (i > 0) members += ", ";
                members += std::format(
                    "{}={}", e.members[i].name, FormatBits(e.members[i].value));
              }
              return std::format(
                  "Enum(base={}, members=[{}])", FormatIntegral(e.base),
                  members);
            },
            [](const UnpackedArrayType& u) -> std::string {
              return std::format(
                  "UnpackedArray(elem=Type[{}], count={})",
                  u.element_type.value, u.count);
            },
            [](const MachineCStringType&) -> std::string {
              return "MachineCStringType";
            },
            [](const MachineBoolType&) -> std::string {
              return "MachineBoolType";
            },
            [](const MachineIntType& m) -> std::string {
              return std::format(
                  "MachineInt(width={}, signed={})", BitsOf(m.width),
                  m.signedness == Signedness::kSigned ? "true" : "false");
            },
            [](const MachineFloatType& m) -> std::string {
              return std::format("MachineFloat(width={})", BitsOf(m.width));
            },
            [](const MachineArrayType& m) -> std::string {
              return std::format(
                  "MachineArray(elem=Type[{}], size={})", m.element.value,
                  m.size);
            },
            [](const MachineSpanType& m) -> std::string {
              return std::format("MachineSpan(elem=Type[{}])", m.element.value);
            },
            [](const MachineFunctionType& m) -> std::string {
              std::string params;
              for (std::size_t i = 0; i < m.params.size(); ++i) {
                if (i > 0) params += ", ";
                params += std::format("Type[{}]", m.params[i].value);
              }
              return std::format(
                  "MachineFunction(({}) -> Type[{}])", params, m.result.value);
            },
            [](const RealType& r) -> std::string {
              return std::format("RealType(width={})", BitsOf(r.width));
            },
            [](const VoidType&) -> std::string { return "VoidType"; },
            [](const ObjectType& o) -> std::string {
              return std::format("Object({})", FormatClass(o.of));
            },
            [](const LibraryType& l) -> std::string {
              std::string args;
              for (const LibraryType::Arg& arg : l.args) {
                if (!args.empty()) args += ", ";
                args += std::visit(
                    Overloaded{
                        [](TypeId type) {
                          return std::format("Type[{}]", type.value);
                        },
                        [](support::Mutability mutability) -> std::string {
                          return mutability == support::Mutability::kReadOnly
                                     ? "readonly"
                                     : "mutable";
                        }},
                    arg);
              }
              return std::format(
                  "Library({}{}{})", support::DeclarationOf(l.decl).name,
                  args.empty() ? "" : ", ", args);
            },
            [](const CoroutineType& c) -> std::string {
              return std::format(
                  "Coroutine(payload=Type[{}])", c.payload.value);
            },
            [this](const RecordType& r) -> std::string {
              return std::format(
                  "{}[{}]", RecordKindName(RecordKindOf(*unit_, r.declaration)),
                  r.declaration.value);
            },
            [](const ClosureType& c) -> std::string {
              return std::format("Closure[{}]", c.closure_id.value);
            },
            [](const ErasedCallableType& e) -> std::string {
              std::string params;
              for (std::size_t i = 0; i < e.params.size(); ++i) {
                if (i > 0) params += ", ";
                params += std::format("Type[{}]", e.params[i].value);
              }
              return std::format(
                  "ErasedCallable({}({}) -> Type[{}])",
                  support::ClosureKindName(e.kind), params, e.result.value);
            },
            [](const ReferenceType& r) -> std::string {
              return std::format(
                  "Reference({}referent=Type[{}])",
                  r.mutability == support::Mutability::kReadOnly ? "readonly, "
                                                                 : "",
                  r.referent.value);
            },
            [](const PointerType& p) -> std::string {
              const std::string_view ro =
                  p.mutability == support::Mutability::kReadOnly ? ", readonly"
                                                                 : "";
              switch (p.ownership) {
                case PointerOwnership::kUnique:
                  return std::format(
                      "Pointer(unique{}, pointee=Type[{}])", ro,
                      p.pointee.value);
                case PointerOwnership::kShared:
                  return std::format(
                      "Pointer(shared{}, pointee=Type[{}])", ro,
                      p.pointee.value);
                case PointerOwnership::kBorrowed:
                  return std::format(
                      "Pointer(borrowed{}, pointee=Type[{}])", ro,
                      p.pointee.value);
              }
              throw InternalError("MirDumper: unknown PointerOwnership");
            },
            [](const ManagedRefType& m) -> std::string {
              return std::format(
                  "ManagedRef(pointee=Type[{}])", m.pointee.value);
            },
            [](const UnmanagedRefType& m) -> std::string {
              return std::format(
                  "UnmanagedRef(pointee=Type[{}])", m.pointee.value);
            },
            [](const TupleType& t) -> std::string {
              return std::format(
                  "Tuple(elems=[{}])", FormatTypeList(t.elements));
            },
        });
  }

  static auto FormatUnaryOp(UnaryOp op) -> std::string_view {
    switch (op) {
      case UnaryOp::kMinus:
        return "Minus";
      case UnaryOp::kBitwiseNot:
        return "BitwiseNot";
      case UnaryOp::kLogicalNot:
        return "LogicalNot";
    }
    throw InternalError("MirDumper: unknown UnaryOp");
  }

  static auto FormatBinaryOp(BinaryOp op) -> std::string_view {
    switch (op) {
      case BinaryOp::kAdd:
        return "Add";
      case BinaryOp::kSub:
        return "Sub";
      case BinaryOp::kMul:
        return "Mul";
      case BinaryOp::kDiv:
        return "Div";
      case BinaryOp::kMod:
        return "Mod";
      case BinaryOp::kBitwiseAnd:
        return "BitwiseAnd";
      case BinaryOp::kBitwiseOr:
        return "BitwiseOr";
      case BinaryOp::kBitwiseXor:
        return "BitwiseXor";
      case BinaryOp::kEquality:
        return "Equality";
      case BinaryOp::kInequality:
        return "Inequality";
      case BinaryOp::kGreaterEqual:
        return "GreaterEqual";
      case BinaryOp::kGreaterThan:
        return "GreaterThan";
      case BinaryOp::kLessEqual:
        return "LessEqual";
      case BinaryOp::kLessThan:
        return "LessThan";
      case BinaryOp::kLogicalAnd:
        return "LogicalAnd";
      case BinaryOp::kLogicalOr:
        return "LogicalOr";
      case BinaryOp::kShl:
        return "Shl";
      case BinaryOp::kShr:
        return "Shr";
    }
    throw InternalError("MirDumper: unknown BinaryOp");
  }

  [[nodiscard]] auto FormatVirtualDispatchRole(
      const VirtualDispatchRole& role) const -> std::string {
    return std::visit(
        Overloaded{
            [](const IntroducesVirtualSlot&) -> std::string {
              return "IntroducesSlot";
            },
            [this](const OverridesVirtualSlot& o) -> std::string {
              return std::format(
                  "OverridesSlot[{}]", FormatVirtualSlot(o.overridden));
            }},
        role);
  }

  [[nodiscard]] static auto FormatBringUpEntry(BringUpEntry entry)
      -> std::string_view {
    switch (entry) {
      case BringUpEntry::kInstallStorage:
        return "install_storage";
      case BringUpEntry::kInitializeStorage:
        return "initialize_storage";
      case BringUpEntry::kActivate:
        return "activate";
    }
    throw InternalError("mir dump: unknown bring-up entry");
  }

  [[nodiscard]] auto FormatDirectTarget(const DirectTarget& target) const
      -> std::string {
    return std::visit(
        Overloaded{
            [this](const CallableTarget& c) -> std::string {
              return std::format("callable={}", FormatCallable(c.callable));
            },
            [](const support::BuiltinFn& id) -> std::string {
              return std::format(
                  "builtin=\"{}\"", support::RuntimeEntryOf(id).name);
            },
            [](const TypeOperationTarget& t) -> std::string {
              return std::format(
                  R"(type_operation=Type[{}] "{}")", t.type.value,
                  support::ValueOperationName(t.answers));
            },
            [](const ExternalBringUpTarget& e) -> std::string {
              return std::format(
                  "external_bring_up={}::{}", e.unit_name,
                  FormatBringUpEntry(e.entry));
            }},
        target);
  }

  [[nodiscard]] auto FormatCallee(const Callee& callee) const -> std::string {
    return std::visit(
        Overloaded{
            [this](const Direct& d) -> std::string {
              const std::string receiver =
                  d.receiver.has_value()
                      ? std::format(" recv=Expr[{}]", d.receiver->value)
                      : std::string{};
              const std::string part =
                  d.part.has_value()
                      ? std::format(" at={}", FormatCallPart(*d.part))
                      : std::string{};
              const std::string type_arguments =
                  d.type_arguments.empty()
                      ? std::string{}
                      : std::format(
                            " of=[{}]", FormatTypeList(d.type_arguments));
              return std::format(
                  "Direct[{}{}{}{}]", FormatDirectTarget(d.target), receiver,
                  part, type_arguments);
            },
            [](const Indirect& i) -> std::string {
              return std::format("Indirect[code=Expr[{}]]", i.code.value);
            },
            [](const Construct&) -> std::string { return "Construct"; },
            [this](const Virtual& v) -> std::string {
              return std::format(
                  "Virtual[recv=Expr[{}] slot={}]", v.receiver.value,
                  FormatVirtualSlot(v.slot));
            },
        },
        callee);
  }

  [[nodiscard]] auto FormatReferenceTarget(const ReferenceTarget& target) const
      -> std::string {
    return std::visit(
        Overloaded{
            [this](const LocalRef& r) -> std::string {
              return std::format(
                  "LocalRef[var={}]{}", r.var.value,
                  FormatName(NameOf(code_->named_locals, r.var)));
            },
            [](const ConstantRef& r) -> std::string {
              return std::format("ConstantRef Const[{}]", r.constant.value);
            },
            [](const StaticDataRef& r) -> std::string {
              return std::format("StaticDataRef Data[{}]", r.data.value);
            },
            [](const StaticPropertyRef& r) -> std::string {
              return std::format(
                  "StaticPropertyRef owner=Class[{}] prop=StaticProperty[{}]",
                  r.owner.value, r.prop.value);
            },
            [](const StaticVariableRef& r) -> std::string {
              return std::format(
                  "StaticVariableRef variable=StaticVariable[{}]",
                  r.variable.value);
            },
            [this](const FunctionRef& r) -> std::string {
              return std::format(
                  "FunctionRef callable={}", FormatCallable(r.callable));
            },
            [this](const DispatchEntryRef& r) -> std::string {
              return std::format(
                  "DispatchEntryRef method={}", FormatCallable(r.method));
            },
            [this](const MethodRef& r) -> std::string {
              return std::format(
                  "MethodRef of={} {}", FormatClassRef(r.of),
                  r.name.has_value() ? std::format("method={}", *r.name)
                                     : std::string{"constructor"});
            },
            [this](const NamedStaticPropertyRef& r) -> std::string {
              return std::format(
                  "NamedStaticPropertyRef of={} property={}",
                  FormatClassRef(r.of), support::DisplayOf(r.name));
            },
            [](const BringUpRef& r) -> std::string {
              return std::format(
                  "BringUpRef {}::{}", r.unit_name,
                  FormatBringUpEntry(r.entry));
            },
            [this](const CreationRef& r) -> std::string {
              return std::format("CreationRef of={}", FormatClassRef(r.of));
            },
            [this](const DestructorRef& r) -> std::string {
              return std::format("DestructorRef of={}", FormatClassRef(r.of));
            },
            [this](const DispatchTableRef& r) -> std::string {
              return std::format(
                  "DispatchTableRef of={}", FormatClassRef(r.of));
            },
            [this](const InterfaceTableRef& r) -> std::string {
              return std::format(
                  "InterfaceTableRef of={} iface={}", FormatClassRef(r.of),
                  FormatClassRef(r.iface));
            },
            [](const ExternalObjectEntryRef& r) -> std::string {
              return std::format(
                  "ExternalObjectEntryRef external={} body={}{}", r.unit_name,
                  r.body_name, FormatObjectOfBody(r.object));
            }},
        target);
  }

  [[nodiscard]] auto FormatConstantValue(const ConstantValue& value) const
      -> std::string {
    const auto list = [&](std::span<const ConstantValue> parts) {
      std::string text;
      for (const ConstantValue& part : parts) {
        text += text.empty() ? "" : ", ";
        text += FormatConstantValue(part);
      }
      return text;
    };
    return std::visit(
        Overloaded{
            [](const IntegralValue& v) { return FormatBits(v.planes); },
            [](const MachineIntValue& v) { return std::format("{}", v.value); },
            [](const FloatingValue& v) { return std::format("{}", v.value); },
            [](const OffsetOfValue& v) {
              return std::format("offset_of({})", FormatField(v.member));
            },
            [](const NullValue&) { return std::string{"null"}; },
            [](const CStringValue& v) { return std::format("\"{}\"", v.text); },
            [this](const PointerValue& v) {
              return std::format(
                  "&({}: Type[{}])", FormatReferenceTarget(v.to), v.type.value);
            },
            [&](const RecordValue& v) {
              return std::format("{{{}}}", list(v.parts));
            },
            [&](const ArrayValue& v) {
              return std::format("[{}]", list(v.elements));
            },
            [](const SpanValue& v) {
              return std::format("span(Const[{}])", v.array.value);
            }},
        value.value);
  }

  [[nodiscard]] auto ResolveScopeAtHops(std::uint32_t hops) const
      -> const Class& {
    if (hops >= scope_stack_.size()) {
      throw InternalError("MirDumper::ResolveScopeAtHops: hops out of range");
    }
    return *scope_stack_[scope_stack_.size() - 1 - hops];
  }

  [[nodiscard]] auto FormatExpr(const Block& scope, ExprId id) const
      -> std::string {
    const auto& e = scope.exprs.Get(id);
    std::string formatted = std::visit(
        Overloaded{
            [](const StringLiteral& lit) -> std::string {
              return std::format("StringLiteral(\"{}\")", lit.value);
            },
            [](const FloatingLiteral& lit) -> std::string {
              return std::format("FloatingLiteral({})", lit.value);
            },
            [](const NullLiteral&) -> std::string { return "NullLiteral"; },
            [](const MachineBoolLiteral& lit) -> std::string {
              return std::format(
                  "MachineBoolLiteral({})", lit.value ? "true" : "false");
            },
            [](const MachineIntLiteral& lit) -> std::string {
              return std::format("MachineIntLiteral({})", lit.value);
            },
            [](const CastExpr& c) -> std::string {
              return std::format("CastExpr operand=Expr[{}]", c.operand.value);
            },
            [](const AddressOfExpr& a) -> std::string {
              return std::format(
                  "AddressOfExpr operand=Expr[{}]", a.operand.value);
            },
            [](const BorrowExpr& b) -> std::string {
              return std::format(
                  "BorrowExpr operand=Expr[{}]", b.operand.value);
            },
            [](const MoveExpr& m) -> std::string {
              return std::format("MoveExpr operand=Expr[{}]", m.operand.value);
            },
            [](const CopyExpr& c) -> std::string {
              return std::format("CopyExpr place=Expr[{}]", c.place.value);
            },
            [](const DiscriminantExpr& d) -> std::string {
              return std::format(
                  "DiscriminantExpr tagged=Expr[{}]", d.tagged.value);
            },
            [this](const ReferenceExpr& r) -> std::string {
              return std::format(
                  "ReferenceExpr[{}]", FormatReferenceTarget(r.target));
            },
            [](const UnaryExpr& u) -> std::string {
              return std::format(
                  "UnaryExpr op={} operand=Expr[{}]", FormatUnaryOp(u.op),
                  u.operand.value);
            },
            [](const BinaryExpr& b) -> std::string {
              return std::format(
                  "BinaryExpr op={} lhs=Expr[{}] rhs=Expr[{}]",
                  FormatBinaryOp(b.op), b.lhs.value, b.rhs.value);
            },
            [](const ConditionalExpr& c) -> std::string {
              return std::format(
                  "ConditionalExpr cond=Expr[{}] then=Expr[{}] else=Expr[{}]",
                  c.condition.value, c.then_value.value, c.else_value.value);
            },
            [](const BlockExpr& b) -> std::string {
              return std::format(
                  "BlockExpr scope=BlockId{{{}}} value=Expr[{}]", b.scope.value,
                  b.value.value);
            },
            [](const AssignExpr& a) -> std::string {
              return std::format(
                  "AssignExpr target=Expr[{}] value=Expr[{}]", a.target.value,
                  a.value.value);
            },
            [this](const CallExpr& c) -> std::string {
              return std::format(
                  "CallExpr callee={} args=[{}]", FormatCallee(c.callee),
                  FormatExprList(c.arguments));
            },
            [](const NewExpr& n) -> std::string {
              const std::string placement =
                  n.placement.has_value()
                      ? std::format(
                            " in={}({})",
                            support::RuntimeEntryOf(n.placement->allocate).name,
                            FormatExprList(n.placement->arguments))
                      : std::string{};
              return std::format(
                  "NewExpr{} initializer={}", placement,
                  n.initializer.has_value()
                      ? std::format("Expr[{}]", n.initializer->value)
                      : std::string{"none"});
            },
            [](const FieldAccessExpr& m) -> std::string {
              return std::format(
                  "FieldAccessExpr receiver=Expr[{}] field={}",
                  m.receiver.value,
                  std::visit(
                      [](const auto& t) { return FormatField(t); }, m.field));
            },
            [](const SliceExpr& m) -> std::string {
              const std::string tag = m.required_tag
                                          .transform([](const TagInBits& tag) {
                                            return std::format(
                                                " tag_bits={} member={}",
                                                tag.tag_bits, tag.member.value);
                                          })
                                          .value_or("");
              return std::format(
                  "SliceExpr receiver=Expr[{}] start=Expr[{}]{}",
                  m.receiver.value, m.start.value, tag);
            },
            [](const IndexExpr& m) -> std::string {
              return std::format(
                  "IndexExpr receiver=Expr[{}] index=Expr[{}]",
                  m.receiver.value, m.index.value);
            },
            [](const DerefExpr& d) -> std::string {
              return std::format("DerefExpr pointer=Expr[{}]", d.pointer.value);
            },
            [](const ClosureExpr& cl) -> std::string {
              return std::format(
                  "ClosureExpr closure=Closure[{}] field_inits={}",
                  cl.closure.value, cl.field_inits.size());
            },
            [](const CompositeExpr& c) -> std::string {
              return std::format(
                  "CompositeExpr parts=[{}]", FormatExprList(c.parts));
            },
            [](const TaggedUnionExpr& u) -> std::string {
              return std::format(
                  "TaggedUnionExpr member={} value=Expr[{}]", u.member.value,
                  u.value.value);
            },
            [](const AwaitExpr& a) -> std::string {
              return std::format(
                  "AwaitExpr execution=Expr[{}]", a.execution.value);
            },
            [](const WaitExpr& w) -> std::string {
              return std::format("WaitExpr wait=Expr[{}]", w.wait.value);
            },
        },
        e.data);
    return std::format("{} type=Type[{}]", formatted, e.type.value);
  }

  static auto FormatVarType(TypeId type) -> std::string {
    return std::format("Type[{}]", type.value);
  }

  // The identifier a declaration answers to, quoted, or nothing at all where
  // the source declared no such thing. Printing the absence as an empty string
  // rather than a placeholder is the point: what a reader learns from this dump
  // is which declarations the design wrote.
  static auto FormatName(std::optional<std::string_view> name) -> std::string {
    return name.has_value() ? std::format(" \"{}\"", *name) : std::string{};
  }

  static auto FormatQualifiedName(const support::QualifiedName* name)
      -> std::string {
    return name != nullptr ? std::format(" \"{}\"", support::DisplayOf(*name))
                           : std::string{};
  }

  static auto FormatClassName(const support::ClassName& name) -> std::string {
    return std::visit(
        Overloaded{
            [](const support::DefPath& path) {
              return std::format(" \"{}\"", support::DisplayOf(path));
            },
            [](const support::UnnamedClass& unnamed) {
              return std::format(" unnamed {}", unnamed.disambiguator);
            }},
        name);
  }

  void DumpClass(ClassId id, const Class& s) {
    dumped_.insert(id.value);
    scope_stack_.push_back(&s);
    const std::string kind = s.is_interface ? "Interface" : "Class";
    Line(
        std::format("{}{} (#{})", kind, FormatClassName(s.identity), id.value));
    Indent();

    if (s.base.has_value()) {
      Line(std::format("Base: {}", FormatClassRef(*s.base)));
    }

    for (const auto& impl : s.implements) {
      Line(std::format("Implements: {}", FormatClassRef(impl)));
    }
    for (const ConformingBehavior& answered : s.conforming) {
      Line(
          std::format(
              "Conforms: {} <- {}",
              FormatVirtualSlot(answered.interface_behavior),
              answered.answered_by.has_value()
                  ? FormatVirtualSlot(*answered.answered_by)
                  : std::string{"nothing"}));
    }
    const auto answer = [&](const std::optional<CallableId>& body) {
      return body.has_value() ? FormatCallable(*body) : std::string{"nothing"};
    };
    for (const MethodEntry& entry : s.entries) {
      Line(
          std::format(
              "Entry: Callable[{}] <- Callable[{}]", entry.method.value,
              entry.entry.value));
    }
    for (const auto& [callback, body] : s.library_callbacks) {
      Line(
          std::format(
              "Callback: {} <- Callable[{}]",
              support::LibraryCallbackName(callback), body.value));
    }
    const auto body = [&](std::string_view role,
                          const std::optional<CallableId>& callable) {
      if (callable.has_value()) {
        Line(std::format("{}: Callable[{}]", role, callable->value));
      }
    };
    if (s.run_time_class.has_value()) {
      Line(std::format("RunTimeClass: Field[{}]", s.run_time_class->value));
    }
    if (s.statics.has_value()) {
      Line(std::format("Statics: Class[{}]", s.statics->value));
    }
    body("DeclarerRecorder", s.declarer_recorder);
    body("CopyAssignment", s.copy_assignment);
    body("Link", s.link);
    body("Prepare", s.prepare);
    body("Initialize", s.initialize);
    body("Activate", s.activate);
    if (s.scope_declarations.has_value()) {
      DumpScopeDeclarations(*s.scope_declarations);
    }
    for (const DispatchedBehavior& dispatched : s.dispatch) {
      Line(
          std::format(
              "Dispatch: {} <- {}", FormatVirtualSlot(dispatched.behavior),
              answer(dispatched.answered_by)));
    }
    for (const InterfaceTable& table : s.interface_tables) {
      for (const std::optional<CallableId>& body : table.answered_by) {
        Line(
            std::format(
                "InterfaceTable {}: {}", FormatClassRef(table.of),
                answer(body)));
      }
    }
    Line("Contained:");
    Indent();
    for (const ClassId child : s.contained) {
      Line(std::format("[#{}]", child.value));
      Indent();
      DumpClass(child, unit_->GetClass(child));
      Dedent();
    }
    Dedent();

    Line("Fields:");
    Indent();
    DumpFieldList(s.fields, s.named_fields);
    Dedent();

    Line("StaticProperties:");
    Indent();
    for (const StaticPropertyId id : s.static_properties.Ids()) {
      const StaticPropertyDecl& p = s.static_properties.Get(id);
      Line(
          std::format(
              "[{}]{} : {}", id.value,
              FormatQualifiedName(NameOf(s.named_static_properties, id)),
              FormatVarType(p.type)));
    }
    Dedent();

    Line("Callables:");
    Indent();
    const DeclaredCallables& declared = unit_->CallablesOf(id);
    for (const CallableId callable : declared.callables) {
      DumpCallable(s.named_callables, callable);
    }
    Dedent();

    if (declared.constructor.has_value()) {
      const CallableId constructor = *declared.constructor;
      const CallableCode& ctor = unit_->callables.Get(constructor).code;
      if (!ctor.body.has_value()) {
        Line(
            std::format(
                "Constructor declaration: Callable[{}]", constructor.value));
        Indent();
        DumpCodeFacts(ctor);
        Dedent();
      } else {
        Line(std::format("Constructor: Callable[{}]", constructor.value));
        Indent();
        Line("Body:");
        Indent();
        DumpCallableBody(ctor);
        Dedent();
        Dedent();
      }
    }

    Dedent();
    scope_stack_.pop_back();
  }

  // What a scope of the design hierarchy, a package or the compilation unit's
  // scope states of itself, on one line.
  void DumpScopeDeclarations(const ScopeDeclarations& declarations) {
    const auto listed = [](const std::vector<ConstantId>& records) {
      std::string text;
      for (const ConstantId record : records) {
        if (!text.empty()) text += ", ";
        text += std::format("Constant[{}]", record.value);
      }
      return text;
    };
    const auto location = [](const StorageLocation& at) {
      return std::visit(
          Overloaded{
              [](const ClassFieldTarget& field) { return FormatField(field); },
              [](StaticVariableId variable) {
                return std::format("StaticVariable[{}]", variable.value);
              }},
          at);
    };
    std::string lexical;
    for (const LexicalScope& scope : declarations.lexical) {
      if (!lexical.empty()) lexical += ", ";
      lexical += std::format(
          "{} kind={}", scope.name.value_or("<unnamed>"),
          static_cast<int>(scope.kind));
      if (scope.enclosing.has_value()) {
        lexical +=
            std::format(" enclosing=Lexical[{}]", scope.enclosing->value);
      }
      if (scope.disable_target.has_value()) {
        lexical += " target=" + location(*scope.disable_target);
      }
    }
    std::string data_objects;
    for (const DescribedDataObject& object : declarations.data_objects) {
      if (!data_objects.empty()) data_objects += ", ";
      data_objects += std::format(
          "{} {} typespec={}", object.name,
          object.net_type.has_value()
              ? support::NetTypeKeyword(*object.net_type)
              : "variable",
          FormatReferenceTarget(object.typespec.to));
      if (object.constant) data_objects += " const";
      if (object.reference) data_objects += " ref";
      for (const support::DescribedPort& port : object.ports) {
        data_objects += std::format(
            " port={}:{}:{}", port.position,
            support::PortDirectionKeyword(port.direction), port.name);
      }
      if (object.enclosing.has_value()) {
        data_objects +=
            std::format(" enclosing=Lexical[{}]", object.enclosing->value);
      }
      if (object.parameter.has_value()) {
        data_objects += std::format(
            " parameter={}", static_cast<int>(object.parameter->kind));
        if (object.parameter->range_from_value) {
          data_objects += " range-from-value";
        }
      }
      data_objects += std::visit(
          Overloaded{
              [&](const StoredValue& stored) {
                const DataObjectOperations& operations = stored.operations;
                return " at=" + location(stored.location) +
                       std::format(
                           " operations=Callable[{} {} {} {} {} {}]",
                           operations.settle.value, operations.read.value,
                           operations.write.value, operations.force.value,
                           operations.release.value,
                           operations.subscribe.value);
              },
              [&](const StoredConstant& stored) {
                return " at=" + location(stored.location) +
                       std::format(" read=Callable[{}]", stored.read.value);
              },
              [](const FixedBits& bits) {
                return std::format(" value='b{}", bits.binary_digits);
              },
              [](const FixedReal& real) {
                return std::format(" value={}", real.value.value);
              },
              [](const FixedText& text) {
                return std::format(" value=\"{}\"", text.text);
              },
              [](const UnboundedValue&) { return std::string{" value=$"}; },
              [](const NoValue&) { return std::string{" value=none"}; }},
          object.value);
    }
    std::string type_parameters;
    for (const DescribedTypeParameter& type : declarations.type_parameters) {
      if (!type_parameters.empty()) type_parameters += ", ";
      type_parameters += type.name;
      if (type.typespec.has_value()) {
        type_parameters += std::format(
            " typespec={}", FormatReferenceTarget(type.typespec->to));
      }
      if (type.default_typespec.has_value()) {
        type_parameters += std::format(
            " default={}", FormatReferenceTarget(type.default_typespec->to));
      }
      if (type.local) type_parameters += " local";
      if (type.enclosing.has_value()) {
        type_parameters +=
            std::format(" enclosing=Lexical[{}]", type.enclosing->value);
      }
    }
    std::string def_params;
    for (const DescribedDefParam& def_param : declarations.def_params) {
      if (!def_params.empty()) def_params += ", ";
      def_params += def_param.target;
      if (def_param.from_declaring) def_params += " from_declaring";
    }
    std::string param_assigns;
    for (const DescribedParamAssign& assign : declarations.param_assigns) {
      if (!param_assigns.empty()) param_assigns += ", ";
      param_assigns += std::format(
          "Constant[{}].{}", assign.instance.value, assign.parameter);
      if (assign.by_name) param_assigns += " by_name";
      std::visit(
          Overloaded{
              [](const AssignedExpression&) {},
              [&](const AssignedType& type) {
                param_assigns += " type";
                if (type.typespec.has_value()) {
                  param_assigns +=
                      "=" + FormatReferenceTarget(type.typespec->to);
                }
              }},
          assign.assigned);
    }
    std::string exports;
    for (const NamedCallable& exported : declarations.exports) {
      if (!exports.empty()) exports += ", ";
      exports +=
          std::format("{}=Callable[{}]", exported.name, exported.body.value);
    }
    Line(
        std::format(
            "ScopeDeclarations: definition=Constant[{}] elaborated=[{}] "
            "lexical=[{}] data_objects=[{}] may_be_taken_over=[{}] "
            "type_parameters=[{}] def_params=[{}] param_assigns=[{}] "
            "exports=[{}]",
            declarations.definition.value, listed(declarations.elaborated),
            lexical, data_objects, listed(declarations.may_be_taken_over),
            type_parameters, def_params, param_assigns, exports));
  }

  void DumpFieldList(
      const base::Arena<FieldDecl, FieldId>& fields,
      std::span<const NamedField> named) {
    for (const FieldId id : fields.Ids()) {
      const FieldDecl& field = fields.Get(id);
      Line(
          std::format(
              "[{}]{} : {}{}", id.value, FormatName(NameOf(named, id)),
              FormatVarType(field.type),
              field.initializer.has_value()
                  ? std::format(" = Callable[{}]()", field.initializer->value)
                  : std::string{}));
    }
  }

  void DumpForeignLinkage(const ForeignLinkage& linkage) {
    Line(std::format(R"(ForeignLinkage: c_name="{}")", linkage.foreign_name));
  }

  void DumpCallable(std::span<const NamedCallable> named, CallableId id) {
    const CallableDecl& d = unit_->callables.Get(id);
    Line(
        std::format(
            R"([{}] "{}"{} : Type[{}])", id.value, CallableLabel(named, id),
            d.code.body.has_value() ? "" : " declaration",
            d.code.result_type.value));
    Indent();
    if (const std::optional<VirtualDispatchRole>& role = VirtualDispatchOf(d)) {
      Line(
          std::format("VirtualDispatch: {}", FormatVirtualDispatchRole(*role)));
    }
    if (const auto* of_namespace = std::get_if<DeclaredByNamespace>(&d.owner);
        of_namespace != nullptr && of_namespace->foreign.has_value()) {
      DumpForeignLinkage(*of_namespace->foreign);
    }
    DumpParams(d.code);
    if (d.code.body.has_value()) {
      DumpCallableBody(d.code);
    } else {
      DumpCodeFacts(d.code);
    }
    Dedent();
  }

  void DumpRecord(RecordId id, const RecordDecl& decl) {
    Line(
        std::format(
            R"({} (#{}) "{}"{} elems=[{}] members=[{}])",
            RecordKindName(KindOf(decl)), id.value,
            support::DisplayOf(decl.path),
            decl.defining_unit.has_value()
                ? std::format(" of {}", *decl.defining_unit)
                : std::string{},
            FormatTypeList(ComponentsOf(decl)),
            FormatTypeList(MembersOf(decl))));
    Indent();
    for (const CallableId method : unit_->RecordMethodsOf(id)) {
      const CallableCode& code = unit_->callables.Get(method).code;
      Line(
          std::format(
              R"(Method "{}" Callable[{}]{} : Type[{}])",
              support::ValueOperationName(AnsweredOperationOf(*unit_, method)),
              method.value, code.body.has_value() ? "" : " declaration",
              code.result_type.value));
      Indent();
      DumpParams(code);
      if (code.body.has_value()) {
        DumpCallableBody(code);
      }
      Dedent();
    }
    Dedent();
  }

  void DumpParams(const CallableCode& code) {
    for (std::size_t i = 0; i < code.params.size(); ++i) {
      const LocalId param = code.params[i];
      Line(
          std::format(
              "Param[{}]{} : Type[{}]", i,
              FormatName(NameOf(code.named_locals, param)),
              code.locals.Get(param).type.value));
    }
  }

  void DumpClosure(ClosureId id, const ClosureDecl& decl) {
    Line(std::format("Closure (#{})", id.value));
    Indent();
    Line("Captures:");
    Indent();
    DumpFieldList(decl.fields, {});
    Dedent();
    if (!decl.field_order.empty()) {
      std::string order;
      for (std::size_t i = 0; i < decl.field_order.size(); ++i) {
        if (i != 0) order += ", ";
        order += std::format("Field[{}]", decl.field_order[i].value);
      }
      Line(std::format("FieldOrder: [{}]", order));
    }
    const CallableId body = unit_->BodyOf(id);
    Line(std::format("Invoke: Callable[{}]", body.value));
    Indent();
    DumpCallableBody(unit_->callables.Get(body).code);
    Dedent();
    Dedent();
  }

  void DumpForeignScopeEntry(const ForeignScopeEntry& e, std::size_t index) {
    Line(std::format("[{}] : Type[{}]", index, e.signature.value));
    Indent();
    DumpForeignLinkage(e.linkage);
    DumpParams(e.definition);
    DumpCallableBody(e.definition);
    Dedent();
  }

  // A callable owns its binding arena: every activation local and parameter
  // lives in `locals` (a closure's `locals[0]` is its receiver, a borrow of the
  // closure, and a captured read is a field access over it). Dump the locals,
  // then the body block, with `code_` set so `LocalRef` reads resolve against
  // this callable's arena.
  void DumpCallableBody(const CallableCode& code) {
    const CallableCode* saved = code_;
    code_ = &code;
    if (!code.locals.empty()) {
      Line("Locals:");
      Indent();
      for (const LocalId id : code.locals.Ids()) {
        Line(
            std::format(
                "Local[{}]{} : Type[{}]", id.value,
                FormatName(NameOf(code.named_locals, id)),
                code.locals.Get(id).type.value));
      }
      Dedent();
    }
    DumpCodeFacts(code);
    DumpBlock(code.Body());
    code_ = saved;
  }

  void DumpCodeFacts(const CallableCode& code) {
    if (code.caller_location.has_value()) {
      Line(
          std::format(
              "CallerLocation: Local[{}]", code.caller_location->value));
    }
    if (code.supplied_positions.has_value()) {
      Line(
          std::format(
              "SuppliedPositions: Local[{}]", code.supplied_positions->value));
    }
    if (code.never_inline) {
      Line("NeverInline");
    }
    if (code.is_thunk) {
      Line("Thunk");
    }
    if (code.is_idempotent) {
      Line("Idempotent");
    }
  }

  void DumpBlock(const Block& scope) {
    if (!scope.exprs.empty()) {
      Line("Exprs:");
      Indent();
      for (const ExprId id : scope.exprs.Ids()) {
        Line(std::format("Expr[{}] {}", id.value, FormatExpr(scope, id)));
        const auto& expr = scope.exprs.Get(id);
        if (const auto* cl = std::get_if<ClosureExpr>(&expr.data)) {
          Indent();
          DumpClosureExpr(*cl);
          Dedent();
        }
        if (const auto* be = std::get_if<BlockExpr>(&expr.data)) {
          Indent();
          DumpBlock(scope.child_scopes.Get(be->scope));
          Dedent();
        }
      }
      Dedent();
    }
    Line(std::format("Block (root_stmts={})", scope.root_stmts.size()));
    Indent();
    if (scope.root_stmts.empty()) {
      Line("(empty)");
    } else {
      for (const auto& sid : scope.root_stmts) {
        DumpStmt(scope, sid);
      }
    }
    Dedent();
  }

  void DumpLocalDeclStmt(
      const Block& enclosing, StmtId id, const LocalDeclStmt& s) {
    Line(
        std::format(
            "Stmt[{}] LocalDeclStmt target=LocalRef[var={}]{}", id.value,
            s.target.value, FormatName(NameOf(code_->named_locals, s.target))));
    Indent();
    if (s.init.has_value()) {
      Line(
          std::format(
              "init: Expr[{}] {}", s.init->value,
              FormatExpr(enclosing, *s.init)));
    } else {
      Line("init: none");
    }
    Dedent();
  }

  void DumpStmt(const Block& enclosing, StmtId id) {
    const auto& stmt = enclosing.stmts.Get(id);
    std::visit(
        Overloaded{
            [&](const EmptyStmt&) {
              Line(std::format("Stmt[{}] EmptyStmt", id.value));
            },
            [&](const LocalDeclStmt& s) {
              DumpLocalDeclStmt(enclosing, id, s);
            },
            [&](const ExprStmt& s) { DumpExprStmt(s, enclosing, id); },
            [&](const BlockStmt& s) { DumpBlockStmt(enclosing, s, id); },
            [&](const TryStmt& s) { DumpTryStmt(enclosing, s, id); },
            [&](const RaiseStmt& s) { DumpRaiseStmt(enclosing, s, id); },
            [&](const FinallyStmt& s) { DumpFinallyStmt(enclosing, s, id); },
            [&](const IfStmt& s) { DumpIfStmt(enclosing, s, id); },
            [&](const SwitchStmt& s) { DumpSwitchStmt(enclosing, s, id); },
            [&](const ForStmt& s) { DumpForStmt(enclosing, s, id); },
            [&](const WhileStmt& s) { DumpWhileStmt(enclosing, s, id); },
            [&](const DoWhileStmt& s) { DumpDoWhileStmt(enclosing, s, id); },
            [&](const BreakStmt& s) {
              Line(
                  std::format(
                      "Stmt[{}] BreakStmt -> label {}", id.value,
                      s.target.value));
            },
            [&](const ContinueStmt&) {
              Line(std::format("Stmt[{}] ContinueStmt", id.value));
            },
            [&](const ReturnStmt& s) {
              if (s.value.has_value()) {
                Line(
                    std::format(
                        "Stmt[{}] ReturnStmt value=Expr[{}]", id.value,
                        s.value->value));
                Indent();
                Line(
                    std::format(
                        "Expr[{}] {}", s.value->value,
                        FormatExpr(enclosing, *s.value)));
                Dedent();
              } else {
                Line(std::format("Stmt[{}] ReturnStmt", id.value));
              }
            },
        },
        stmt.data);
  }

  void DumpWhileStmt(const Block& enclosing, const WhileStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] WhileStmt{}", id.value, BreakLabelSuffix(s.break_label)));
    Indent();
    Line(
        std::format(
            "condition: Expr[{}] {}", s.condition.value,
            FormatExpr(enclosing, s.condition)));
    Line(std::format("scope (BlockId={}):", s.scope.value));
    Indent();
    DumpBlock(enclosing.child_scopes.Get(s.scope));
    Dedent();
    Dedent();
  }

  void DumpDoWhileStmt(
      const Block& enclosing, const DoWhileStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] DoWhileStmt{}", id.value,
            BreakLabelSuffix(s.break_label)));
    Indent();
    Line(
        std::format(
            "condition: Expr[{}] {}", s.condition.value,
            FormatExpr(enclosing, s.condition)));
    Line(std::format("scope (BlockId={}):", s.scope.value));
    Indent();
    DumpBlock(enclosing.child_scopes.Get(s.scope));
    Dedent();
    Dedent();
  }

  void DumpFieldInits(const std::vector<FieldInit>& field_inits) {
    if (field_inits.empty()) {
      Line("field_inits: (none)");
      return;
    }
    // Each initializer's value expr lives in the enclosing block and is dumped
    // there with the other exprs; reference it by id.
    Line("field_inits:");
    Indent();
    for (const FieldInit& init : field_inits) {
      Line(
          std::format(
              "Field[{}] = Expr[{}]", init.target.value, init.value.value));
    }
    Dedent();
  }

  void DumpClosureExpr(const ClosureExpr& construct) {
    Line(std::format("closure: Closure[{}]", construct.closure.value));
    DumpFieldInits(construct.field_inits);
  }

  void DumpForStmt(const Block& enclosing, const ForStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] ForStmt{}", id.value, BreakLabelSuffix(s.break_label)));
    Indent();
    Line("init:");
    Indent();
    for (std::size_t i = 0; i < s.init.size(); ++i) {
      std::visit(
          Overloaded{
              [&](const ForInitDecl& d) {
                const std::string init_str = std::format(
                    " = Expr[{}] {}", d.init.value,
                    FormatExpr(enclosing, d.init));
                Line(
                    std::format(
                        "[{}] decl LocalRef[var={}]{}{}", i,
                        d.induction_var.value,
                        FormatName(
                            NameOf(code_->named_locals, d.induction_var)),
                        init_str));
              },
              [&](const ForInitExpr& e) {
                Line(
                    std::format(
                        "[{}] expr Expr[{}] {}", i, e.expr.value,
                        FormatExpr(enclosing, e.expr)));
              },
          },
          s.init[i]);
    }
    Dedent();
    if (s.condition.has_value()) {
      Line(
          std::format(
              "condition: Expr[{}] {}", s.condition->value,
              FormatExpr(enclosing, *s.condition)));
    } else {
      Line("condition: <none>");
    }
    Line("step:");
    Indent();
    for (std::size_t i = 0; i < s.step.size(); ++i) {
      Line(
          std::format(
              "[{}] Expr[{}] {}", i, s.step[i].value,
              FormatExpr(enclosing, s.step[i])));
    }
    Dedent();
    Line(std::format("scope (BlockId={}):", s.scope.value));
    Indent();
    DumpBlock(enclosing.child_scopes.Get(s.scope));
    Dedent();
    Dedent();
  }

  void DumpBlockStmt(const Block& enclosing, const BlockStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] BlockStmt scope=BlockId{{{}}}{}", id.value, s.scope.value,
            BreakLabelSuffix(s.break_label)));
    Indent();
    DumpBlock(enclosing.child_scopes.Get(s.scope));
    Dedent();
  }

  void DumpTryStmt(const Block& enclosing, const TryStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] TryStmt body=BlockId{{{}}} caught=Local[{}] "
            "handler=BlockId{{{}}}",
            id.value, s.body.value, s.caught.value, s.handler.value));
    Indent();
    DumpBlock(enclosing.child_scopes.Get(s.body));
    DumpBlock(enclosing.child_scopes.Get(s.handler));
    Dedent();
  }

  void DumpFinallyStmt(
      const Block& enclosing, const FinallyStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] FinallyStmt body=BlockId{{{}}} cleanup=BlockId{{{}}}",
            id.value, s.body.value, s.cleanup.value));
    Indent();
    DumpBlock(enclosing.child_scopes.Get(s.body));
    DumpBlock(enclosing.child_scopes.Get(s.cleanup));
    Dedent();
  }

  void DumpRaiseStmt(const Block& enclosing, const RaiseStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] RaiseStmt effect=Expr[{}]", id.value, s.effect.value));
    Indent();
    Line(
        std::format(
            "Expr[{}] {}", s.effect.value, FormatExpr(enclosing, s.effect)));
    Dedent();
  }

  void DumpExprStmt(const ExprStmt& s, const Block& enclosing, StmtId id) {
    Line(
        std::format("Stmt[{}] ExprStmt expr=Expr[{}]", id.value, s.expr.value));
    Indent();
    Line(
        std::format(
            "Expr[{}] {}", s.expr.value, FormatExpr(enclosing, s.expr)));
    Dedent();
  }

  void DumpIfStmt(const Block& enclosing, const IfStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] IfStmt cond=Expr[{}] {}", id.value, s.condition.value,
            FormatExpr(enclosing, s.condition)));
    Indent();
    Line(std::format("then_scope (BlockId={}):", s.then_scope.value));
    Indent();
    DumpBlock(enclosing.child_scopes.Get(s.then_scope));
    Dedent();
    if (s.else_scope.has_value()) {
      Line(std::format("else_scope (BlockId={}):", s.else_scope->value));
      Indent();
      DumpBlock(enclosing.child_scopes.Get(*s.else_scope));
      Dedent();
    } else {
      Line("else_scope: <none>");
    }
    Dedent();
  }

  void DumpSwitchStmt(const Block& enclosing, const SwitchStmt& s, StmtId id) {
    Line(
        std::format(
            "Stmt[{}] SwitchStmt discriminant=Expr[{}] {}", id.value,
            s.discriminant.value, FormatExpr(enclosing, s.discriminant)));
    Indent();
    for (const SwitchCase& selected : s.cases) {
      std::string values;
      for (const std::int64_t value : selected.values) {
        values += std::format("{}{}", values.empty() ? "" : ", ", value);
      }
      Line(std::format("case {} (BlockId={}):", values, selected.body.value));
      Indent();
      DumpBlock(enclosing.child_scopes.Get(selected.body));
      Dedent();
    }
    if (s.default_body.has_value()) {
      Line(std::format("default_body (BlockId={}):", s.default_body->value));
      Indent();
      DumpBlock(enclosing.child_scopes.Get(*s.default_body));
      Dedent();
    } else {
      Line("default_body: <none>");
    }
    Dedent();
  }

  std::string out_;
  int indent_ = 0;
  std::vector<const Class*> scope_stack_;
  // The classes the walk has already printed, so a class reached by
  // containment is not printed a second time at the top level.
  std::set<std::size_t> dumped_;
  const CompilationUnit* unit_ = nullptr;
  const CallableCode* code_ = nullptr;
};

}  // namespace

auto DumpMir(const CompilationUnit& unit) -> std::string {
  MirDumper dumper;
  return dumper.Dump(unit);
}

auto DumpType(const CompilationUnit& unit, TypeId type) -> std::string {
  MirDumper dumper;
  return dumper.DumpType(unit, type);
}

}  // namespace lyra::mir
