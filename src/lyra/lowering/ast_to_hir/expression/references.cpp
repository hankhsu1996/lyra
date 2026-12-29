#include "lyra/lowering/ast_to_hir/expression/references.hpp"

#include <expected>
#include <format>
#include <string>
#include <utility>

#include <slang/ast/Expression.h>
#include <slang/ast/HierarchicalReference.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/clocking_block.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_decl.hpp"
#include "lyra/lowering/ast_to_hir/expression/selects.hpp"
#include "lyra/lowering/ast_to_hir/expression/view_names.hpp"
#include "lyra/lowering/ast_to_hir/expression/virtual_interface.hpp"
#include "lyra/lowering/ast_to_hir/integral_constant.hpp"
#include "lyra/lowering/ast_to_hir/std_classes.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// True when the symbol is the `this` handle (LRM 8.11) of the scope that
// declares it. The front end synthesizes one such variable per scope that can
// name the current instance -- a non-static method, a constraint block, and
// the class itself, whose property initializers may name it -- and which
// variable it is, is that scope's own answer.
auto IsCurrentInstanceHandle(const slang::ast::Symbol& sym) -> bool {
  const auto* variable = sym.as_if<slang::ast::VariableSymbol>();
  if (variable == nullptr) return false;
  const slang::ast::Scope* scope = sym.getParentScope();
  if (scope == nullptr) return false;
  const slang::ast::Symbol& declaring = scope->asSymbol();
  if (const auto* sub = declaring.as_if<slang::ast::SubroutineSymbol>()) {
    return sub->thisVar == variable;
  }
  if (const auto* cls = declaring.as_if<slang::ast::ClassType>()) {
    return cls->thisVar == variable;
  }
  if (const auto* con = declaring.as_if<slang::ast::ConstraintBlockSymbol>()) {
    return con->thisVar == variable;
  }
  return false;
}

// Whether `var` is a formal passed by reference that is valid only while its
// call runs, since its actual may be an automatic of the caller: any `ref` but
// a `ref static`, which is passed only storage that lasts the whole run (LRM
// 13.5.2).
auto IsValidOnlyForItsCall(const slang::ast::VariableSymbol& var) -> bool {
  const auto* formal = var.as_if<slang::ast::FormalArgumentSymbol>();
  return formal != nullptr &&
         formal->direction == slang::ast::ArgumentDirection::Ref &&
         !formal->flags.has(slang::ast::VariableFlags::RefStatic);
}

}  // namespace

// Total over slang's symbol kinds with no `default`: a kind that ought to lower
// to a real referent must not hide in a catch-all and surface as a spurious
// "unsupported" -- the failure mode that let a hierarchically reached parameter
// read as an unsupported reference. Listing every kind forces a deliberate
// classification of each (a plausible referent like a specparam is a conscious
// entry, not a silent omission), and a kind added by a future slang release
// fails to compile until it is classified here.
auto ResolveReferent(
    const slang::ast::ValueSymbol& value, const WalkFrame& frame,
    source::SpanId span) -> diag::Result<NamedReferent> {
  using slang::ast::SymbolKind;
  const auto declared = [&](Referent kind) -> diag::Result<NamedReferent> {
    return NamedReferent{.symbol = &value, .kind = kind};
  };
  switch (value.kind) {
    // A modport gives its port identifiers a name space of their own (LRM
    // 25.5.4), in which a name either stands for the interface item the view
    // named it after or is one the view computed and the interface declares
    // nowhere. Which of the two a name is, is a property of the declaration.
    case SymbolKind::ModportPort: {
      const auto& port = value.as<slang::ast::ModportPortSymbol>();
      if (ViewDefinesTheName(port)) {
        return declared(Referent::kViewDefinedName);
      }
      const auto* item =
          port.internalSymbol == nullptr
              ? nullptr
              : port.internalSymbol->as_if<slang::ast::ValueSymbol>();
      if (item == nullptr) {
        return diag::Fail(
            span, diag::DiagCode::kUnsupportedExpressionForm,
            "a modport port connected to nothing inside its interface is not "
            "yet supported");
      }
      return ResolveReferent(*item, frame, span);
    }

    case SymbolKind::Parameter:
      return declared(Referent::kParameterConstant);
    case SymbolKind::EnumValue:
      return declared(Referent::kEnumConstant);
    case SymbolKind::ClassProperty:
      return declared(Referent::kClassProperty);
    // One front-end kind, two referents: a variable a body declares, and the
    // handle to the object a method was invoked on (LRM 8.11), which declares
    // no storage and reaches no cell. Being total over the front end's kinds
    // cannot tell these apart, because the front end does not separate them.
    case SymbolKind::Variable:
      return declared(
          IsCurrentInstanceHandle(value) ? Referent::kThisHandle
                                         : Referent::kVariableStorage);
    // A `ref static` formal names a static variable and is declared in an
    // automatic subroutine, and the standard does not say whether a sampled
    // value function reads it as that variable or as an automatic, whose past
    // value is its current one (LRM 13.5.2, 16.5.1).
    case SymbolKind::FormalArgument:
      if (frame.reads_sampled_values &&
          value.as<slang::ast::FormalArgumentSymbol>().flags.has(
              slang::ast::VariableFlags::RefStatic)) {
        return std::unexpected(
            diag::Make(
                span, diag::DiagCode::kErrorSampledValueOfARefStaticArgument,
                base::DiagMessage(
                    "the sampled value of the 'ref static' argument '{}' is "
                    "not defined",
                    value.name))
                .WithNote(
                    "read the sampled value of the variable the call passes, "
                    "where the call is written"));
      }
      return declared(Referent::kVariableStorage);
    case SymbolKind::Iterator:
      return declared(Referent::kVariableStorage);
    case SymbolKind::PatternVar:
      return declared(Referent::kPatternBinding);
    case SymbolKind::Net:
      return declared(Referent::kNetStorage);

    // A specparam is a constant (LRM 6.20.4) and belongs with the two above by
    // what it is; it stands here because the front end declares it apart.
    case SymbolKind::Specparam:
      return declared(Referent::kSpecparam);

    // The rest of what a value reference can denote, each with its own
    // vocabulary in the standard.
    case SymbolKind::PrimitivePort:
      return declared(Referent::kPrimitivePort);
    // An input clockvar is the variable holding what its block last sampled
    // (LRM 14.13), read and waited on as any variable is; an output one names
    // no value (LRM 14.3) and is reached only by a drive.
    case SymbolKind::ClockVar: {
      const auto& clockvar = value.as<slang::ast::ClockVarSymbol>();
      if (!IsClockingInput(clockvar)) {
        return declared(Referent::kClockingOutput);
      }
      if (const auto refused = InputRefusal(clockvar)) {
        return diag::Fail(
            span, diag::DiagCode::kUnsupportedExpressionForm, *refused);
      }
      // Read for its sampled value, an input is what its block samples at its
      // event (LRM 16.5.1), which the scope declaring the block computes. One
      // sampling a signal by `#1step` samples that signal's sampled value
      // (LRM 14.13), so a name reaching the input from any other scope
      // denotes the signal, reached as the name reached the block.
      if (frame.reads_sampled_values &&
          clockvar.getParentScope()->asSymbol().getParentScope() !=
              frame.reader_scope) {
        const slang::ast::ValueSymbol* signal = OneStepSignalOf(clockvar);
        if (signal == nullptr) {
          return diag::Fail(
              span, diag::DiagCode::kUnsupportedExpressionForm,
              "a sampled value of an input of a clocking block another scope "
              "declares is not yet supported unless the input samples by "
              "#1step a variable or net that scope declares");
        }
        return ResolveReferent(*signal, frame, span);
      }
      return declared(Referent::kVariableStorage);
    }
    case SymbolKind::LocalAssertionVar:
      return declared(Referent::kAssertionLocal);
    case SymbolKind::Field:
      return declared(Referent::kStructureMember);

    case SymbolKind::Unknown:
    case SymbolKind::Root:
    case SymbolKind::Definition:
    case SymbolKind::CompilationUnit:
    case SymbolKind::DeferredMember:
    case SymbolKind::TransparentMember:
    case SymbolKind::EmptyMember:
    case SymbolKind::PredefinedIntegerType:
    case SymbolKind::ScalarType:
    case SymbolKind::FloatingType:
    case SymbolKind::EnumType:
    case SymbolKind::PackedArrayType:
    case SymbolKind::FixedSizeUnpackedArrayType:
    case SymbolKind::DynamicArrayType:
    case SymbolKind::DPIOpenArrayType:
    case SymbolKind::AssociativeArrayType:
    case SymbolKind::QueueType:
    case SymbolKind::PackedStructType:
    case SymbolKind::UnpackedStructType:
    case SymbolKind::PackedUnionType:
    case SymbolKind::UnpackedUnionType:
    case SymbolKind::ClassType:
    case SymbolKind::CovergroupType:
    case SymbolKind::VoidType:
    case SymbolKind::NullType:
    case SymbolKind::CHandleType:
    case SymbolKind::StringType:
    case SymbolKind::EventType:
    case SymbolKind::UnboundedType:
    case SymbolKind::TypeRefType:
    case SymbolKind::UntypedType:
    case SymbolKind::SequenceType:
    case SymbolKind::PropertyType:
    case SymbolKind::VirtualInterfaceType:
    case SymbolKind::TypeAlias:
    case SymbolKind::ErrorType:
    case SymbolKind::ForwardingTypedef:
    case SymbolKind::NetType:
    case SymbolKind::TypeParameter:
    case SymbolKind::Port:
    case SymbolKind::MultiPort:
    case SymbolKind::InterfacePort:
    case SymbolKind::Modport:
    case SymbolKind::ModportClocking:
    case SymbolKind::Instance:
    case SymbolKind::InstanceBody:
    case SymbolKind::InstanceArray:
    case SymbolKind::Package:
    case SymbolKind::ExplicitImport:
    case SymbolKind::WildcardImport:
    case SymbolKind::Attribute:
    case SymbolKind::Genvar:
    case SymbolKind::GenerateBlock:
    case SymbolKind::GenerateBlockArray:
    case SymbolKind::ProceduralBlock:
    case SymbolKind::StatementBlock:
    case SymbolKind::Subroutine:
    case SymbolKind::ContinuousAssign:
    case SymbolKind::ElabSystemTask:
    case SymbolKind::GenericClassDef:
    case SymbolKind::MethodPrototype:
    case SymbolKind::UninstantiatedDef:
    case SymbolKind::ConstraintBlock:
    case SymbolKind::DefParam:
    case SymbolKind::Primitive:
    case SymbolKind::PrimitiveInstance:
    case SymbolKind::SpecifyBlock:
    case SymbolKind::Sequence:
    case SymbolKind::Property:
    case SymbolKind::AssertionPort:
    case SymbolKind::ClockingBlock:
    case SymbolKind::LetDecl:
    case SymbolKind::Checker:
    case SymbolKind::CheckerInstance:
    case SymbolKind::CheckerInstanceBody:
    case SymbolKind::RandSeqProduction:
    case SymbolKind::CovergroupBody:
    case SymbolKind::Coverpoint:
    case SymbolKind::CoverCross:
    case SymbolKind::CoverCrossBody:
    case SymbolKind::CoverageBin:
    case SymbolKind::TimingPath:
    case SymbolKind::PulseStyle:
    case SymbolKind::SystemTimingCheck:
    case SymbolKind::AnonymousProgram:
    case SymbolKind::NetAlias:
    case SymbolKind::ConfigBlock:
      return declared(Referent::kNotAValue);
  }
  throw InternalError("ResolveReferent: unknown slang SymbolKind");
}

namespace {

// The refusal for a declaration a value reference may denote and that nothing
// here lowers. Every kind the classification sends here is a construct, so
// every one names itself -- a reader who meets one can search for the
// construct and ask for it, which a shared sentence gives nobody. The set is
// closed by the classification above; a kind arriving from outside it has been
// misclassified there.
auto UnsupportedReferentMessage(Referent referent) -> base::DiagMessage {
  switch (referent) {
    // LRM 6.20.5.
    case Referent::kSpecparam:
      return base::DiagMessage("a 'specparam' is not yet supported");
    // LRM 29.
    case Referent::kPrimitivePort:
      return base::DiagMessage(
          "a port of a user-defined primitive is not yet supported");
    // LRM 14.3.
    case Referent::kClockingOutput:
      return base::DiagMessage(
          "this use of a clocking block's output is not yet supported");
    // LRM 16.10.
    case Referent::kAssertionLocal:
      return base::DiagMessage(
          "a local variable of an assertion is not yet supported");
    // LRM 7.2.
    case Referent::kStructureMember:
      return base::DiagMessage(
          "a structure or union member named on its own, rather than through "
          "the value that holds it, is not yet supported");
    case Referent::kPatternBinding:
    case Referent::kParameterConstant:
    case Referent::kEnumConstant:
    case Referent::kClassProperty:
    case Referent::kThisHandle:
    case Referent::kVariableStorage:
    case Referent::kNetStorage:
    case Referent::kViewDefinedName:
    case Referent::kNotAValue:
      break;
  }
  throw InternalError(
      "UnsupportedReferentMessage: a classification that is not a refusal was "
      "asked for the construct it refuses");
}

}  // namespace

auto FailOnUnsupportedReferent(Referent referent, source::SpanId span)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedNonVariableNamedReference,
      UnsupportedReferentMessage(referent));
}

namespace {

// A pattern-bound identifier (LRM 12.6) resolves to the `VariablePattern` node
// that declares it. That node is reached the same way from every context --
// the pattern lowering registered it on the unit before any body naming it was
// walked -- so one resolution serves the procedural, structural, and
// hierarchical entries alike.
auto MakePatternVarRefExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::PatternVarSymbol& sym, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr> {
  const auto pattern = unit_lowerer.LookupPatternVar(sym);
  if (!pattern.has_value()) {
    throw InternalError(
        "MakePatternVarRefExpr: pattern-bound identifier has no registered "
        "declaring pattern; the pattern lowering runs before any body that "
        "names it");
  }
  auto type_id = unit_lowerer.InternType(type, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::MakeRefExpr(
      hir::PatternVarRef{.pattern = *pattern}, *type_id,
      frame.InternSpan(span));
}

// A name of a variable or a constant the body declares, typed by the type the
// front end gave the name: a declaration assignment may name the variable it
// initializes (LRM 10.5), and that name is lowered before the declaration it
// names is complete.
auto MakeProceduralVarRefExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, hir::ProceduralVarId var,
    const slang::ast::Type& type, source::Span span)
    -> diag::Result<hir::Expr> {
  auto type_id = unit_lowerer.InternType(type, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::MakeRefExpr(
      hir::ProceduralVarRef{.var = var}, *type_id, frame.InternSpan(span));
}

// An enumeration's members are part of what the type is (LRM 6.19), so this
// value varies with the type and a type is already an artifact's axis. Where a
// block declares the enumeration itself, the blocks declare different types and
// are compiled apart for that reason rather than for this one.
auto MakeEnumValueExpr(
    const slang::ast::EnumValueSymbol& sym, hir::TypeId type,
    source::SpanId span) -> hir::Expr {
  const auto& cv = sym.getValue();
  if (!cv.isInteger()) {
    throw InternalError("MakeEnumValueExpr: enum value is not integral");
  }
  return MakeIntegralLiteralExpr(cv.integer(), type, span);
}

// A parameter read here is folded to the value one elaboration gave it. This
// unit's own and another instance's are folded as elaboration settled them,
// and a namespace's as that namespace published it. For this unit's own that
// holds only where the value varies with nothing but the parameterization of
// the unit, package or class declaring it, since a parameterization is an
// artifact of its own. One that varies with something else is resolved to its
// declaration instead -- one a generate block declares, which varies with the
// index; one the instance is handed when it is built (LRM 23.10.2), or works
// out from such a value, which varies per instance; and a constant a
// subroutine or a procedural block declares from either, which its body
// holds. One of these that every object of this unit holds alike is folded
// here too, each lowering folding its own value.
auto MakeParameterConstantExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::Symbol& sym, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr> {
  if (type.isUnbounded()) {
    return MakeUnevaluatedUnboundedExpr(unit_lowerer, frame, span);
  }
  auto type_id = unit_lowerer.InternType(type, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  auto value = unit_lowerer.ParameterValueOf(
      sym.as<slang::ast::ParameterSymbol>(), frame.InternSpan(span));
  if (!value) return std::unexpected(std::move(value.error()));
  return MakeConstantValueExpr(
      *std::move(value), *type_id, frame.InternSpan(span));
}

}  // namespace

auto MakeUnevaluatedUnboundedExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, source::Span span)
    -> hir::Expr {
  return hir::MakeIntLiteral(
      0, unit_lowerer.Unit().builtins.int_type, frame.InternSpan(span));
}

auto MakeEnumConstantExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::Symbol& sym, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr> {
  auto type_id = unit_lowerer.InternType(type, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  const auto* enumeration =
      unit_lowerer.Unit().types.Get(*type_id).As<hir::EnumType>();
  if (enumeration == nullptr) {
    return MakeEnumValueExpr(
        sym.as<slang::ast::EnumValueSymbol>(), *type_id,
        frame.InternSpan(span));
  }
  for (const hir::EnumMember& member :
       unit_lowerer.DefinitionOf(*enumeration).members) {
    if (member.name == sym.name) {
      return MakeIntegerLiteralFromConstant(
          member.value, *type_id, frame.InternSpan(span));
    }
  }
  throw InternalError(
      std::format(
          "MakeEnumConstantExpr: the enumeration holding '{}' declares no "
          "member of that name",
          sym.name));
}

namespace {

// LRM 7.12.4: a reference to an array-method `with`-clause iteration element
// (`item`) lowers to an `IterationBindingRef` naming `clause` and the element
// role, typed by its own reference type. The element is one of the clause's two
// iteration parameters, not a variable of the enclosing scope, so neither pass
// class's variable storage is consulted.
auto MakeIterationElementRefExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::NamedValueExpression& named, hir::WithClauseDepth clause,
    source::Span span) -> diag::Result<hir::Expr> {
  auto type_id = unit_lowerer.InternExpressionType(named, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return MakeRefExpr(
      hir::IterationBindingRef{
          .clause = clause, .role = hir::IterationBindingRole::kElement},
      *type_id, frame.InternSpan(span));
}

// A read of a property Lyra's definitions hold weakly (LRM 8.30.3): the object
// the weak handle refers to, or null, as the property's declared type sees it.
auto LowerReadWeaklyHeld(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::ClassPropertySymbol& prop, hir::TypeId read_as,
    source::Span span) -> diag::Result<hir::Expr> {
  auto stored = LowerWeaklyHeldStorage(unit_lowerer, frame, prop, span);
  if (!stored) return std::unexpected(std::move(stored.error()));
  return hir::Expr{
      .type = read_as,
      .data =
          hir::CallExpr{
              .callee =
                  hir::BuiltinMethodRef{
                      .method = support::BuiltinFn::kWeakUpgrade,
                      .receiver = frame.Exprs().Add(*std::move(stored))},
              .arguments = {}},
      .span = frame.InternSpan(span)};
}

auto MakeClassPropertyRefExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::Symbol& sym, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr> {
  // A name of a covergroup's options is lowered as those options wherever it
  // is written (LRM 19.10), so it is no property of a class here.
  if (IsCovergroupMember(sym)) {
    throw InternalError(
        "MakeClassPropertyRefExpr: a covergroup's options reached the "
        "lowering of a class property");
  }
  const auto& prop = sym.as<slang::ast::ClassPropertySymbol>();
  // A reference reads the storage it reaches, which for the variable of a
  // covergroup extending a base's is the base's (LRM 19.4.1).
  const slang::ast::ClassPropertySymbol* held =
      InheritedCovergroupProperty(prop);
  auto type_id =
      unit_lowerer.InternType(held == nullptr ? type : held->getType(), span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  // LRM 8.9: a static-lifetime property belongs to the type rather than to any
  // object of it, so its reference form carries neither the enclosing method's
  // receiver nor a fabricated stand-in. Instance properties and static
  // properties take structurally disjoint reference primaries.
  if (prop.lifetime == slang::ast::VariableLifetime::Static) {
    auto property = unit_lowerer.ResolveStaticPropertyTarget(frame, prop, span);
    if (!property) return std::unexpected(std::move(property.error()));
    return hir::MakeValueTargetRefExpr(
        *property, *type_id, frame.InternSpan(span));
  }
  if (IsHeldWeakly(prop)) {
    return LowerReadWeaklyHeld(unit_lowerer, frame, prop, *type_id, span);
  }
  const auto& owner_class =
      sym.getParentScope()->asSymbol().as<slang::ast::ClassType>();
  auto target = unit_lowerer.MakeClassPropertyTarget(owner_class, prop, span);
  if (!target) {
    return std::unexpected(std::move(target.error()));
  }
  // A covergroup a class embeds names the embedding object's properties as
  // if it were that object (LRM 19.4).
  if (ReachedThroughEmbedding(frame, sym)) {
    return hir::Expr{
        .type = *type_id,
        .data =
            hir::ClassPropertyAccessExpr{
                .base_value = EmbeddingObject(frame, span),
                .target = *std::move(target)},
        .span = frame.InternSpan(span)};
  }
  return hir::MakeRefExpr(
      hir::ClassPropertyRef{.target = *std::move(target)}, *type_id,
      frame.InternSpan(span));
}

// LRM 8.11 `this` standing on its own: the source asks for the object itself
// rather than for something reached through it. Every qualifying use is
// answered where the qualification is lowered, so what arrives here is the
// handle, which is a primary of the expression grammar exactly as `null` is.
auto MakeCurrentInstanceHandleExpr(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::Type& type, source::Span span)
    -> diag::Result<hir::Expr> {
  auto type_id = unit_lowerer.InternType(type, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::MakeRefExpr(hir::ThisHandle{}, *type_id, frame.InternSpan(span));
}

// The same keyword where no object is running. A structural expression and a
// hierarchical path both reach a scope rather than an invocation, so there is
// no receiver for the handle to refer to.
auto FailOnCurrentInstanceHandle(source::SpanId span)
    -> diag::Result<hir::Expr> {
  // LRM 8.11.
  return diag::Fail(
      span, diag::DiagCode::kUnsupportedExpressionForm,
      "'this' names the object a method was called on, and there is none "
      "here");
}

// Lowers a reference to a value that has a cell -- a variable or a net --
// wherever that cell lives, through the one resolver. Shared by every
// named-value entry once each has classified what the name denotes, which is
// what lets the resolver answer about storage alone.
auto LowerValueRef(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::ValueSymbol& value, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr> {
  auto type_id = unit_lowerer.InternType(type, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  auto target = unit_lowerer.ResolveValueTarget(
      frame, value, unit_lowerer.StartOf(frame, value, {}), span);
  if (!target) return std::unexpected(std::move(target.error()));
  return hir::MakeValueTargetRefExpr(*target, *type_id, frame.InternSpan(span));
}

}  // namespace

auto NamesCurrentInstance(const slang::ast::Expression& expr) -> bool {
  const auto* named = expr.as_if<slang::ast::NamedValueExpression>();
  return named != nullptr && IsCurrentInstanceHandle(named->symbol);
}

auto LowerImplicitMemberExpr(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::Symbol& member, const slang::ast::Type& type,
    source::Span span) -> diag::Result<hir::Expr> {
  if (member.kind == slang::ast::SymbolKind::ClassProperty) {
    return MakeClassPropertyRefExpr(unit_lowerer, frame, member, type, span);
  }
  // A value parameter of a parameterized class (LRM 8.25) is fixed by the
  // specialization the class is, so it names a value already known and folds
  // exactly as the bare name does.
  if (member.kind == slang::ast::SymbolKind::Parameter) {
    return MakeParameterConstantExpr(unit_lowerer, frame, member, type, span);
  }
  // LRM 8.11.
  return diag::Fail(
      frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
      "'this' qualifies a property, a value parameter, or a method of the "
      "current object, and this member is none of them");
}

auto LowerNamedValueProc(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::NamedValueExpression& named) -> diag::Result<hir::Expr> {
  auto& unit_lowerer = proc.Owner();
  const auto span = frontend::SpanOf(named.sourceRange);
  const auto& sym = named.symbol;

  if (auto clause = frame.FindIterationClause(sym)) {
    return MakeIterationElementRefExpr(
        unit_lowerer, frame, named, *clause, span);
  }
  // The object a call of `randomize()` randomizes, named in the call's
  // constraints and listed arguments by the variable the front end gives it
  // (LRM 18.7, 18.11).
  if (&sym == frame.randomized_object) {
    auto type_id = unit_lowerer.InternExpressionType(named, span);
    if (!type_id) return std::unexpected(std::move(type_id.error()));
    return hir::MakeRefExpr(
        hir::RandomizedObject{}, *type_id, frame.InternSpan(span));
  }
  if (const auto* filled = unit_lowerer.NameFilledDuringElaboration(sym)) {
    return LowerValueRef(unit_lowerer, frame, *filled, *named.type, span);
  }

  auto resolved = ResolveReferent(sym, frame, frame.InternSpan(span));
  if (!resolved) return std::unexpected(std::move(resolved.error()));
  const slang::ast::ValueSymbol& target = *resolved->symbol;
  const Referent referent = resolved->kind;
  switch (referent) {
    // A name a view offers lives in the modport's own name space (LRM 25.5.4),
    // and a plain identifier resolves against the scope's own members, so no
    // spelling reaches one here.
    case Referent::kViewDefinedName:
      throw InternalError(
          "LowerNamedValueProc: a plain identifier does not reach a name a "
          "view offers");
    case Referent::kParameterConstant:
      return MakeParameterConstantExpr(
          unit_lowerer, frame, target, *named.type, span);
    case Referent::kEnumConstant:
      return MakeEnumConstantExpr(
          unit_lowerer, frame, target, *named.type, span);
    // Inside an instance method, a class property named without an explicit
    // handle (LRM 8.4) reaches the invoking object through the method's
    // receiver, so it lowers to a receiver-relative property reference.
    case Referent::kClassProperty:
      return MakeClassPropertyRefExpr(
          unit_lowerer, frame, target, *named.type, span);
    case Referent::kThisHandle:
      return MakeCurrentInstanceHandleExpr(
          unit_lowerer, frame, *named.type, span);
    case Referent::kPatternBinding:
      return MakePatternVarRefExpr(
          unit_lowerer, frame, target.as<slang::ast::PatternVarSymbol>(),
          *named.type, span);
    // Subroutine formals (LRM 13.5) and foreach iterators (LRM 12.7.3) are
    // variable-family symbols too, so this arm covers a name bound to the
    // enclosing body's own storage as well as one naming a cell elsewhere. The
    // lexical binding wins: only a name the body holds no variable for -- one
    // declared outside it, or a static, which the scope or class around the
    // body declares wherever it is written (LRM 6.21) -- is a value reached as
    // storage outside the body.
    case Referent::kVariableStorage: {
      const auto& var = target.as<slang::ast::VariableSymbol>();
      // A branch its fork does not wait for can outlast the call, so LRM 9.3.2
      // forbids it to name such a formal. The front end refuses that unless a
      // tolerant reading relaxed it, which keeps none of the caller's storage
      // alive for the branch either.
      if (frame.within_detached_branch && IsValidOnlyForItsCall(var)) {
        return std::unexpected(
            diag::Make(
                frame.InternSpan(span),
                diag::DiagCode::kErrorInvalidFrontendSemantics,
                base::DiagMessage(
                    "'ref' argument '{}' cannot be used in a 'join_any' or "
                    "'join_none' branch, which can run after the call that "
                    "passed it has returned",
                    var.name))
                .WithNote(
                    "copy it into a variable the fork declares, or declare it "
                    "'ref static' if only static variables are passed to it"));
      }
      if (auto local = proc.LookupProceduralVar(var)) {
        return MakeProceduralVarRefExpr(
            unit_lowerer, frame, *local, *named.type, span);
      }
      return LowerValueRef(unit_lowerer, frame, var, *named.type, span);
    }
    // A net (LRM 6.5) is always a structural signal, never a procedural local.
    case Referent::kNetStorage:
      return LowerValueRef(unit_lowerer, frame, target, *named.type, span);
    // A local variable of a sequence or property is named only inside the
    // instance declaring it, which declared it before its body was walked
    // (LRM 16.10).
    case Referent::kAssertionLocal: {
      const auto local = proc.LookupProceduralVar(target);
      if (!local.has_value()) {
        throw InternalError(
            "LowerNamedValueProc: a local variable of a sequence or property "
            "named outside the instance declaring it");
      }
      return MakeProceduralVarRefExpr(
          unit_lowerer, frame, *local, *named.type, span);
    }
    case Referent::kSpecparam:
    case Referent::kPrimitivePort:
    case Referent::kClockingOutput:
    case Referent::kStructureMember:
      return FailOnUnsupportedReferent(referent, frame.InternSpan(span));
    case Referent::kNotAValue:
      throw InternalError(
          "LowerNamedValueProc: a named value resolved to a declaration that "
          "denotes no value");
  }
  throw InternalError("LowerNamedValueProc: unknown Referent");
}

// LRM 23.6 hierarchical reference. A reached constant folds to its value; a
// reached cell is reached from where the name starts -- here, through an
// interface port (LRM 25.3), or where its upward search landed (LRM 23.8) --
// since that is what differs between the instances a unit serves.
auto LowerHierarchicalValue(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::HierarchicalValueExpression& hve)
    -> diag::Result<hir::Expr> {
  const auto span = frontend::SpanOf(hve.sourceRange);

  auto resolved = ResolveReferent(hve.symbol, frame, frame.InternSpan(span));
  if (!resolved) return std::unexpected(std::move(resolved.error()));
  const slang::ast::ValueSymbol& target = *resolved->symbol;
  const Referent referent = resolved->kind;
  switch (referent) {
    // A name the view defined for itself is on no member list (LRM 25.5.4), so
    // it resolves against the view rather than against the members. An item the
    // view named without an expression is the interface's own item, and is
    // reached the way every other name on that instance is.
    case Referent::kViewDefinedName:
      return LowerRoutedViewName(unit_lowerer, frame, hve, span);
    // A constant folds to its value -- one of another instance always, one of
    // this instance where the specialization fixes it or every object of the
    // unit holds it alike. Any other of this instance, held by each object
    // built from its scope, is reached there as a variable is.
    case Referent::kParameterConstant: {
      if (unit_lowerer.ReadsParameterFromCell(
              target.as<slang::ast::ParameterSymbol>())) {
        auto type_id = unit_lowerer.InternExpressionType(hve, span);
        if (!type_id) return std::unexpected(std::move(type_id.error()));
        auto reached = unit_lowerer.ResolveValueTarget(
            frame, target, unit_lowerer.StartOf(frame, hve.symbol, hve.ref),
            span);
        if (!reached) return std::unexpected(std::move(reached.error()));
        return hir::MakeValueTargetRefExpr(
            *reached, *type_id, frame.InternSpan(span));
      }
      return MakeParameterConstantExpr(
          unit_lowerer, frame, target, *hve.type, span);
    }
    case Referent::kEnumConstant:
      return MakeEnumConstantExpr(unit_lowerer, frame, target, *hve.type, span);
    // A path through the design hierarchy ends at an object, and a property is
    // reached from there by the member access that names it (LRM 8.4), so no
    // spelling makes a property the end of the path: the class scope resolution
    // operator is refused after a dotted path, and a package-scoped class is
    // resolved as a name rather than as a hierarchy walk.
    case Referent::kClassProperty:
      throw InternalError(
          "LowerHierarchicalValue: a hierarchical path ends at an object, not "
          "at a property of one");
    case Referent::kThisHandle:
      return FailOnCurrentInstanceHandle(frame.InternSpan(span));
    case Referent::kSpecparam:
    case Referent::kPrimitivePort:
    case Referent::kClockingOutput:
    case Referent::kAssertionLocal:
    case Referent::kStructureMember:
      return FailOnUnsupportedReferent(referent, frame.InternSpan(span));
    case Referent::kNotAValue:
      throw InternalError(
          "hierarchical value lowering: a path resolved to a declaration that "
          "denotes no value");
    case Referent::kPatternBinding:
      return MakePatternVarRefExpr(
          unit_lowerer, frame, target.as<slang::ast::PatternVarSymbol>(),
          *hve.type, span);
    case Referent::kVariableStorage:
    case Referent::kNetStorage: {
      auto type_id = unit_lowerer.InternExpressionType(hve, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      auto reached = unit_lowerer.ResolveValueTarget(
          frame, target, unit_lowerer.StartOf(frame, hve.symbol, hve.ref),
          span);
      if (!reached) return std::unexpected(std::move(reached.error()));
      return hir::MakeValueTargetRefExpr(
          *reached, *type_id, frame.InternSpan(span));
    }
  }
  throw InternalError("LowerHierarchicalValue: unknown Referent");
}

auto LowerNamedValueStructural(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::NamedValueExpression& named) -> diag::Result<hir::Expr> {
  const auto span = frontend::SpanOf(named.sourceRange);
  const auto& sym = named.symbol;
  if (auto clause = frame.FindIterationClause(sym)) {
    return MakeIterationElementRefExpr(
        unit_lowerer, frame, named, *clause, span);
  }
  if (const auto* filled = unit_lowerer.NameFilledDuringElaboration(sym)) {
    return LowerValueRef(unit_lowerer, frame, *filled, *named.type, span);
  }
  auto resolved = ResolveReferent(sym, frame, frame.InternSpan(span));
  if (!resolved) return std::unexpected(std::move(resolved.error()));
  const slang::ast::ValueSymbol& target = *resolved->symbol;
  const Referent referent = resolved->kind;
  switch (referent) {
    // As in a process: a plain identifier resolves against the scope's own
    // members, and a name a view offers lives in the modport's name space.
    case Referent::kViewDefinedName:
      throw InternalError(
          "LowerNamedValueStructural: a plain identifier does not reach a name "
          "a view offers");
    case Referent::kParameterConstant:
      return MakeParameterConstantExpr(
          unit_lowerer, frame, target, *named.type, span);
    case Referent::kEnumConstant:
      return MakeEnumConstantExpr(
          unit_lowerer, frame, target, *named.type, span);
    case Referent::kPatternBinding:
      return MakePatternVarRefExpr(
          unit_lowerer, frame, target.as<slang::ast::PatternVarSymbol>(),
          *named.type, span);
    case Referent::kVariableStorage:
    case Referent::kNetStorage:
      return LowerValueRef(unit_lowerer, frame, target, *named.type, span);
    // A static property (LRM 8.9) belongs to the type rather than to an object
    // of it, so it is reached without a receiver and reads here exactly as it
    // does in a process -- a structural expression stands in the same scope a
    // process of it does, so it counts the same distance to the instance
    // replicating the class. An instance property is reachable only through a
    // receiver, which a structural expression has none of.
    case Referent::kClassProperty: {
      const auto& prop = target.as<slang::ast::ClassPropertySymbol>();
      if (prop.lifetime == slang::ast::VariableLifetime::Static) {
        return MakeClassPropertyRefExpr(
            unit_lowerer, frame, target, *named.type, span);
      }
      return diag::Fail(
          frame.InternSpan(span),
          diag::DiagCode::kUnsupportedStructuralExpressionForm,
          "a non-static class property is reached only through an object, "
          "and an expression outside procedural code has none");
    }
    case Referent::kThisHandle:
      return FailOnCurrentInstanceHandle(frame.InternSpan(span));
    case Referent::kSpecparam:
    case Referent::kPrimitivePort:
    case Referent::kClockingOutput:
    case Referent::kAssertionLocal:
    case Referent::kStructureMember:
      return FailOnUnsupportedReferent(referent, frame.InternSpan(span));
    case Referent::kNotAValue:
      throw InternalError(
          "LowerNamedValueStructural: a named value resolved to a declaration "
          "that denotes no value");
  }
  throw InternalError("LowerNamedValueStructural: unknown Referent");
}

auto LowerArbitrarySymbol(
    UnitLowerer& unit_lowerer, WalkFrame frame,
    const slang::ast::ArbitrarySymbolExpression& named, source::Span span)
    -> diag::Result<hir::Expr> {
  const RouteOrigin origin =
      unit_lowerer.StartOf(frame, *named.symbol, named.hierRef);
  const auto refuse = [&] {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
        "a name standing for a declaration other than a variable, a net or "
        "an instance is not yet supported here");
  };
  if (const auto* value = named.symbol->as_if<slang::ast::ValueSymbol>()) {
    auto resolved = ResolveReferent(*value, frame, frame.InternSpan(span));
    if (!resolved) return std::unexpected(std::move(resolved.error()));
    switch (resolved->kind) {
      case Referent::kVariableStorage:
      case Referent::kNetStorage: {
        auto type_id = unit_lowerer.InternType(value->getType(), span);
        if (!type_id) return std::unexpected(std::move(type_id.error()));
        auto reached = unit_lowerer.ResolveValueTarget(
            frame, *resolved->symbol, origin, span);
        if (!reached) return std::unexpected(std::move(reached.error()));
        return hir::MakeValueTargetRefExpr(
            *reached, *type_id, frame.InternSpan(span));
      }
      case Referent::kParameterConstant:
      case Referent::kEnumConstant:
      case Referent::kSpecparam:
      case Referent::kClassProperty:
      case Referent::kThisHandle:
      case Referent::kPatternBinding:
      case Referent::kViewDefinedName:
      case Referent::kPrimitivePort:
      case Referent::kClockingOutput:
      case Referent::kAssertionLocal:
      case Referent::kStructureMember:
      case Referent::kNotAValue:
        return refuse();
    }
    throw InternalError("LowerArbitrarySymbol: unknown Referent");
  }
  const auto* handle_type =
      named.type->getCanonicalType().as_if<slang::ast::VirtualInterfaceType>();
  if (handle_type == nullptr) {
    const auto* instance = named.symbol->as_if<slang::ast::InstanceSymbol>();
    if (instance == nullptr) {
      return refuse();
    }
    auto route =
        unit_lowerer.RouteToScopeOrRefuse(frame, instance->body, origin, span);
    if (!route) return std::unexpected(std::move(route.error()));
    const hir::TypeId object_type = unit_lowerer.ScopeClassTypeOf(
        unit_lowerer.ScopeClassOfInstance(*instance));
    return hir::MakeRefExpr(
        unit_lowerer.MakeRoutedObjectRef(
            frame.Current(), *std::move(route), object_type),
        object_type, frame.InternSpan(span));
  }
  // The type names the instance the name reached, whether it was written
  // directly, through a port bound to it, or with a modport selected; a
  // modport narrows what is reached through the value and not which instance
  // it is. Code reaching through a virtual interface reads what the instance
  // holds as the type's interface declares it, so an instance whose insides a
  // defparam, a bind, a configuration rule or a library list changed, which the
  // front end lets a handle hold only under a compatibility option, holds what
  // no such code reads correctly.
  if (!ElaboratedAsDeclared(handle_type->iface.body)) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
        "an interface instance whose hierarchy a defparam, a bind or a "
        "configuration changed, as a virtual interface's value, is not yet "
        "supported");
  }
  auto route = unit_lowerer.RouteToScopeOrRefuse(
      frame, handle_type->iface.body, origin, span);
  if (!route) return std::unexpected(std::move(route.error()));
  auto type_id = unit_lowerer.InternExpressionType(named, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  const hir::TypeId object_type = unit_lowerer.ScopeClassTypeOf(
      unit_lowerer.ScopeClassOfInstance(handle_type->iface));
  return hir::MakeRefExpr(
      unit_lowerer.MakeRoutedObjectRef(
          frame.Current(), *std::move(route), object_type),
      *type_id, frame.InternSpan(span));
}

auto LowerWeaklyHeldStorage(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const slang::ast::ClassPropertySymbol& prop, source::Span span)
    -> diag::Result<hir::Expr> {
  auto held = unit_lowerer.InternPropertyType(prop, span);
  if (!held) return std::unexpected(std::move(held.error()));
  const auto& owner_class =
      prop.getParentScope()->asSymbol().as<slang::ast::ClassType>();
  auto target = unit_lowerer.MakeClassPropertyTarget(owner_class, prop, span);
  if (!target) return std::unexpected(std::move(target.error()));
  return hir::MakeRefExpr(
      hir::ClassPropertyRef{.target = *std::move(target)}, *held,
      frame.InternSpan(span));
}

}  // namespace lyra::lowering::ast_to_hir
