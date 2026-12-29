#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/foreign_export.hpp"
#include "lyra/hir/foreign_import.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/ast_to_hir/accesses.hpp"
#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_answer.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_parameter.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/name_in_a_path.hpp"
#include "lyra/lowering/ast_to_hir/port_expression.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/support/dpi_abi.hpp"

namespace lyra::lowering::ast_to_hir {

auto DeclaringClassOf(const slang::ast::SubroutineSymbol& sym)
    -> const slang::ast::ClassType* {
  const slang::ast::Scope* scope = sym.getParentScope();
  if (scope == nullptr ||
      scope->asSymbol().kind != slang::ast::SymbolKind::ClassType) {
    return nullptr;
  }
  return &scope->asSymbol().as<slang::ast::ClassType>();
}

auto SubroutineOf(const slang::ast::Symbol& member)
    -> const slang::ast::SubroutineSymbol* {
  if (member.kind == slang::ast::SymbolKind::Subroutine) {
    return &member.as<slang::ast::SubroutineSymbol>();
  }
  if (member.kind == slang::ast::SymbolKind::MethodPrototype) {
    return member.as<slang::ast::MethodPrototypeSymbol>().getSubroutine();
  }
  return nullptr;
}

auto IsMadeOnAnObject(
    const slang::ast::CallExpression& call,
    const slang::ast::SubroutineSymbol& callee) -> bool {
  return call.thisClass() != nullptr ||
         (DeclaringClassOf(callee) != nullptr &&
          !callee.flags.has(slang::ast::MethodFlags::Static));
}

auto ParamDirectionOf(const slang::ast::FormalArgumentSymbol& formal)
    -> hir::ParamDirection {
  switch (formal.direction) {
    case slang::ast::ArgumentDirection::In:
      return hir::ParamDirection::kInput;
    case slang::ast::ArgumentDirection::Out:
      return hir::ParamDirection::kOutput;
    case slang::ast::ArgumentDirection::InOut:
      return hir::ParamDirection::kInOut;
    case slang::ast::ArgumentDirection::Ref:
      return formal.flags.has(slang::ast::VariableFlags::Const)
                 ? hir::ParamDirection::kConstRef
                 : hir::ParamDirection::kRef;
  }
  throw InternalError("ParamDirectionOf: unknown ArgumentDirection");
}

auto ViewDefinesTheName(const slang::ast::Symbol& item) -> bool {
  const auto* port = item.as_if<slang::ast::ModportPortSymbol>();
  return port != nullptr && port->explicitConnection != nullptr;
}

auto ViewNameDesignatesStorage(const slang::ast::ModportPortSymbol& port)
    -> bool {
  return port.direction != slang::ast::ArgumentDirection::In ||
         NamesStorage(ViewExpressionOf(port));
}

auto ViewExpressionOf(const slang::ast::ModportPortSymbol& port)
    -> const slang::ast::Expression& {
  const slang::ast::Expression* connection = port.getConnectionExpr();
  if (connection == nullptr) {
    throw InternalError(
        "ViewExpressionOf: a name the view defines is the expression it was "
        "written with");
  }
  return *connection;
}

auto ModportReadName(std::string_view modport, std::string_view port)
    -> std::string {
  return std::format("modport read {} {}", modport, port);
}

auto PortDefaultName(std::string_view port) -> std::string {
  return std::format("port default {}", port);
}

auto ArgumentDefaultName(std::string_view subroutine, std::string_view formal)
    -> std::string {
  return std::format("argument default {} {}", subroutine, formal);
}

auto ClockingEventName(std::string_view block, std::size_t entry)
    -> std::string {
  return std::format("clocking event {} {}", block, entry);
}

auto ClockingConditionName(std::string_view block, std::size_t entry)
    -> std::string {
  return std::format("clocking condition {} {}", block, entry);
}

auto ClockingLandingName(std::string_view block, std::string_view clockvar)
    -> std::string {
  return std::format("clocking landing {} {}", block, clockvar);
}

auto ClockingBlockEventName() -> std::string_view {
  return "clocking block event";
}

auto ClockingDrivingVariableName(std::string_view named_after) -> std::string {
  return std::format("{} driving variable", named_after);
}

namespace {

// Whether `place` names bits of a packed value, or a join of places, which no
// reference binds (LRM 13.5.2).
auto NamesNoSingleStorage(const slang::ast::Expression& place) -> bool {
  const auto within = [](const slang::ast::Expression& value) {
    return value.type->isIntegral() || NamesNoSingleStorage(value);
  };
  if (const auto* element =
          place.as_if<slang::ast::ElementSelectExpression>()) {
    return within(element->value());
  }
  if (const auto* range = place.as_if<slang::ast::RangeSelectExpression>()) {
    return within(range->value());
  }
  if (const auto* member = place.as_if<slang::ast::MemberAccessExpression>()) {
    return within(member->value());
  }
  return place.as_if<slang::ast::ConcatenationExpression>() != nullptr ||
         place.as_if<slang::ast::StreamingConcatenationExpression>() != nullptr;
}

// The function evaluating `formal`'s default, or nothing where it has none or
// this unit evaluates it in no subroutine of its own.
auto DefaultEvaluatorOf(
    const UnitLowerer& unit_lowerer,
    const slang::ast::FormalArgumentSymbol& formal)
    -> std::optional<hir::StructuralSubroutineId> {
  const slang::ast::Expression* default_value = formal.getDefaultValue();
  if (default_value == nullptr) return std::nullopt;
  return unit_lowerer.FindEvaluator(*default_value);
}

// What a value of `type` is presented to C as, alone or as a member of an
// aggregate (LRM 35.5.6, Annex H.7, Table H.1). The dispatch is on the declared
// type shape, not the bit width -- WYSIWYG (LRM 35.6.1.1) makes `int` (a C
// `int`) and `bit [31:0]` (canonical `svBitVecVal`) different representations
// though both are 32-bit 2-state.
//
//   `void`, `string`, `chandle`, a real    -> the C scalar
//   an enumeration                         -> what its base type is
//   scalar `bit` / `logic` (1 bit)         -> `svBit` / `svLogic`
//   predefined `byte`/`shortint`/`int`/`longint` (2-state) -> the C integer
//   every other packed type                -> canonical form of its width
//   a fixed-size unpacked array            -> a C array of its element
//   an unpacked structure                  -> a C structure of its members
//
// The packed arm is the standard's own rule: every packed type is equivalent
// to a one-dimensional packed array, and that is how the foreign side sees it
// (LRM 35.5.6) -- a packed array, a packed structure or union, a tagged one
// with its tag above its members, and `integer` and `time`.
auto RepresentationOf(const slang::ast::Type& type)
    -> support::DpiRepresentation {
  const auto& t = type.getCanonicalType();
  const auto scalar = [](support::DpiScalarAbi abi) {
    return support::DpiRepresentation{.dimensions = {}, .element = abi};
  };
  if (t.isVoid()) return scalar(support::DpiScalarAbi::kVoid);
  if (t.isString()) return scalar(support::DpiScalarAbi::kString);
  if (t.isCHandle()) return scalar(support::DpiScalarAbi::kChandle);
  if (t.isFloating()) {
    // A `realtime` is a `real` (LRM 6.12).
    switch (t.as<slang::ast::FloatingType>().floatKind) {
      case slang::ast::FloatingType::Real:
      case slang::ast::FloatingType::RealTime:
        return scalar(support::DpiScalarAbi::kReal);
      case slang::ast::FloatingType::ShortReal:
        return scalar(support::DpiScalarAbi::kShortReal);
    }
    throw InternalError("RepresentationOf: unknown floating type");
  }
  if (t.isEnum()) {
    return RepresentationOf(t.as<slang::ast::EnumType>().baseType);
  }
  if (const auto* fixed = t.as_if<slang::ast::FixedSizeUnpackedArrayType>()) {
    auto element = RepresentationOf(fixed->elementType);
    element.dimensions.insert(
        element.dimensions.begin(),
        support::DpiRange{
            .left = fixed->range.left, .right = fixed->range.right});
    return element;
  }
  if (const auto* structure = t.as_if<slang::ast::UnpackedStructType>()) {
    support::DpiStruct c_struct{
        .name = type.isAlias() ? std::optional{std::string{type.name}}
                               : std::nullopt,
        .members = {}};
    for (const auto& field :
         MembersOfType<slang::ast::FieldSymbol>(*structure)) {
      c_struct.members.push_back(RepresentationOf(field.getType()));
    }
    return support::DpiRepresentation{
        .dimensions = {}, .element = std::move(c_struct)};
  }
  if (!t.isIntegral()) {
    throw InternalError(
        "RepresentationOf: LRM 35.5.6 permits no other type of a formal, and "
        "the front end refuses one -- please report this as a bug");
  }
  if (t.isScalar()) {
    return scalar(
        t.isFourState() ? support::DpiScalarAbi::kLogicScalar
                        : support::DpiScalarAbi::kBitScalar);
  }
  if (t.isPredefinedInteger()) {
    const bool is_signed = t.isSigned();
    switch (t.as<slang::ast::PredefinedIntegerType>().integerKind) {
      case slang::ast::PredefinedIntegerType::Byte:
        return scalar(
            is_signed ? support::DpiScalarAbi::kByte
                      : support::DpiScalarAbi::kByteUnsigned);
      case slang::ast::PredefinedIntegerType::ShortInt:
        return scalar(
            is_signed ? support::DpiScalarAbi::kShortInt
                      : support::DpiScalarAbi::kShortIntUnsigned);
      case slang::ast::PredefinedIntegerType::Int:
        return scalar(
            is_signed ? support::DpiScalarAbi::kInt
                      : support::DpiScalarAbi::kIntUnsigned);
      case slang::ast::PredefinedIntegerType::LongInt:
        return scalar(
            is_signed ? support::DpiScalarAbi::kLongInt
                      : support::DpiScalarAbi::kLongIntUnsigned);
      case slang::ast::PredefinedIntegerType::Integer:
      case slang::ast::PredefinedIntegerType::Time:
        break;
    }
  }
  return support::DpiRepresentation{
      .dimensions = {},
      .element = support::DpiCanonical{
          .width = static_cast<std::uint32_t>(t.getBitWidth()),
          .four_state = t.isFourState()}};
}

// A formal's type as an open array (LRM 35.5.6.1): its unpacked dimensions
// outermost first, each the range it declares or nothing where it is unsized
// and the actual supplies it (Annex H.7.6), and the type of one element under
// all of them, whose packed dimension `packed_unsized` says the actual's
// element supplies.
struct OpenArrayShape {
  std::vector<std::optional<support::DpiRange>> unpacked;
  bool packed_unsized = false;
  const slang::ast::Type* element = nullptr;
};

// The shape of `type` where it leaves any dimension unsized, which is what
// makes a formal an open array; nothing where it sizes every one.
auto OpenArrayShapeOf(const slang::ast::Type& type)
    -> std::optional<OpenArrayShape> {
  if (!HoldsOpenArray(type)) return std::nullopt;
  OpenArrayShape shape;
  const slang::ast::Type* cursor = &type;
  while (true) {
    const auto& layer = cursor->getCanonicalType();
    if (const auto* fixed =
            layer.as_if<slang::ast::FixedSizeUnpackedArrayType>()) {
      shape.unpacked.emplace_back(
          support::DpiRange{
              .left = fixed->range.left, .right = fixed->range.right});
      cursor = &fixed->elementType;
      continue;
    }
    const auto* open = layer.as_if<slang::ast::DPIOpenArrayType>();
    if (open == nullptr) break;
    cursor = &open->elementType;
    if (open->isPacked) {
      shape.packed_unsized = true;
      break;
    }
    shape.unpacked.emplace_back();
  }
  shape.element = cursor;
  return shape;
}

// What one element of an open array is presented to C as: what an individual
// value of its type is (LRM Annex H.7.3), which for a packed element whose
// dimension is unsized is canonical form of the actual's width.
auto OpenArrayElementOf(const OpenArrayShape& shape)
    -> support::DpiRepresentation {
  if (!shape.packed_unsized) return RepresentationOf(*shape.element);
  return support::DpiRepresentation{
      .dimensions = {},
      .element = support::DpiCanonical{
          .width = std::nullopt, .four_state = shape.element->isFourState()}};
}

// Classifies a DPI-C function result. LRM 35.5.5 restricts a result to a small
// value, a C scalar; the front end refuses a subroutine that returns anything
// else.
auto ClassifyDpiScalarResult(const slang::ast::Type& type)
    -> support::DpiScalarAbi {
  if (const std::optional<support::DpiScalarAbi> scalar =
          support::CScalarOf(RepresentationOf(type))) {
    return *scalar;
  }
  throw InternalError("a DPI-C result reached lowering that is no small value");
}

// The direction of a DPI-C formal argument (LRM 35.5.1.2). `ref` is illegal in
// an import declaration (LRM 35.5.4), whose restrictions on arguments an
// exported subroutine is held to (LRM 35.7), so only input / output / inout
// arrive here.
auto ClassifyDpiDirection(const slang::ast::FormalArgumentSymbol& formal)
    -> support::DpiDirection {
  switch (formal.direction) {
    case slang::ast::ArgumentDirection::In:
      return support::DpiDirection::kInput;
    case slang::ast::ArgumentDirection::Out:
      return support::DpiDirection::kOutput;
    case slang::ast::ArgumentDirection::InOut:
      return support::DpiDirection::kInout;
    case slang::ast::ArgumentDirection::Ref:
      throw InternalError(
          "ClassifyDpiDirection: no subroutine imported or exported through "
          "DPI-C declares a ref argument, and the front end refuses one -- "
          "please report this as a bug");
  }
  throw InternalError("ClassifyDpiDirection: unknown ArgumentDirection");
}

// The subroutine's callable code lowered against its own binding frame plus
// the optional base-call args lowered against that same frame. The two
// halves must share one frame because a base-call arg may reference a formal
// parameter, and that reference resolves through the same procedural-var
// registry the body lowering uses.
struct SubroutineLoweringResult {
  hir::SubroutineDecl decl;
  std::optional<std::vector<hir::ExprId>> base_arguments;
};

// The variable `var`, a formal or a function's result, is: for an automatic
// subroutine's, one the body declares; for a static one's (LRM 13.3.2,
// 13.4.1), a variable of the scope declaring the subroutine, reached as every
// name reaching it reaches it -- a design element's from its own instance, a
// namespace's as the namespace's (LRM 26.2).
auto SubroutineVariableOf(
    UnitLowerer& unit_lowerer, ProcessLowerer& lowerer, const WalkFrame& frame,
    hir::ProceduralBody& body, const slang::ast::VariableSymbol& var,
    hir::TypeId type) -> diag::Result<hir::SubroutineVariable> {
  if (!HasStaticStorage(var)) {
    return hir::SubroutineVariable{
        lowerer.AddProceduralVar(frame, body, var, type)};
  }
  auto target = unit_lowerer.ResolveValueTarget(
      frame, var, RouteOrigin{.start = FromReader{}, .written = {}},
      frontend::PointSpanOf(var.location));
  if (!target) return std::unexpected(std::move(target.error()));
  return std::visit(
      Overloaded{
          [](const hir::RoutedValueRef& ref) {
            return hir::SubroutineVariable{ref};
          },
          [](const hir::NamespaceValueRef& ref) {
            return hir::SubroutineVariable{ref};
          },
          [](const hir::StaticPropertyRef&) -> hir::SubroutineVariable {
            throw InternalError(
                "SubroutineVariableOf: a class keeps a formal or a result, "
                "though a class method is automatic (LRM 8.6) -- please report "
                "this as a bug");
          }},
      *target);
}

// A reference to a formal, as the subroutine's own body would write it.
auto ReferenceToFormal(const hir::SubroutineVariable& variable)
    -> hir::Primary {
  return std::visit(
      Overloaded{
          [](hir::ProceduralVarId var) -> hir::Primary {
            return hir::ProceduralVarRef{.var = var};
          },
          [](const hir::RoutedValueRef& ref) -> hir::Primary { return ref; },
          [](const hir::NamespaceValueRef& ref) -> hir::Primary {
            return ref;
          }},
      variable);
}

// Whether a constructor's base call writes no arguments of its own: the source
// wrote none, or wrote `super.new(default)`, which the front end states as a
// base call with none.
auto WritesNoBaseArguments(const slang::ast::Expression* base_call_ast)
    -> bool {
  return base_call_ast == nullptr ||
         ConstructorEnteredBy(*base_call_ast) == nullptr;
}

auto LowerSubroutineDeclImpl(
    UnitLowerer& unit_lowerer, const slang::ast::SubroutineSymbol& sym,
    WalkFrame frame, const slang::ast::Expression* base_call_ast)
    -> diag::Result<SubroutineLoweringResult> {
  const auto [body_owner, declared_at] = unit_lowerer.EnterOwner(sym);
  const diag::FailureContext at(declared_at);
  auto return_type_or = unit_lowerer.InternType(
      sym.getReturnType(), frontend::PointSpanOf(sym.location));
  if (!return_type_or) {
    return std::unexpected(std::move(return_type_or.error()));
  }

  hir::ProceduralBody body;
  ConsumedBodyExpressions consumed_body_exprs;
  if (base_call_ast != nullptr) consumed_body_exprs.insert(base_call_ast);
  ProcessLowerer lowerer(unit_lowerer, sym, std::move(consumed_body_exprs));
  std::vector<const slang::ast::VariableSymbol*> declared_ahead(
      sym.getArguments().begin(), sym.getArguments().end());
  if (sym.returnValVar != nullptr) {
    declared_ahead.push_back(sym.returnValVar);
  }
  lowerer.AnalyzeLifetimeExtended(declared_ahead, sym.getBody());
  // A call of a task every connected module defines runs each definition as a
  // process of its own (LRM 25.7.4), on the formals of the call.
  if (sym.flags.has(slang::ast::MethodFlags::InterfaceExtern) &&
      sym.getPrototype()->flags.has(slang::ast::MethodFlags::ForkJoin)) {
    lowerer.ExtendLifetimes(declared_ahead);
  }

  // A subroutine's root scope is named by the source (LRM 23.9), so a
  // hierarchical path reaches into it and the formals the body declares, the
  // implicit result var, and every body-tree declaration below all land in it.
  OpenProceduralScope root{
      unit_lowerer.LookupProceduralScope(sym),
      ToHirProceduralScopeKind(sym.subroutineKind), NameInAPath(sym)};
  const WalkFrame body_frame =
      frame.WithProceduralBody(&body, body_owner).WithOpenScope(&root);

  std::vector<hir::SubroutineParam> params;
  params.reserve(sym.getArguments().size());
  for (const auto* formal : sym.getArguments()) {
    auto type = unit_lowerer.InternType(
        formal->getType(), frontend::PointSpanOf(formal->location));
    if (!type) return std::unexpected(std::move(type.error()));
    auto variable = SubroutineVariableOf(
        unit_lowerer, lowerer, body_frame, body, *formal, *type);
    if (!variable) return std::unexpected(std::move(variable.error()));
    params.push_back(
        hir::SubroutineParam{
            .variable = *std::move(variable),
            .type = *type,
            .direction = ParamDirectionOf(*formal),
            .default_evaluator = DefaultEvaluatorOf(unit_lowerer, *formal)});
  }

  std::optional<hir::SubroutineVariable> result_var;
  if (sym.returnValVar != nullptr) {
    auto variable = SubroutineVariableOf(
        unit_lowerer, lowerer, body_frame, body, *sym.returnValVar,
        *return_type_or);
    if (!variable) return std::unexpected(std::move(variable.error()));
    result_var = *std::move(variable);
  }

  // Base-call args (LRM 8.7) evaluate in the constructor's own frame and can
  // reference formals -- for example `super.new(a * 2)` where `a` is the
  // derived ctor's parameter. Lowering them here, before the body statements
  // (which the LRM requires super.new to precede), keeps them ahead of any
  // stateful body computation and ensures they see only the formals -- the
  // ordering the runtime observes when it invokes the base ctor first. A
  // constructor writing `default` that writes no arguments for its base hands
  // on each argument the keyword took, as itself (LRM 8.17).
  std::optional<std::vector<hir::ExprId>> base_arguments;
  const std::optional<DefaultExpansion> expansion = DefaultExpansionOf(sym);
  if (expansion.has_value() && WritesNoBaseArguments(base_call_ast)) {
    std::vector<hir::ExprId> handed;
    for (std::size_t k = 0; k < expansion->count; ++k) {
      const hir::SubroutineParam& param = params[expansion->first + k];
      handed.push_back(body.code.exprs.Add(
          hir::MakeRefExpr(
              ReferenceToFormal(param.variable), param.type, declared_at)));
    }
    base_arguments = std::move(handed);
  } else if (base_call_ast != nullptr) {
    auto lowered = AddConstructionActuals(
        lowerer, body_frame, ConstructorEnteredBy(*base_call_ast),
        BaseCallArguments(*base_call_ast), frontend::PointSpanOf(sym.location));
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    base_arguments = *std::move(lowered);
  }

  // A subroutine an interface leaves to a connected module has no body of its
  // own (LRM 25.7): a call runs the definition the module bound to the object.
  std::optional<hir::StmtId> root_stmt;
  if (!sym.flags.has(slang::ast::MethodFlags::InterfaceExtern)) {
    auto body_stmt_or = lowerer.LowerStmt(sym.getBody(), body_frame);
    if (!body_stmt_or) return std::unexpected(std::move(body_stmt_or.error()));
    root_stmt = body.stmts.Add(*std::move(body_stmt_or));
  }

  // A function may be called from an expression a wait watches (LRM 9.4.2) or
  // by a procedure whose implicit list is collected (LRM 9.2.2.2.1), so it
  // states the cells it reads. A task never is, and a construction states its
  // own, from the class.
  hir::AccessSummary summary;
  if (sym.subroutineKind == slang::ast::SubroutineKind::Function &&
      !sym.flags.has(slang::ast::MethodFlags::Constructor)) {
    summary = AccessesOfFunctionBody(lowerer, body_frame, sym);
  }

  // The registry the root is defined in belongs to whichever declaration scope
  // owns this body -- the enclosing structural scope for a free subroutine, the
  // class for a method.
  body.root_scope = frame.SealScope(std::move(root));

  return SubroutineLoweringResult{
      .decl =
          hir::SubroutineDecl{
              .name = SubroutineNameOf(sym),
              .kind = ToHirSubroutineKind(sym.subroutineKind),
              .result_type = *return_type_or,
              .params = std::move(params),
              .result_var = result_var,
              .body = std::move(body),
              .root_stmt = root_stmt,
              .summary = std::move(summary),
              .track_caller = TracksCaller(sym),
              .span = declared_at},
      .base_arguments = std::move(base_arguments)};
}

// Whether `actual` is the default of `formal`: the front end fills an omitted
// argument in by placing the default's own expression there.
auto IsDefaultOf(
    const slang::ast::FormalArgumentSymbol& formal,
    const slang::ast::Expression& actual) -> bool {
  return formal.getDefaultValue() == &actual;
}

// The formals the defaults of `subroutine` name: the front end binds a default
// among the formals of the declaration that wrote it, which for a method
// defined outside its class is the prototype in the class (LRM 8.24).
auto FormalsNamedByDefaults(const slang::ast::SubroutineSymbol& subroutine)
    -> std::span<const slang::ast::FormalArgumentSymbol* const> {
  const slang::ast::MethodPrototypeSymbol* prototype =
      subroutine.getPrototype();
  return prototype != nullptr ? prototype->getArguments()
                              : subroutine.getArguments();
}

}  // namespace

auto IsBuiltInMethod(const slang::ast::SubroutineSymbol& method) -> bool {
  return method.flags.has(slang::ast::MethodFlags::BuiltIn) &&
         !method.flags.has(slang::ast::MethodFlags::DefaultedSuperArg);
}

auto DefaultExpansionOf(const slang::ast::SubroutineSymbol& constructor)
    -> std::optional<DefaultExpansion> {
  if (!constructor.flags.has(slang::ast::MethodFlags::DefaultedSuperArg)) {
    return std::nullopt;
  }
  const slang::ast::ClassType* cls = DeclaringClassOf(constructor);
  const slang::ast::Type* base = cls == nullptr ? nullptr : cls->getBaseClass();
  if (base == nullptr) {
    throw InternalError(
        "DefaultExpansionOf: the front end accepts `default` in the argument "
        "list of a constructor of a class extending another");
  }
  const slang::ast::SubroutineSymbol* base_constructor =
      base->getCanonicalType().as<slang::ast::ClassType>().getConstructor();
  // A base taking no argument gives `default` nothing to expand to.
  if (base_constructor == nullptr || base_constructor->getArguments().empty()) {
    return DefaultExpansion{};
  }
  const auto base_formals = base_constructor->getArguments();
  const auto own = constructor.getArguments();
  const auto named_first = std::ranges::find_if(
      own, [&](const slang::ast::FormalArgumentSymbol* formal) {
        return formal->name == base_formals.front()->name;
      });
  const DefaultExpansion expansion{
      .first = static_cast<std::size_t>(named_first - own.begin()),
      .count = base_formals.size()};
  for (std::size_t i = 0; i < base_formals.size(); ++i) {
    if (expansion.first + i >= own.size() ||
        own[expansion.first + i]->name != base_formals[i]->name) {
      throw InternalError(
          "DefaultExpansionOf: the front end puts the base constructor's "
          "arguments in the constructor's own list, in order");
    }
  }
  return expansion;
}

auto EvaluatesItsOwnDefaults(const slang::ast::SubroutineSymbol& callee)
    -> bool {
  if (IsBuiltInMethod(callee)) return false;
  const slang::ast::ClassType* cls = DeclaringClassOf(callee);
  return cls == nullptr || !cls->isInterface || !DeclaredInAnInstance(*cls);
}

auto TracksCaller(const slang::ast::SubroutineSymbol& callee) -> bool {
  return DeclaredInLibraryText(callee) ||
         callee.flags.has(slang::ast::MethodFlags::InterfaceExtern);
}

auto OmitsArgument(const slang::ast::CallExpression& call, std::size_t position)
    -> bool {
  const auto* const* sym =
      std::get_if<const slang::ast::SubroutineSymbol*>(&call.subroutine);
  if (sym == nullptr || *sym == nullptr) return false;
  const slang::ast::SubroutineSymbol& callee = **sym;
  if (!EvaluatesItsOwnDefaults(callee)) return false;
  const auto formals = callee.getArguments();
  if (position >= formals.size()) return false;
  return IsDefaultOf(*formals[position], *call.arguments()[position]);
}

namespace {

// How the function evaluating a later formal's default takes `formal`.
auto DirectionToALaterDefault(const slang::ast::FormalArgumentSymbol& formal)
    -> hir::ParamDirection {
  const hir::ParamDirection direction = ParamDirectionOf(formal);
  switch (direction) {
    case hir::ParamDirection::kConstRef:
      return direction;
    case hir::ParamDirection::kRef:
    case hir::ParamDirection::kInput:
    case hir::ParamDirection::kOutput:
    case hir::ParamDirection::kInOut:
      return hir::ParamDirection::kRef;
  }
  throw InternalError("DirectionToALaterDefault: unknown direction");
}

}  // namespace

auto EvaluatorParametersOf(
    const slang::ast::SubroutineSymbol& subroutine,
    const slang::ast::FormalArgumentSymbol& formal)
    -> std::vector<EvaluatorParameter> {
  const auto declared = subroutine.getArguments();
  const auto it = std::ranges::find(declared, &formal);
  if (it == declared.end()) {
    throw InternalError(
        "EvaluatorParametersOf: a formal is one of the subroutine declaring "
        "it");
  }
  const bool imported =
      subroutine.flags.has(slang::ast::MethodFlags::DPIImport);
  std::vector<EvaluatorParameter> parameters;
  for (const slang::ast::FormalArgumentSymbol* before :
       FormalsNamedByDefaults(subroutine)
           .first(static_cast<std::size_t>(it - declared.begin()))) {
    if (!imported || !HoldsOpenArray(before->getType())) {
      parameters.push_back(
          EvaluatorParameter{
              .variable = before,
              .direction = DirectionToALaterDefault(*before)});
    }
  }
  return parameters;
}

auto CellsNamedBy(const slang::ast::Expression& expression)
    -> std::vector<const slang::ast::ValueSymbol*> {
  std::vector<const slang::ast::ValueSymbol*> cells;
  expression.visitSymbolReferences(
      [&](const slang::ast::Expression&, const slang::ast::Symbol& symbol) {
        if (!HoldsCell(symbol)) return;
        const auto& cell = symbol.as<slang::ast::ValueSymbol>();
        if (!std::ranges::contains(cells, &cell)) cells.push_back(&cell);
      });
  return cells;
}

auto EvaluatorParametersOf(const slang::ast::ModportPortSymbol& port)
    -> std::vector<EvaluatorParameter> {
  std::vector<EvaluatorParameter> parameters;
  for (const slang::ast::ValueSymbol* cell :
       CellsNamedBy(ViewExpressionOf(port))) {
    parameters.push_back(
        EvaluatorParameter{
            .variable = cell, .direction = hir::ParamDirection::kConstRef});
  }
  return parameters;
}

auto DefaultExpressionOf(const slang::ast::FormalArgumentSymbol& formal)
    -> const slang::ast::Expression& {
  return ActualAsWritten(*formal.getDefaultValue());
}

auto LowerEvaluatorDecl(
    UnitLowerer& unit_lowerer, const slang::ast::Symbol& holder,
    std::string name, const slang::ast::Expression& expr,
    EvaluatorAnswer answer, hir::TypeId result_type,
    hir::ParamDirection result_direction,
    std::span<const EvaluatorParameter> parameters, WalkFrame frame)
    -> diag::Result<hir::SubroutineDecl> {
  const auto span = frontend::PointSpanOf(holder.location);
  hir::ProceduralBody body;
  OpenProceduralScope root{
      frame.ProceduralScopes().Declare(), hir::ProceduralScopeKind::kImplicit,
      std::nullopt};
  ProcessLowerer lowerer(unit_lowerer, holder);
  // An evaluator is no declaration the source writes, so its spans are
  // numbered in the declaration it is made within.
  const WalkFrame body_frame =
      frame.WithProceduralBody(&body, frame.source_owner).WithOpenScope(&root);
  const source::SpanId declared_at = body_frame.InternSpan(span);
  const diag::FailureContext at(declared_at);
  std::vector<hir::SubroutineParam> params;
  params.reserve(parameters.size());
  for (const EvaluatorParameter& parameter : parameters) {
    auto type = unit_lowerer.InternType(
        parameter.variable->getType(),
        frontend::PointSpanOf(parameter.variable->location));
    if (!type) return std::unexpected(std::move(type.error()));
    params.push_back(
        hir::SubroutineParam{
            .variable = lowerer.AddEvaluatorParameter(
                body_frame, body, *parameter.variable, *type),
            .type = *type,
            .direction = parameter.direction,
            .default_evaluator = std::nullopt});
  }
  // A result the call takes as a value has the result variable every function
  // has (LRM 13.4.1); one standing as the actual of a formal binding a place
  // names that place, which no variable holds.
  const bool names_a_place = result_direction != hir::ParamDirection::kInput;
  std::optional<hir::SubroutineVariable> result_var;
  if (!names_a_place) {
    const hir::ProceduralVarId var = body.code.procedural_vars.Declare();
    body.code.procedural_vars.Define(
        var, hir::ProceduralVarDecl{.name = std::nullopt, .type = result_type});
    root.declarations.push_back(var);
    result_var = var;
  }
  const slang::ast::Expression& evaluated = ActualAsWritten(expr);
  if (names_a_place && NamesNoSingleStorage(evaluated)) {
    return diag::Fail(
        frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
        "a default of an 'output' or 'inout' formal naming part of a packed "
        "value is not yet supported");
  }
  auto value = lowerer.LowerExpr(evaluated, body_frame);
  if (!value) return std::unexpected(std::move(value.error()));
  // A wait on the value asks the evaluator what it reads (LRM 9.4.2), and so
  // does an implicit list where the value is the default of a formal the call
  // it follows omits (LRM 13.5.3, 9.2.2.2.1); an expression a scope evaluates
  // reads that scope's own storage.
  hir::AccessSummary summary = AccessesOfEvaluator(
      lowerer, body_frame, evaluated, result_direction, parameters);
  hir::ExprId returned = body.code.exprs.Add(*std::move(value));
  switch (answer) {
    case EvaluatorAnswer::kValue:
      break;
    case EvaluatorAnswer::kCondition:
      returned = body.code.exprs.Add(
          hir::Expr{
              .type = result_type,
              .data =
                  hir::ConversionExpr{
                      .kind = hir::ConversionKind::kCondition,
                      .operand = returned},
              .span = declared_at});
      break;
  }
  const hir::StmtId root_stmt = body.stmts.Add(
      hir::Stmt{
          .data = hir::ReturnStmt{.value = returned}, .span = declared_at});
  body.root_scope = frame.SealScope(std::move(root));
  return hir::SubroutineDecl{
      .name = std::move(name),
      .kind = hir::SubroutineKind::kFunction,
      .result_type = result_type,
      .result_direction = result_direction,
      .params = std::move(params),
      .result_var = result_var,
      .body = std::move(body),
      .root_stmt = root_stmt,
      .summary = std::move(summary),
      .span = declared_at};
}

auto RefuseValuePassedBack(
    const slang::ast::SubroutineSymbol& constructor, source::SpanId span)
    -> diag::Result<void> {
  if (std::ranges::any_of(
          constructor.getArguments(),
          [](const slang::ast::FormalArgumentSymbol* formal) {
            return formal->direction == slang::ast::ArgumentDirection::Out ||
                   formal->direction == slang::ast::ArgumentDirection::InOut;
          })) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedClassFeature,
        "a constructor with an 'output' or 'inout' argument is not yet "
        "supported");
  }
  return {};
}

auto AddConstructionActuals(
    ExprLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::SubroutineSymbol* constructor,
    std::span<const slang::ast::Expression* const> actuals, source::Span span)
    -> diag::Result<std::vector<hir::ExprId>> {
  if (constructor != nullptr) {
    if (auto taken =
            RefuseValuePassedBack(*constructor, frame.InternSpan(span));
        !taken) {
      return std::unexpected(std::move(taken.error()));
    }
  }
  std::vector<hir::ExprId> lowered;
  lowered.reserve(actuals.size());
  for (std::size_t i = 0; i < actuals.size(); ++i) {
    if (constructor != nullptr && EvaluatesItsOwnDefaults(*constructor) &&
        IsDefaultOf(*constructor->getArguments()[i], *actuals[i])) {
      auto type = lowerer.Owner().InternType(
          constructor->getArguments()[i]->getType(), span);
      if (!type) return std::unexpected(std::move(type.error()));
      lowered.push_back(frame.Exprs().Add(
          hir::Expr{
              .type = *type,
              .data = hir::CalleeDefaultExpr{},
              .span = frame.InternSpan(span)}));
      continue;
    }
    auto actual = lowerer.LowerExpr(*actuals[i], frame);
    if (!actual) return std::unexpected(std::move(actual.error()));
    lowered.push_back(frame.Exprs().Add(*std::move(actual)));
  }
  return lowered;
}

auto ConstructorEnteredBy(const slang::ast::Expression& base_call)
    -> const slang::ast::SubroutineSymbol* {
  const slang::ast::Expression* invocation = &base_call;
  if (const auto* written = base_call.as_if<slang::ast::NewClassExpression>()) {
    invocation = written->constructorCall();
    if (invocation == nullptr) return nullptr;
  }
  const auto* const* callee = std::get_if<const slang::ast::SubroutineSymbol*>(
      &invocation->as<slang::ast::CallExpression>().subroutine);
  return callee == nullptr ? nullptr : *callee;
}

auto BaseCallArguments(const slang::ast::Expression& base_call)
    -> std::span<const slang::ast::Expression* const> {
  if (const auto* written = base_call.as_if<slang::ast::NewClassExpression>()) {
    const auto* invocation = written->constructorCall();
    if (invocation == nullptr) {
      return {};
    }
    return invocation->as<slang::ast::CallExpression>().arguments();
  }
  return base_call.as<slang::ast::CallExpression>().arguments();
}

auto LowerSubroutineDecl(
    UnitLowerer& unit_lowerer, const slang::ast::SubroutineSymbol& sym,
    WalkFrame frame) -> diag::Result<hir::SubroutineDecl> {
  auto result_or = LowerSubroutineDeclImpl(unit_lowerer, sym, frame, nullptr);
  if (!result_or) return std::unexpected(std::move(result_or.error()));
  return std::move(result_or->decl);
}

auto LowerConstructorDecl(
    UnitLowerer& unit_lowerer, const slang::ast::SubroutineSymbol& sym,
    WalkFrame frame, const slang::ast::Expression* base_call_ast)
    -> diag::Result<ConstructorAndBaseArguments> {
  auto result_or =
      LowerSubroutineDeclImpl(unit_lowerer, sym, frame, base_call_ast);
  if (!result_or) return std::unexpected(std::move(result_or.error()));
  return ConstructorAndBaseArguments{
      .constructor = std::move(result_or->decl),
      .base_arguments = std::move(result_or->base_arguments)};
}

auto LowerMethodPrototypeDecl(
    UnitLowerer& unit_lowerer, const slang::ast::MethodPrototypeSymbol& proto,
    WalkFrame class_frame) -> diag::Result<hir::SubroutineDecl> {
  const auto [body_owner, declared_at] = unit_lowerer.EnterOwner(proto);
  const diag::FailureContext at(declared_at);
  auto return_type_or = unit_lowerer.InternType(
      proto.getReturnType(), frontend::PointSpanOf(proto.location));
  if (!return_type_or) {
    return std::unexpected(std::move(return_type_or.error()));
  }

  hir::ProceduralBody body;
  ProcessLowerer lowerer(unit_lowerer, proto);

  // A pure virtual prototype has no body to walk, but it still has parameter
  // vars whose types the signature must expose, and those vars belong to the
  // prototype's root scope the same way a defined method's do. Having no body,
  // it is nothing a `disable` can name, so its identity is minted here rather
  // than ahead of the bodies.
  OpenProceduralScope root{
      class_frame.ProceduralScopes().Declare(),
      ToHirProceduralScopeKind(proto.subroutineKind), NameInAPath(proto)};
  const WalkFrame body_frame =
      class_frame.WithProceduralBody(&body, body_owner).WithOpenScope(&root);

  std::vector<hir::SubroutineParam> params;
  params.reserve(proto.getArguments().size());
  for (const auto* formal : proto.getArguments()) {
    auto formal_type_or = unit_lowerer.InternType(
        formal->getType(), frontend::PointSpanOf(formal->location));
    if (!formal_type_or) {
      return std::unexpected(std::move(formal_type_or.error()));
    }
    const hir::ProceduralVarId var =
        lowerer.AddProceduralVar(body_frame, body, *formal, *formal_type_or);
    params.push_back(
        hir::SubroutineParam{
            .variable = var,
            .type = *formal_type_or,
            .direction = ParamDirectionOf(*formal),
            .default_evaluator = DefaultEvaluatorOf(unit_lowerer, *formal)});
  }

  body.root_scope = class_frame.SealScope(std::move(root));

  return hir::SubroutineDecl{
      .name = std::string{proto.name},
      .kind = ToHirSubroutineKind(proto.subroutineKind),
      .result_type = *return_type_or,
      .params = std::move(params),
      .result_var = std::nullopt,
      .body = std::move(body),
      .root_stmt = std::nullopt,
      .summary = {},
      .track_caller = DeclaredInLibraryText(proto),
      .span = declared_at,
  };
}

// Classifies each formal as the boundary presents it (LRM 35.5.6, Annex H.8):
// its direction, what its value is presented as, and how it is handed over. A
// small input scalar passes by value (Annex H.8.3, H.8.7), an open array by
// handle (H.8.6), and everything else by the address of its representation
// (H.8.7, H.8.8). Import and export declarations build their parameter list
// here alike -- an export cannot take an open array (LRM 35.5.6.1), and the
// front end rejects such a declaration before it reaches this classification.
auto ClassifyDpiParams(
    UnitLowerer& unit_lowerer, const slang::ast::SubroutineSymbol& sym)
    -> diag::Result<std::vector<hir::DpiParamAbi>> {
  std::vector<hir::DpiParamAbi> abi_params;
  abi_params.reserve(sym.getArguments().size());
  for (const auto* formal : sym.getArguments()) {
    const auto floc = frontend::PointSpanOf(formal->location);
    const support::DpiDirection direction = ClassifyDpiDirection(*formal);
    const std::optional<OpenArrayShape> open =
        OpenArrayShapeOf(formal->getType());
    const slang::ast::Type& crossing =
        open.has_value() ? *open->element : formal->getType();
    auto param_type = unit_lowerer.InternType(crossing, floc);
    if (!param_type) return std::unexpected(std::move(param_type.error()));
    if (open.has_value()) {
      abi_params.push_back(
          hir::DpiParamAbi{
              .sv_type = *param_type,
              .representation = OpenArrayElementOf(*open),
              .passing = support::DpiByHandle{.unpacked = open->unpacked},
              .direction = direction});
      continue;
    }
    auto rep = RepresentationOf(crossing);
    const bool small = support::CScalarOf(rep).has_value();
    abi_params.push_back(
        hir::DpiParamAbi{
            .sv_type = *param_type,
            .representation = std::move(rep),
            .passing = small && direction == support::DpiDirection::kInput
                           ? support::DpiPassing{support::DpiByValue{}}
                           : support::DpiPassing{support::DpiByReference{}},
            .direction = direction});
  }
  return abi_params;
}

// Lowers a DPI-C import declaration (LRM 35.4) to a bodyless external callable.
// It has no SV body, so it is not a `SubroutineDecl`; the unit records it among
// its foreign imports, not in a scope's subroutine arena. The ABI
// classification and the foreign name are resolved once here and never
// re-derived downstream. A function or a task is accepted; a task carries no
// return, so its `void` return classifies as `kVoid` through the same path. A
// `context` import (LRM 35.5.3) carries its context property forward; the call
// site establishes the declaration scope around the foreign call. Every
// diagnostic here is reported against the declaration, so a unit that reaches
// an unsupported signature through a call still names the declaration that
// wrote it.
auto LowerForeignImport(
    UnitLowerer& unit_lowerer, const slang::ast::SubroutineSymbol& sym)
    -> diag::Result<hir::ForeignImportDecl> {
  const auto loc = frontend::PointSpanOf(sym.location);
  const bool is_task = sym.subroutineKind == slang::ast::SubroutineKind::Task;
  auto ret_type = unit_lowerer.InternType(sym.getReturnType(), loc);
  if (!ret_type) return std::unexpected(std::move(ret_type.error()));

  auto abi_params = ClassifyDpiParams(unit_lowerer, sym);
  if (!abi_params) return std::unexpected(std::move(abi_params.error()));

  return hir::ForeignImportDecl{
      .name = NameInAPath(sym),
      .foreign_name = std::string{sym.getDPICIdentifier()},
      .is_pure = sym.flags.has(slang::ast::MethodFlags::Pure),
      .is_task = is_task,
      .is_context = sym.flags.has(slang::ast::MethodFlags::DPIContext),
      .ret_abi = ClassifyDpiScalarResult(sym.getReturnType()),
      .ret_sv_type = *ret_type,
      .params = std::move(*abi_params)};
}

auto LowerForeignExport(
    UnitLowerer& unit_lowerer, const slang::ast::SubroutineSymbol& sym,
    hir::StructuralSubroutineId subroutine, std::string_view foreign_name)
    -> diag::Result<hir::ForeignExportDecl> {
  const auto loc = frontend::PointSpanOf(sym.location);
  auto ret_type = unit_lowerer.InternType(sym.getReturnType(), loc);
  if (!ret_type) return std::unexpected(std::move(ret_type.error()));

  auto abi_params = ClassifyDpiParams(unit_lowerer, sym);
  if (!abi_params) return std::unexpected(std::move(abi_params.error()));

  return hir::ForeignExportDecl{
      .subroutine = subroutine,
      .foreign_name = std::string{foreign_name},
      .ret_abi = ClassifyDpiScalarResult(sym.getReturnType()),
      .ret_sv_type = *ret_type,
      .params = std::move(*abi_params)};
}

}  // namespace lyra::lowering::ast_to_hir
