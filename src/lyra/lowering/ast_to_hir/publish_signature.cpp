#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <iterator>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/PortSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/namespace_values.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_clocking.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_data_object.hpp"
#include "lyra/hir/subroutine_id.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/type_import.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/unit_signature.hpp"
#include "lyra/lowering/ast_to_hir/canonical_body.hpp"
#include "lyra/lowering/ast_to_hir/connected_interface.hpp"
#include "lyra/lowering/ast_to_hir/constant_value.hpp"
#include "lyra/lowering/ast_to_hir/evaluator_answer.hpp"
#include "lyra/lowering/ast_to_hir/instance_array_shape.hpp"
#include "lyra/lowering/ast_to_hir/net_type.hpp"
#include "lyra/lowering/ast_to_hir/port_direction.hpp"
#include "lyra/lowering/ast_to_hir/scope_members.hpp"
#include "lyra/lowering/ast_to_hir/statement/timing.hpp"
#include "lyra/lowering/ast_to_hir/subroutine_decl.hpp"
#include "lyra/lowering/ast_to_hir/unit_grouping.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/port_direction.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// `published` as the scope publishing it lists it, among `record`'s callables:
// with, at the position of each formal of a subroutine that has a default, the
// position of the callable evaluating it (LRM 13.5.3). Only a subroutine the
// source declared takes formals a call may omit.
template <typename Id>
auto DeclaredSubroutineOf(
    const ScopePublicationRecord& record,
    const ScopePublicationRecord::Callable& callable,
    hir::SubroutinePrototype published) -> hir::DeclaredSubroutine<Id> {
  std::vector<std::optional<Id>> defaults(published.interface.params.size());
  if (const auto* subroutine =
          std::get_if<ScopePublicationRecord::Subroutine>(&callable)) {
    const auto formals = subroutine->symbol->getArguments();
    for (std::size_t position = 0; position < formals.size(); ++position) {
      const std::optional<hir::PublishedCallableId> evaluator =
          record.callables.IdOf(formals[position]);
      if (!evaluator.has_value()) continue;
      defaults[position] = Id{evaluator->value};
    }
  }
  return hir::DeclaredSubroutine<Id>{
      .prototype = std::move(published), .defaults = std::move(defaults)};
}

// One coordinate a port expression wrote. LRM 23.2.2.1 gives a port reference a
// `constant_select`, so the language itself has fixed the coordinate before the
// program runs and the front end's answer is what is read. It crosses the
// boundary as a number because a number is what a descent step can carry: an
// expression names declarations of the unit that wrote it and would mean
// nothing where the signature is read.
auto SelectCoordinate(const slang::ast::Expression& bound)
    -> std::optional<std::int32_t> {
  const slang::ConstantValue* value = bound.getConstant();
  if (value == nullptr || !value->isInteger()) return std::nullopt;
  return value->integer().as<std::int32_t>();
}

// Whether a declaration holds a cell (LRM 6.5) -- what an expression over a
// unit's declarations can be waited on through.
auto HoldsCell(const slang::ast::Symbol& symbol) -> bool {
  return symbol.kind == slang::ast::SymbolKind::Variable ||
         symbol.kind == slang::ast::SymbolKind::Net;
}

// The members an expression of the scope reads, which is what a change of its
// value is a change of: the call another unit evaluates it through shows
// nothing to wait on. `member_of` answers the member a declaration the
// expression names stands for.
template <typename MemberOf>
auto ObservedMembers(
    const slang::ast::Expression& expression, MemberOf member_of)
    -> diag::Result<std::vector<hir::PublishedMemberId>> {
  std::vector<hir::PublishedMemberId> observes;
  std::unordered_set<hir::PublishedMemberId> listed;
  diag::Result<void> read_failure;
  expression.visitSymbolReferences(
      [&](const slang::ast::Expression&, const slang::ast::Symbol& symbol) {
        if (!read_failure || !HoldsCell(symbol)) return;
        diag::Result<hir::PublishedMemberId> id = member_of(symbol);
        if (!id) {
          read_failure = std::unexpected(std::move(id.error()));
          return;
        }
        if (listed.insert(*id).second) observes.push_back(*id);
      });
  if (!read_failure) return std::unexpected(std::move(read_failure.error()));
  return observes;
}

auto SelectRange(const slang::ast::RangeSelectExpression& select)
    -> std::optional<hir::PublishedRange> {
  const auto left = SelectCoordinate(select.left());
  const auto right = SelectCoordinate(select.right());
  if (!left.has_value() || !right.has_value()) return std::nullopt;
  switch (select.getSelectionKind()) {
    case slang::ast::RangeSelectionKind::Simple:
      return hir::PublishedRange{
          hir::PublishedConstantRange{.left = *left, .right = *right}};
    case slang::ast::RangeSelectionKind::IndexedUp:
      return hir::PublishedRange{
          hir::PublishedIndexedUpRange{.base = *left, .width = *right}};
    case slang::ast::RangeSelectionKind::IndexedDown:
      return hir::PublishedRange{
          hir::PublishedIndexedDownRange{.base = *left, .width = *right}};
  }
  throw InternalError("SelectRange: unknown slang RangeSelectionKind");
}

// The declaration a port expression bottoms out at, and the selects standing
// between the two (LRM 23.2.2.1, 23.2.2.2). Selects peel from the outside in,
// so `steps` is leaf-first and a reader walks it in reverse to descend. Nothing
// when the expression takes a form no descent step spells, which the caller
// refuses as the port form it is.
struct PeeledPortExpression {
  const slang::ast::ValueSymbol* base;
  std::vector<const slang::ast::Expression*> steps;
};

auto PeelPortExpression(const slang::ast::Expression& expr)
    -> std::optional<PeeledPortExpression> {
  std::vector<const slang::ast::Expression*> steps;
  for (const slang::ast::Expression* step = &expr;;) {
    if (const auto* value = step->as_if<slang::ast::ValueExpressionBase>()) {
      return PeeledPortExpression{
          .base = &value->symbol, .steps = std::move(steps)};
    }
    if (const auto* select = step->as_if<slang::ast::ElementSelectExpression>();
        select != nullptr) {
      steps.push_back(step);
      step = &select->value();
      continue;
    }
    if (const auto* select = step->as_if<slang::ast::RangeSelectExpression>();
        select != nullptr) {
      steps.push_back(step);
      step = &select->value();
      continue;
    }
    return std::nullopt;
  }
}

// The descent a port expression's own selects state, turned from the leaf-first
// steps a peel collects into the owner-to-leaf order a reader walks. Each step
// states the type it lands on, in this unit's own types, so a reader needs no
// knowledge of what selecting from a type produces.
auto PublishPath(
    UnitLowerer& lowerer, std::span<const slang::ast::Expression* const> steps,
    source::Span span) -> diag::Result<std::vector<hir::PublishedSelector>> {
  std::vector<hir::PublishedSelector> path;
  path.reserve(steps.size());
  for (const auto* step : std::views::reverse(steps)) {
    auto projected = lowerer.InternExpressionType(*step, span);
    if (!projected) return std::unexpected(std::move(projected.error()));
    if (const auto* select =
            step->as_if<slang::ast::ElementSelectExpression>()) {
      const auto index = SelectCoordinate(select->selector());
      if (!index.has_value()) {
        return diag::Fail(
            lowerer.InternSpan(span),
            diag::DiagCode::kUnsupportedStructuralMember,
            "a port naming an element of an internal name at an index that "
            "is not constant is not yet supported");
      }
      path.emplace_back(
          hir::PublishedElementSelector{
              .index = *index, .projected_type = *projected});
      continue;
    }
    const auto* select = step->as_if<slang::ast::RangeSelectExpression>();
    if (select == nullptr) {
      throw InternalError(
          "PublishSignature: a step that is neither an element nor a range "
          "select was collected as one");
    }
    auto range = SelectRange(*select);
    if (!range.has_value()) {
      return diag::Fail(
          lowerer.InternSpan(span),
          diag::DiagCode::kUnsupportedStructuralMember,
          "a port naming a part of an internal name between bounds that are "
          "not constant is not yet supported");
    }
    path.emplace_back(
        hir::PublishedSliceSelector{
            .range = *std::move(range), .projected_type = *projected});
  }
  return path;
}

}  // namespace

auto UnitLowerer::PublishTypeSignatures() -> diag::Result<void> {
  // Every class this unit declares is one another unit may name: a package's
  // by its declarations (LRM 26.2), and a design element's through a
  // hierarchical name reaching an object of it (LRM 23.6). One a design element
  // declares is a type of each instance (LRM 6.22), which every instance of
  // this unit declares alike, so what it publishes is one class, however many
  // of its applications built it.
  std::set<support::DefPath> published_paths;
  const auto publish_class = [&](const slang::ast::ClassType& cls) {
    const auto interned = class_cache_.find(&cls);
    if (interned == class_cache_.end() ||
        !unit_.classes.IsOwn(interned->second)) {
      return;
    }
    const hir::ClassId id = interned->second;
    if (!published_paths.insert(unit_.classes.PathOf(id)).second) {
      return;
    }
    hir::TypeImportMemo published;
    hir::TypeImporter importer = PublishingImporter(published);
    // The order is part of what is published: a property's slot and a virtual
    // method's ordinal are counted out of these lists by the class that
    // declares them and by every unit that reaches one, and neither states a
    // position to the other.
    signature_.classes.Add(
        hir::ImportClassDeclaration(importer, unit_.classes.Declaration(id)));
  };
  // A covergroup declared in a design element is one of each instance as a
  // class is, so it too is published once, by its path.
  const auto publish_covergroup =
      [&](const slang::ast::CovergroupType& covergroup) -> diag::Result<void> {
    auto published = PublishedCovergroupOf(
        covergroup, frontend::PointSpanOf(covergroup.location));
    if (!published) return std::unexpected(std::move(published.error()));
    if (!published_paths.insert(published->path).second) return {};
    hir::TypeImportMemo memo;
    hir::TypeImporter importer = PublishingImporter(memo);
    signature_.covergroups.Add(importer.Import(*published));
    return {};
  };
  // A parameterized class is one class per specialization the design uses
  // (LRM 8.25), each published on its own by the unit holding it.
  const auto publish =
      [&](const slang::ast::Symbol& member) -> diag::Result<void> {
    if (const auto* covergroup = member.as_if<slang::ast::CovergroupType>()) {
      return publish_covergroup(*covergroup);
    }
    if (const auto* cls = member.as_if<slang::ast::ClassType>()) {
      publish_class(*cls);
    }
    return {};
  };
  return WalkOwnDeclarations(publish);
}

namespace {

// The name a namespace knows one of its data objects by, which every unit
// naming it spells the same way (LRM 26.3, 6.21): the subroutines and blocks
// between, then the identifier, for a static of one of its subroutines, and
// the identifier alone for one of its own.
auto NameInNamespace(const ScopePublicationRecord::DataObject& data)
    -> support::QualifiedName {
  if (std::optional<QualifiedStatic> qualified =
          QualifiedStaticOf(*data.symbol)) {
    return std::move(qualified->name);
  }
  return support::UnqualifiedName(std::string{data.symbol->name});
}

}  // namespace

auto UnitLowerer::PublishNamespace() -> diag::Result<void> {
  hir::TypeImportMemo published;
  hir::TypeImporter importer = PublishingImporter(published);
  auto& namespace_unit = signature_.unit.emplace<hir::NamespaceDeclaration>();
  const ScopePublicationRecord& declared = PublicationOf(*scope_);
  for (const ScopePublicationRecord::Callable& callable : declared.callables) {
    auto own = PublishedCallableOf(callable);
    if (!own) return std::unexpected(std::move(own.error()));
    namespace_unit.subroutines.Add(
        DeclaredSubroutineOf<hir::NamespaceSubroutineId>(
            declared, callable,
            hir::ImportCallable(importer, *std::move(own))));
  }
  // What another unit reads and writes (LRM 26.3, 6.21): the namespace's own
  // variables, and the static variables of its subroutines, which are as much
  // data objects of its scope, each named as the namespace knows it.
  const auto publish = [&](const slang::ast::ValueSymbol& var,
                           support::QualifiedName name) -> diag::Result<void> {
    auto type = InternType(var.getType(), frontend::PointSpanOf(var.location));
    if (!type) return std::unexpected(std::move(type.error()));
    namespace_unit.variables.Add(
        hir::NamespaceVariable{
            .name = std::move(name), .type = importer.Import(*type)});
    return {};
  };
  // What this unit declared of the namespace is what its publication record
  // holds -- a unit lowering a specialization of a class the namespace declares
  // reads the namespace's scope without declaring what the namespace does.
  for (const ScopePublicationRecord::Member& member : declared.members) {
    const auto* data = std::get_if<ScopePublicationRecord::DataObject>(&member);
    if (data == nullptr) continue;
    auto published_var = publish(*data->symbol, NameInNamespace(*data));
    if (!published_var) return published_var;
  }
  return {};
}

auto UnitLowerer::InternClockingAnswerType(
    const ScopePublicationRecord::ClockingExpression& clocking)
    -> diag::Result<hir::TypeId> {
  const auto span = frontend::PointSpanOf(clocking.block->location);
  switch (clocking.answer) {
    case EvaluatorAnswer::kValue:
      // An expression resolving to nothing is a name outside the interface,
      // which a virtual interface instance leaves unresolved (LRM 25.9), so it
      // has no type to publish.
      if (clocking.expression->bad()) {
        return diag::Fail(
            InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
            "a clocking event reading a name outside the interface declaring "
            "the block is not yet supported");
      }
      return InternExpressionType(*clocking.expression, span);
    case EvaluatorAnswer::kCondition:
      return unit_.builtins.scalar_bit;
  }
  throw InternalError("InternClockingAnswerType: unknown EvaluatorAnswer");
}

auto UnitLowerer::PublishedCallableOf(
    const ScopePublicationRecord::Callable& callable)
    -> diag::Result<hir::SubroutinePrototype> {
  // An expression another unit asks for the value of is evaluated in a
  // function of this unit, taking what the caller hands it. It answers the type
  // the declaration holding the expression gives it, and where no declaration
  // gives one, as for a clocking event's, the type of what the caller asks.
  const auto evaluator =
      [&](std::string name, diag::Result<hir::TypeId> result_type,
          hir::ParamDirection result_direction,
          std::span<const slang::ast::FormalArgumentSymbol* const> parameters,
          source::Span span) -> diag::Result<hir::SubroutinePrototype> {
    if (!result_type) return std::unexpected(std::move(result_type.error()));
    auto interface = MakeEvaluatorInterface(parameters, span);
    if (!interface) return std::unexpected(std::move(interface.error()));
    return hir::SubroutinePrototype{
        .name = std::move(name),
        .interface = *std::move(interface),
        .result_type = *result_type,
        .result_direction = result_direction};
  };
  return std::visit(
      Overloaded{
          [&](const ScopePublicationRecord::Subroutine& declared)
              -> diag::Result<hir::SubroutinePrototype> {
            const slang::ast::SubroutineSymbol& sym = *declared.symbol;
            const auto span = frontend::PointSpanOf(sym.location);
            auto interface = MakeCalleeInterface(sym, span);
            if (!interface) {
              return std::unexpected(std::move(interface.error()));
            }
            auto result_type = InternType(sym.getReturnType(), span);
            if (!result_type) {
              return std::unexpected(std::move(result_type.error()));
            }
            return hir::SubroutinePrototype{
                .name = SubroutineNameOf(sym),
                .interface = *std::move(interface),
                .result_type = *result_type};
          },
          [&](const ScopePublicationRecord::PortDefault& port) {
            return evaluator(
                PortDefaultName(port.port->name),
                InternDeclaredType(*port.port), hir::ParamDirection::kInput, {},
                frontend::PointSpanOf(port.port->location));
          },
          [&](const ScopePublicationRecord::ViewRead& read) {
            return evaluator(
                ModportReadName(read.modport->name, read.port->name),
                InternDeclaredType(*read.port), hir::ParamDirection::kInput, {},
                frontend::PointSpanOf(read.port->location));
          },
          [&](const ScopePublicationRecord::ArgumentDefault& argument) {
            const auto span = frontend::PointSpanOf(argument.formal->location);
            return evaluator(
                ArgumentDefaultName(
                    SubroutineNameOf(*argument.subroutine),
                    argument.formal->name),
                InternDefaultType(*argument.formal, span),
                ParamDirectionOf(*argument.formal),
                EvaluatorParametersOf(*argument.subroutine, *argument.formal),
                span);
          },
          [&](const ScopePublicationRecord::ClockingExpression& clocking) {
            return evaluator(
                clocking.name, InternClockingAnswerType(clocking),
                hir::ParamDirection::kInput, {},
                frontend::PointSpanOf(clocking.block->location));
          },
          // A task taking how many occurrences of the block's event the drive
          // counts (LRM 14.11), which the drive has worked out from the count
          // it states. It returns in the Re-NBA region the drive lands in.
          [&](const ScopePublicationRecord::ClockingLanding& landing)
              -> diag::Result<hir::SubroutinePrototype> {
            return hir::SubroutinePrototype{
                .name = landing.name,
                .interface =
                    hir::CalleeInterface{
                        .kind = hir::SubroutineKind::kTask,
                        .params = {hir::CalleeParam{
                            .direction = hir::ParamDirection::kInput,
                            .type = unit_.builtins.longint_type}},
                        .track_caller = false},
                .result_type = unit_.types.Intern(hir::Type{hir::VoidType{}}),
                .result_direction = hir::ParamDirection::kInput};
          }},
      callable);
}

auto UnitLowerer::PublishSignature(const BlockClassConsumer* block_classes)
    -> diag::Result<void> {
  if (auto r = PublishTypeSignatures(); !r) {
    return std::unexpected(std::move(r.error()));
  }
  // Only a design element instantiated into the hierarchy has ports and an
  // object; a namespace unit publishes its declarations and roots neither.
  const auto* body = scope_->asSymbol().as_if<slang::ast::InstanceBodySymbol>();
  if (body == nullptr) {
    if (auto r = PublishNamespace(); !r) return r;
    PublishTypeDefinitions();
    PublishParameterValues();
    return {};
  }

  const auto* definition =
      std::get_if<hir::DesignElementDefinition>(&unit_.definition.form);
  if (definition == nullptr) {
    throw InternalError(
        "PublishSignature: a unit lowered from an instance body is a design "
        "element");
  }
  auto& element = signature_.unit.emplace<hir::PublishedDesignElement>(
      hir::PublishedDesignElement{
          .ports = {},
          .unconnected_drive = definition->unconnected_drive,
          .handed = {},
          .instance_class = {},
          .blocks = {}});
  const ScopePublicationRecord& root = PublicationOf(*scope_);

  hir::TypeImportMemo published;
  hir::TypeImporter importer = PublishingImporter(published);

  // What an instance is handed is the parameters its instantiation may assign
  // that its code reads as values, in the order a parent hands them.
  for (const slang::ast::ParameterSymbol* handed :
       environment_.Parameters().supplied) {
    auto type =
        InternType(handed->getType(), frontend::PointSpanOf(handed->location));
    if (!type) return std::unexpected(std::move(type.error()));
    element.handed.push_back(importer.Import(*type));
  }

  const auto member_of = [&](const slang::ast::Symbol& declared) {
    const std::optional<hir::PublishedMemberId> id =
        root.members.IdOf(&declared);
    if (!id.has_value()) {
      throw InternalError(
          std::format(
              "PublishSignature: a port of '{}' reaches '{}', which its unit "
              "publishes no member for",
              unit_.name, declared.name));
    }
    return *id;
  };

  const auto publish_part =
      [&](const slang::ast::PortSymbol& port) -> diag::Result<hir::PortPart> {
    const auto span = frontend::PointSpanOf(port.location);
    auto interned = InternType(port.getType(), span);
    if (!interned) return std::unexpected(std::move(interned.error()));
    const support::PortDirection direction = PortDirectionOf(port);
    // A port expression names the part of a declaration the port stands for
    // (LRM 23.2.2.2); a port written as a plain name has none, and the whole
    // of the declaration behind it is the same descent with no steps. A port
    // with neither reaches nothing inside the unit, which the same clause
    // admits.
    const auto* written = port.getInternalExpr();
    std::optional<PeeledPortExpression> peeled;
    if (written != nullptr) {
      peeled = PeelPortExpression(*written);
    } else if (const auto* internal =
                   port.internalSymbol == nullptr
                       ? nullptr
                       : port.internalSymbol->as_if<slang::ast::ValueSymbol>();
               internal != nullptr) {
      peeled = PeeledPortExpression{.base = internal, .steps = {}};
    } else {
      return hir::PortPart{hir::DataPortPart{
          .direction = direction,
          .type = importer.Import(*interned),
          .target = hir::NoInternalTarget{}}};
    }
    if (!peeled.has_value()) {
      return diag::Fail(
          InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
          "a port naming this part of an internal name is not yet supported");
    }

    // A port's direction decides what its declaration holds, so the answer is
    // taken here and read back wherever that declaration is asked. A `ref`
    // port's stands for the connected variable (LRM 23.3.3.2). An input port's
    // variable is assigned by its connection and by nothing else (LRM
    // 23.3.3.2), which gives it its value whole where the port stands for the
    // whole of one variable, written as a plain name or as a port expression
    // naming it (LRM 23.2.2.1), and a net is driven rather than assigned (LRM
    // 6.5).
    switch (direction) {
      case support::PortDirection::kRef:
        reference_bindings_.emplace(peeled->base, hir::ReferenceBinding::kRef);
        break;
      case support::PortDirection::kConstRef:
        reference_bindings_.emplace(
            peeled->base, hir::ReferenceBinding::kConstRef);
        break;
      case support::PortDirection::kInput:
        if (peeled->steps.empty() &&
            peeled->base->kind == slang::ast::SymbolKind::Variable) {
          driven_variables_.insert(peeled->base);
        }
        break;
      case support::PortDirection::kOutput:
      case support::PortDirection::kInOut:
        break;
    }
    auto path = PublishPath(*this, peeled->steps, span);
    if (!path) return std::unexpected(std::move(path.error()));
    return hir::PortPart{hir::DataPortPart{
        .direction = direction,
        .type = importer.Import(*interned),
        .target = hir::ImportProjection(
            importer, hir::MemberProjection{
                          .member = member_of(*peeled->base),
                          .path = *std::move(path)})}};
  };

  // The ports and the continuous assignments are read before the members are
  // given their storage, which both decide. The ports come first, since a `ref`
  // port's name is no variable an assignment gives a value of its own.
  for (const auto* member : body->getPortList()) {
    if (const auto* port = member->as_if<slang::ast::PortSymbol>()) {
      auto part = publish_part(*port);
      if (!part) return std::unexpected(std::move(part.error()));
      element.ports.push_back(
          hir::PortDecl{
              .name = std::string{port->name},
              .parts = {*std::move(part)},
              .default_value = root.callables.IdOf(port)});
      continue;
    }
    if (const auto* multi = member->as_if<slang::ast::MultiPortSymbol>()) {
      // One external name over several bundled ones, each carrying data in
      // its own direction, so the port has a part per bundled name.
      // LRM 23.2.2.1 gives the first name written the most significant bits,
      // so a connection reaches them least significant first.
      std::vector<hir::PortPart> parts;
      parts.reserve(multi->ports.size());
      for (const auto* bundled : std::views::reverse(multi->ports)) {
        auto part = publish_part(*bundled);
        if (!part) return std::unexpected(std::move(part.error()));
        parts.push_back(*std::move(part));
      }
      element.ports.push_back(
          hir::PortDecl{
              .name = std::string{multi->name},
              .parts = std::move(parts),
              .default_value = std::nullopt});
      continue;
    }
    // A connection reaches an interface port as one point like any other, so
    // it has one part.
    element.ports.push_back(
        hir::PortDecl{
            .name = std::string{member->name},
            .parts = {hir::PortPart{
                hir::InterfacePortPart{.member = member_of(*member)}}},
            .default_value = std::nullopt});
  }
  FindVariablesAssignedWhole();

  if (auto r = PublishScopeClasses(*scope_, importer, element, block_classes);
      !r) {
    return r;
  }
  PublishTypeDefinitions();
  return {};
}

// A hierarchical name reaches any named declaration of the element from
// anywhere in the design (LRM 23.6), and an interface port reaches every name
// the interface declares (LRM 25.3), so what a design element publishes is
// every scope it holds -- its own and each generate block's (LRM 27). The
// block instances of one class differ only in what their constructions built,
// and the class is published once; every block is still visited, since blocks
// of one class may hold blocks of classes the others do not. A block's class
// follows those of the blocks it holds, so whoever takes it as it comes has
// met every block it names. Each class kept is kept in this unit's own types
// as well, which is what each scope of it lays its own published class out
// from.
auto UnitLowerer::PublishScopeClasses(
    const slang::ast::Scope& scope, hir::TypeImporter& importer,
    hir::PublishedDesignElement& element,
    const BlockClassConsumer* block_classes) -> diag::Result<void> {
  for (const slang::ast::GenerateBlockSymbol* block : BlocksBuiltIn(scope)) {
    auto published = WithBlockDeclared(*block, [&] {
      return PublishScopeClasses(*block, importer, element, block_classes);
    });
    if (!published) return published;
  }
  const support::DefPath& path = PublicationOf(scope).class_path;
  if (scope_classes_.contains(path)) return {};
  auto cls = PublishScopeClass(scope);
  if (!cls) return std::unexpected(std::move(cls.error()));
  hir::ScopeClassSignature stated = hir::ImportScopeClass(importer, *cls);
  if (&scope == scope_) {
    element.instance_class = std::move(stated);
  } else if (block_classes != nullptr) {
    // What the block declares is part of its class, and a type written in
    // place in another is interned only once a declaration of it is
    // published, so the definitions are published as they stand before the
    // class leaves; no scope published later declares a type of this block.
    PublishTypeDefinitions();
    (*block_classes)(signature_, stated);
    return {};
  } else {
    element.blocks.Add(std::move(stated));
  }
  scope_classes_.emplace(path, *std::move(cls));
  return {};
}

auto UnitLowerer::PublishScopeClass(const slang::ast::Scope& scope)
    -> diag::Result<hir::ScopeClassSignature> {
  const ScopePublicationRecord& published = PublicationOf(scope);
  hir::ScopeClassSignature cls{
      .class_path = published.class_path,
      .members = {},
      .callables = {},
      .loops = {},
      .choices = {},
      .disable_targets = {},
      .externs = {},
      .modports = {},
      .clocking_blocks = {}};

  // A declaration holding storage, published as the declaration states it.
  const auto cell =
      [&](const slang::ast::ValueSymbol& declared,
          support::DefPath holder) -> diag::Result<hir::PublishedMember> {
    const source::Span span = frontend::PointSpanOf(declared.location);
    auto interned = InternType(declared.getType(), span);
    if (!interned) return std::unexpected(std::move(interned.error()));
    auto storage = DeclarationStorage(declared);
    if (!storage) return std::unexpected(std::move(storage.error()));
    return hir::PublishedMember{
        .name = std::string{declared.name},
        .holder = std::move(holder),
        .type = *interned,
        .storage = *std::move(storage)};
  };

  // What a member standing for instances of another unit is, as this unit's
  // type: a set of objects under the dimensions `ranges` declares (LRM
  // 23.3.2, 25.3).
  const auto objects_type = [&](std::span<const slang::ConstantRange> ranges) {
    return unit_.types.Intern(
        hir::Type{hir::UnitObjectsType{.ranges = DeclaredRanges(ranges)}});
  };

  // A member standing for instances of another unit: an interface port, whose
  // instances the parent binds (LRM 25.3), or an instance this scope builds,
  // which a hierarchical name steps onto (LRM 23.6). From a referrer's side the
  // two are one thing -- how many objects, and a borrowed pointer to each --
  // and which side builds the instance is not a fact a referrer reads.
  const auto objects = [&](const slang::ast::Symbol& member, hir::TypeId own) {
    return hir::PublishedMember{
        .name = std::string{member.name},
        .holder = published.class_path,
        .type = own,
        .storage = hir::BorrowedObjectStorage{}};
  };

  // An interface port names instances of another unit that this one neither
  // owns nor builds (LRM 25.3), and publishes how many it stands for.
  const auto interface_port = [&](const slang::ast::InterfacePortSymbol& port)
      -> diag::Result<hir::PublishedMember> {
    const auto span = frontend::PointSpanOf(port.location);
    const auto refuse = [&](base::DiagFormat<> message) {
      return diag::Fail(
          InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
          base::DiagMessage(message));
    };
    const auto declared = port.getDeclaredRange();
    if (!declared.has_value()) {
      return refuse(
          "an interface port whose range is not constant is not yet "
          "supported");
    }
    // Which interface instance is bound at each position is settled during
    // elaboration and read where a name reaches through the port, so this
    // unit's code reading a member of the interface is what depends on which
    // interface that is; a header that leaves it unnamed (LRM 25.3.3) is read
    // the same way. A modport restricts which members a referrer may name and
    // in which direction (LRM 25.5), which is settled where that referrer
    // compiles; what a connection binds is the whole interface instance under
    // any of its views, so the port publishes the same member whichever one
    // names it.
    if (environment_.BindingOf(port).instances.empty()) {
      return refuse("an unconnected interface port is not yet supported");
    }
    // A port carrying a range stands for as many instances as the range has
    // elements (LRM 25.3).
    const hir::TypeId own = objects_type(*declared);
    interface_port_types_.emplace(&port, own);
    return objects(port, own);
  };

  for (const ScopePublicationRecord::Member& member : published.members) {
    auto made = std::visit(
        Overloaded{
            [&](const ScopePublicationRecord::DataObject& data) {
              return cell(*data.symbol, data.holder);
            },
            [&](const ScopePublicationRecord::CovergroupEvent& event)
                -> diag::Result<hir::PublishedMember> {
              // Named by a space, which no identifier holds (LRM 5.6.1), so
              // no name of the source reaches it.
              return hir::PublishedMember{
                  .name = "block event",
                  .holder = DefPathOf(*event.symbol, Names()),
                  .type = unit_.types.Intern(hir::Type{hir::EventType{}}),
                  .storage = hir::VariableStorage{}};
            },
            [&](const ScopePublicationRecord::Instance& instance)
                -> diag::Result<hir::PublishedMember> {
              return objects(*instance.symbol, objects_type(instance.ranges));
            },
            [&](const ScopePublicationRecord::InterfacePort& port) {
              return interface_port(*port.symbol);
            },
            [&](const ScopePublicationRecord::ClockingVariable& variable)
                -> diag::Result<hir::PublishedMember> {
              auto type = std::visit(
                  Overloaded{
                      [&](const slang::ast::ClockVarSymbol* clockvar) {
                        return InternType(
                            clockvar->getType(),
                            frontend::PointSpanOf(clockvar->location));
                      },
                      [&](hir::EventType event) -> diag::Result<hir::TypeId> {
                        return unit_.types.Intern(hir::Type{event});
                      }},
                  variable.holds);
              if (!type) return std::unexpected(std::move(type.error()));
              return hir::PublishedMember{
                  .name = variable.name,
                  .holder = variable.within,
                  .type = *type,
                  .storage = hir::VariableStorage{}};
            }},
        member);
    if (!made) return std::unexpected(std::move(made.error()));
    cls.members.Add(*std::move(made));
  }

  // A subroutine is part of a scope's declared surface: a hierarchical name
  // enables one (LRM 23.6, 25.7), so a caller needs its call protocol, its
  // result, and its formals stated the same way a member's storage is.
  for (const ScopePublicationRecord::Callable& callable : published.callables) {
    auto own = PublishedCallableOf(callable);
    if (!own) return std::unexpected(std::move(own.error()));
    cls.callables.Add(
        DeclaredSubroutineOf<hir::PublishedCallableId>(
            published, callable, *std::move(own)));
  }

  // A construct is published as the source wrote it: how many blocks a loop
  // counted out and which alternative a conditional selected are each
  // object's construction (LRM 27.4, 27.5), and no part of its class.
  for (const ScopePublicationRecord::Construct& construct :
       published.generates) {
    std::visit(
        Overloaded{
            [&](const ScopePublicationRecord::Loop& loop) {
              cls.loops.Add(
                  hir::PublishedLoop{.name = std::string{loop.loop->name}});
            },
            [&](const ScopePublicationRecord::Choice& choice) {
              cls.choices.Add(
                  hir::PublishedChoice{.construct = choice.construct});
            }},
        construct);
  }

  for (const ScopePublicationRecord::DisableTarget& target :
       published.disable_targets) {
    cls.disable_targets.Add(hir::PublishedDisableTarget{.path = target.path});
  }

  for (const ScopePublicationRecord::Extern& declared : published.externs) {
    const std::optional<hir::PublishedCallableId> callable =
        published.callables.IdOf(declared.symbol);
    if (!callable.has_value()) {
      throw InternalError(
          "PublishScopeClass: a subroutine the scope leaves to a connected "
          "module was not published -- please report this as a bug");
    }
    cls.externs.Add(
        hir::PublishedExtern{.callable = *callable, .form = declared.form});
  }

  // The member a declaration a view names stands for. LRM 25.5 confines those
  // names to the interface's own declarations.
  const auto viewed_member =
      [&](const slang::ast::Symbol& declared,
          source::Span span) -> diag::Result<hir::PublishedMemberId> {
    const std::optional<hir::PublishedMemberId> id =
        published.members.IdOf(&declared);
    if (!id.has_value()) {
      return diag::Fail(
          InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
          "a modport naming '{}', which its interface does not declare where "
          "the modport is, is not yet supported",
          declared.name);
    }
    return *id;
  };

  // The storage a name the view admits a write to designates. LRM 25.5.4
  // sends what such a name may be to LRM 23.3.3, where a connection is a
  // continuous assignment and its sink is an lvalue, so the expression always
  // designates storage. A concatenation joins several declarations under one
  // name, which LRM 23.2.2.1 orders most significant first; a designator is
  // that shape with one part.
  const auto designated_parts = [&](const slang::ast::Expression& written,
                                    source::Span span)
      -> diag::Result<std::vector<hir::MemberProjection>> {
    std::vector<const slang::ast::Expression*> written_parts;
    if (const auto* joined =
            written.as_if<slang::ast::ConcatenationExpression>()) {
      for (const auto* operand : joined->operands()) {
        written_parts.push_back(operand);
      }
    } else {
      written_parts.push_back(&written);
    }
    std::vector<hir::MemberProjection> parts;
    parts.reserve(written_parts.size());
    for (const auto* written_part : written_parts) {
      const auto peeled = PeelPortExpression(*written_part);
      if (!peeled.has_value()) {
        return diag::Fail(
            InternSpan(span), diag::DiagCode::kUnsupportedStructuralMember,
            "a modport naming this part of one of its interface's "
            "declarations is not yet supported");
      }
      auto id = viewed_member(*peeled->base, span);
      if (!id) return std::unexpected(std::move(id.error()));
      auto path = PublishPath(*this, peeled->steps, span);
      if (!path) return std::unexpected(std::move(path.error()));
      parts.push_back(
          hir::MemberProjection{.member = *id, .path = *std::move(path)});
    }
    return parts;
  };

  // A modport is a named view of what the interface publishes (LRM 25.5).
  // For a name the view wrote an expression for, what it publishes is decided
  // by the direction it declared, which is why no direction is on this
  // signature -- a referrer never asks which way the name runs, it asks what
  // the name is.
  const auto view_name = [&](const ScopePublicationRecord::ViewName& name)
      -> diag::Result<hir::PublishedModportPort> {
    const slang::ast::ModportPortSymbol& port =
        *std::visit([](const auto& defined) { return defined.port; }, name);
    const auto span = frontend::PointSpanOf(port.location);
    const slang::ast::Expression* connection = &ViewExpressionOf(port);
    return std::visit(
        Overloaded{
            [&](const ScopePublicationRecord::ViewPlace&)
                -> diag::Result<hir::PublishedModportPort> {
              auto interned = InternDeclaredType(port);
              if (!interned) {
                return std::unexpected(std::move(interned.error()));
              }
              auto parts = designated_parts(*connection, span);
              if (!parts) return std::unexpected(std::move(parts.error()));
              return hir::PublishedModportPort{
                  .name = std::string{port.name},
                  .meaning = hir::ViewDefinedPlace{
                      .parts = *std::move(parts), .type = *interned}};
            },
            // Nothing bounds a name offered only for reading to an lvalue, so
            // what crosses is the subroutine this interface evaluates it in,
            // and what the expression reads, which is what a process waiting
            // on the name observes.
            [&](const ScopePublicationRecord::ViewComputed&)
                -> diag::Result<hir::PublishedModportPort> {
              const std::optional<hir::PublishedCallableId> evaluate =
                  published.callables.IdOf(&port);
              if (!evaluate.has_value()) {
                throw InternalError(
                    "PublishSignature: a name a view offers only for reading "
                    "is evaluated by a callable its scope publishes");
              }
              auto observes = ObservedMembers(
                  *connection, [&](const slang::ast::Symbol& symbol) {
                    return viewed_member(symbol, span);
                  });
              if (!observes) {
                return std::unexpected(std::move(observes.error()));
              }
              return hir::PublishedModportPort{
                  .name = std::string{port.name},
                  .meaning = hir::ViewComputedValue{
                      .evaluate = *evaluate, .observes = *std::move(observes)}};
            }},
        name);
  };

  for (const ScopePublicationRecord::View& view : published.views) {
    hir::PublishedModport modport{
        .name = std::string{view.modport->name}, .ports = {}};
    for (const ScopePublicationRecord::ViewName& name : view.names) {
      auto port = view_name(name);
      if (!port) return std::unexpected(std::move(port.error()));
      modport.ports.Add(*std::move(port));
    }
    cls.modports.Add(std::move(modport));
  }

  // A clocking block's events name declarations of this scope, so each crosses
  // as the callables evaluating its operand and qualifier and the members the
  // operand reads, as a view's computed name does.
  for (const ScopePublicationRecord::Clocking& clocking : published.clockings) {
    const auto span = frontend::PointSpanOf(clocking.block->location);
    hir::PublishedClockingBlock block{
        .name = std::string{clocking.block->name}, .events = {}};
    for (const ScopePublicationRecord::ClockingEntry& event : clocking.events) {
      // An operand that is an event waits for a trigger of it (LRM 15.5.2),
      // and any other for a change of its value, which is a change of a member
      // it reads.
      if (event.event->expr.type->isEvent()) {
        block.events.push_back(
            hir::PublishedClockingEntry{
                .evaluate = event.operand,
                .occurrence = hir::PublishedClockingTrigger{},
                .condition = event.condition});
        continue;
      }
      auto observes = ObservedMembers(
          event.event->expr,
          [&](const slang::ast::Symbol& symbol)
              -> diag::Result<hir::PublishedMemberId> {
            const std::optional<hir::PublishedMemberId> id =
                published.members.IdOf(&symbol);
            if (!id.has_value()) {
              return diag::Fail(
                  InternSpan(span),
                  diag::DiagCode::kUnsupportedStructuralMember,
                  "a clocking event reading '{}', which the scope declaring "
                  "the block does not declare, is not yet supported",
                  symbol.name);
            }
            return *id;
          });
      if (!observes) return std::unexpected(std::move(observes.error()));
      block.events.push_back(
          hir::PublishedClockingEntry{
              .evaluate = event.operand,
              .occurrence =
                  hir::PublishedClockingChange{
                      .edge = LowerEventEdge(event.event->edge),
                      .observes = *std::move(observes)},
              .condition = event.condition});
    }
    cls.clocking_blocks.Add(std::move(block));
  }
  return cls;
}

// The variable is the one target of its assignment (LRM 10.3.2), and the
// unit's own text states every assignment of it, since another unit's would
// be a second. An assignment giving the whole of an object of the variable's
// type, as that object holds it, computes nothing: one with a delay gives what
// its source held a while ago, one at a strength gives a value of a net's
// (LRM 10.3.4), a port of another type converts what it carries, and what a
// program instance evaluates -- its own assignments, and its outputs' drives --
// updates its target in the reactive region set, after what it reads may have
// moved again (LRM 24.3.2), so none of those does. An assignment to a `ref`
// port's name is one to the variable connected to it (LRM 23.3.3.2), which
// another unit declares.
void UnitLowerer::FindVariablesAssignedWhole() {
  if (hir::IsProgram(unit_.definition)) return;
  const auto record = [&](const slang::ast::Expression& target,
                          const slang::ast::Type& given) {
    const auto* named = target.as_if<slang::ast::NamedValueExpression>();
    if (named == nullptr ||
        named->symbol.kind != slang::ast::SymbolKind::Variable ||
        !Holds(*named->symbol.getParentScope()) ||
        ReferenceBindingOf(named->symbol).has_value() ||
        !target.type->isMatching(given)) {
      return;
    }
    driven_variables_.insert(&named->symbol);
  };
  // A constant has no storage to show.
  const auto names_whole = [](const slang::ast::Expression& source) {
    const auto* value = source.as_if<slang::ast::ValueExpressionBase>();
    return value != nullptr &&
           (value->symbol.kind == slang::ast::SymbolKind::Variable ||
            value->symbol.kind == slang::ast::SymbolKind::Net ||
            value->symbol.kind == slang::ast::SymbolKind::ModportPort);
  };
  // Every scope the unit holds: its own, and each generate block built in it.
  std::vector<const slang::ast::Scope*> held{scope_};
  while (!held.empty()) {
    const slang::ast::Scope* scope = held.back();
    held.pop_back();
    std::ranges::copy(BlocksBuiltIn(*scope), std::back_inserter(held));
    for (const slang::ast::Symbol& member : MembersOf(*scope)) {
      if (const auto* assign =
              member.as_if<slang::ast::ContinuousAssignSymbol>()) {
        const auto* assignment =
            assign->getAssignment().as_if<slang::ast::AssignmentExpression>();
        const auto [strength0, strength1] = assign->getDriveStrength();
        if (assignment != nullptr && assign->getDelay() == nullptr &&
            !strength0.has_value() && !strength1.has_value() &&
            names_whole(assignment->right())) {
          record(assignment->left(), *assignment->right().type);
        }
        continue;
      }
      const auto* instance = member.as_if<slang::ast::InstanceSymbol>();
      if (instance == nullptr || instance->getDefinition().definitionKind ==
                                     slang::ast::DefinitionKind::Program) {
        continue;
      }
      for (const slang::ast::PortConnection* conn :
           instance->getPortConnections()) {
        const auto* port = conn->port.as_if<slang::ast::PortSymbol>();
        const slang::ast::Expression* expr = conn->getExpression();
        if (port == nullptr || expr == nullptr ||
            port->direction != slang::ast::ArgumentDirection::Out ||
            port->getInternalExpr() != nullptr ||
            port->internalSymbol == nullptr) {
          continue;
        }
        // An output's connection is an assignment of what the port carries,
        // standing in for its right side, to the connected target; one
        // converting that is wrapped in the conversion.
        const auto* assignment =
            expr->as_if<slang::ast::AssignmentExpression>();
        if (assignment != nullptr &&
            assignment->right().kind ==
                slang::ast::ExpressionKind::EmptyArgument) {
          record(assignment->left(), port->getType());
        }
      }
    }
  }
}

auto UnitLowerer::DeclarationStorage(const slang::ast::ValueSymbol& value)
    -> diag::Result<hir::PublishedStorage> {
  if (const auto binding = ReferenceBindingOf(value)) {
    return hir::PublishedStorage{hir::ReferenceStorage{.binding = *binding}};
  }
  if (value.kind == slang::ast::SymbolKind::Parameter) {
    return hir::PublishedStorage{hir::ConstantStorage{}};
  }
  if (IsDrivenVariable(value)) {
    return hir::PublishedStorage{hir::DrivenVariableStorage{}};
  }
  if (const auto* net = value.as_if<slang::ast::NetSymbol>()) {
    auto declared = NetDeclarationOf(*net);
    if (!declared) return std::unexpected(std::move(declared.error()));
    return hir::PublishedStorage{hir::NetStorage{.declaration = *declared}};
  }
  return hir::PublishedStorage{hir::VariableStorage{}};
}

auto UnitLowerer::NetDeclarationOf(const slang::ast::NetSymbol& net)
    -> diag::Result<hir::StructuralNetDecl> {
  return NetDeclOf(
      net, MemberFrame(net, OutermostFrame())
               .InternSpan(frontend::PointSpanOf(net.location)));
}

auto UnitLowerer::ImportSignatureType(
    const hir::UnitSignature& signature, hir::TypeId published) -> hir::TypeId {
  hir::TypeImporter importer = ReadingImporter(signature);
  return importer.Import(published);
}

auto UnitLowerer::PublishingImporter(hir::TypeImportMemo& memo)
    -> hir::TypeImporter {
  return {
      unit_.types,
      signature_.types,
      memo,
      [this](hir::ClassId id) {
        return signature_.ClassIdOf(unit_.classes.KeyOf(id));
      },
      [this](hir::CovergroupId id) {
        return signature_.CovergroupIdOf(unit_.covergroups.KeyOf(id));
      },
      [this](hir::ScopeClassId id) {
        return signature_.ScopeClassIdOf(unit_.scope_classes.KeyOf(id));
      }};
}

auto UnitLowerer::ReadingImporter(const hir::UnitSignature& signature)
    -> hir::TypeImporter {
  return hir::ReaderImporter(
      signature, unit_.types, unit_.classes, unit_.covergroups,
      unit_.scope_classes, signature_type_memos_[&signature]);
}

auto UnitLowerer::ScopeClassOfInstance(
    const slang::ast::InstanceSymbol& instance) -> hir::ScopeClassId {
  return ScopeClassOf(Names().NameOf(instance));
}

auto UnitLowerer::ScopeClassOfElement(
    const slang::ast::Symbol& declared, std::span<const std::uint32_t> selects)
    -> hir::ScopeClassId {
  if (const auto* instance = declared.as_if<slang::ast::InstanceSymbol>()) {
    return ScopeClassOfInstance(*instance);
  }
  const auto shape =
      ResolveInstanceArrayShape(declared.as<slang::ast::InstanceArraySymbol>());
  if (!shape.has_value()) {
    throw InternalError(
        "UnitLowerer::ScopeClassOfElement: a name reaching one instance of an "
        "array reaches an array that builds instances");
  }
  return ScopeClassOfInstance(
      ElementAt(shape->ranges, shape->elements, selects));
}

auto UnitLowerer::ScopeClassBoundTo(
    const slang::ast::InterfacePortSymbol& port,
    std::span<const std::uint32_t> selects) -> hir::ScopeClassId {
  const auto declared = port.getDeclaredRange();
  if (!declared.has_value()) {
    throw InternalError(
        "UnitLowerer::ScopeClassBoundTo: a port reached by name was published, "
        "which a constant range is");
  }
  return ScopeClassOfInstance(
      ElementAt(*declared, environment_.BindingOf(port).instances, selects));
}

auto UnitLowerer::InterfaceClassOf(const slang::ast::InstanceSymbol& instance)
    -> hir::ScopeClassId {
  return unit_.scope_classes.Import(
      hir::ScopeClassKey{
          .unit_name = Names().InterfaceNameOf(instance),
          .class_path = hir::UnitScopeClassPath()});
}

auto UnitLowerer::ScopeClassOf(const std::string& unit_name)
    -> hir::ScopeClassId {
  return ScopeClassOf(
      unit_name, hir::DesignElementOf(Signatures().Instantiated(unit_name))
                     .instance_class.class_path);
}

auto UnitLowerer::ScopeClassTypeOf(hir::ScopeClassId scope_class) const
    -> hir::TypeId {
  return unit_.types.Intern(
      hir::Type{hir::UnitObjectType{.scope_class = scope_class}});
}

auto UnitLowerer::ScopeClassOf(
    const std::string& unit_name, const support::DefPath& class_path)
    -> hir::ScopeClassId {
  const hir::ScopeClassId scope_class = unit_.scope_classes.Import(
      hir::ScopeClassKey{.unit_name = unit_name, .class_path = class_path});
  if (unit_.scope_classes.HasSignature(scope_class)) {
    return scope_class;
  }
  const hir::UnitSignature& signature = Signatures().Instantiated(unit_name);
  const hir::ScopeClassSignature* published =
      hir::DesignElementOf(signature).FindScopeClass(class_path);
  if (published == nullptr) {
    throw InternalError(
        std::format(
            "UnitLowerer::ScopeClassOf: '{}' publishes no scope class "
            "'{}', and a name landed in one",
            unit_name, support::DisplayOf(class_path)));
  }
  hir::TypeImporter importer = ReadingImporter(signature);
  unit_.scope_classes.SetSignature(
      scope_class, hir::ImportScopeClass(importer, *published));
  return scope_class;
}

auto UnitLowerer::ReadOwnDeclarations() -> diag::Result<void> {
  // Each class and covergroup of this unit the lowering entered -- declared
  // by its walk, or named by what it read -- is read as the unit published it,
  // so every body reaching one states it alike. Reading one can enter more, so
  // this runs until it meets none it has not read. One that only a block this
  // construction did not build declares is never entered (LRM 27.5), so the
  // body states nothing of it. One an instance declares is entered on that
  // instance's object (LRM 8.25), so its entries name the instance's class,
  // which is entered with it, whether or not any code here reaches it.
  const auto enter_instance_class =
      [&](const std::optional<support::DefPath>& instance_scope) {
        if (instance_scope.has_value()) {
          ScopeClassOf(unit_.name, *instance_scope);
        }
      };
  base::IdRange<hir::ClassId> classes = unit_.classes.Ids();
  base::IdRange<hir::CovergroupId> covergroups = unit_.covergroups.Ids();
  while (!classes.empty() || !covergroups.empty()) {
    for (const hir::ClassId cls : classes) {
      if (!unit_.classes.IsOwn(cls)) continue;
      enter_instance_class(DeclarationOf(cls).instance_scope);
    }
    for (const hir::CovergroupId covergroup : covergroups) {
      if (!unit_.covergroups.IsOwn(covergroup)) continue;
      if (auto named = NameCoverageLibrary(source::Span{}); !named) {
        return std::unexpected(std::move(named.error()));
      }
      enter_instance_class(CovergroupDeclarationOf(covergroup).instance_scope);
    }
    classes = classes.After(unit_.classes.Ids());
    covergroups = covergroups.After(unit_.covergroups.Ids());
  }
  return {};
}

void UnitLowerer::DeclareOwnNamespace() {
  // Every position the namespace declares exists before any body lowers, since
  // a call may be written before the subroutine it names (LRM 13.7), and a
  // name through a subroutine may reach its statics there too.
  const hir::NamespaceId entry = NamespaceNamed(unit_.name);
  const hir::NamespaceDeclaration& declared =
      unit_.namespaces.Declaration(entry);
  hir::NamespaceDefinition& defined = unit_.namespace_definition.emplace(
      hir::NamespaceDefinition{
          .entry = entry, .variables = {}, .subroutines = {}});
  for (std::size_t i = 0; i < declared.variables.size(); ++i) {
    defined.variables.Declare();
  }
  const ScopePublicationRecord& published = PublicationOf(*scope_);
  for (const ScopePublicationRecord::Member& member : published.members) {
    const auto* data = std::get_if<ScopePublicationRecord::DataObject>(&member);
    if (data == nullptr) continue;
    DefineNamespaceVariable(NameInNamespace(*data), data->id);
  }
  // Each subroutine the namespace declares is the subroutine of its scope at
  // the same position of what it published.
  defined.subroutines = base::Translation<
      hir::NamespaceSubroutineId, hir::StructuralSubroutineId>(
      declared.subroutines.size());
  for (const ScopePublicationRecord::Callable& callable : published.callables) {
    defined.subroutines.Append(
        std::visit(
            Overloaded{
                [](const ScopePublicationRecord::ClockingLanding&)
                    -> hir::StructuralSubroutineId {
                  throw InternalError(
                      "UnitLowerer::DeclareOwnNamespace: a namespace declares "
                      "no clocking block (LRM 14.3) -- please report this as "
                      "a bug");
                },
                [](const ScopePublicationRecord::Subroutine& declared) {
                  return declared.id;
                },
                [](const ScopePublicationRecord::PortDefault& evaluator) {
                  return evaluator.id;
                },
                [](const ScopePublicationRecord::ViewRead& evaluator) {
                  return evaluator.id;
                },
                [](const ScopePublicationRecord::ArgumentDefault& evaluator) {
                  return evaluator.id;
                },
                [](const ScopePublicationRecord::ClockingExpression&
                       evaluator) { return evaluator.id; }},
            callable));
  }
}

void UnitLowerer::DefineNamespaceVariable(
    const support::QualifiedName& name, hir::StructuralDataObjectId object) {
  hir::NamespaceDefinition& defined = *unit_.namespace_definition;
  const std::optional<hir::NamespaceVariableId> variable =
      unit_.namespaces.Declaration(defined.entry).variables.IdOf(name);
  if (!variable.has_value()) {
    throw InternalError(
        std::format(
            "UnitLowerer::DefineNamespaceVariable: namespace '{}' published no "
            "variable '{}' -- please report this as a bug",
            unit_.name, support::DisplayOf(name)));
  }
  defined.variables.Define(*variable, object);
}

auto UnitLowerer::DeclarationOf(hir::ClassId cls)
    -> const hir::ClassDeclaration& {
  if (unit_.classes.HasDeclaration(cls)) {
    return unit_.classes.Declaration(cls);
  }
  const hir::ClassKey& key = unit_.classes.KeyOf(cls);
  const hir::UnitSignature* signature = Signatures().Find(key.unit_name);
  const hir::ClassDeclaration* published =
      signature == nullptr ? nullptr : signature->FindClass(key.class_path);
  if (published == nullptr) {
    throw InternalError(
        std::format(
            "UnitLowerer::DeclarationOf: '{}' published no class '{}', and "
            "every class a unit declares is published",
            key.unit_name, support::DisplayOf(key.class_path)));
  }
  // A value of the class is laid out after the whole of what it extends, and
  // is also a value of each interface class it names and of what those extend,
  // so reading its signature reads the signature of every class it names, and
  // so on up: each states only what its own declaration says. A class of this
  // unit up that lineage is this unit's own, declared already.
  hir::TypeImporter importer = ReadingImporter(*signature);
  unit_.classes.SetDeclaration(
      cls, hir::ImportClassDeclaration(importer, *published));
  const hir::ClassDeclaration& declared = unit_.classes.Declaration(cls);
  for (const hir::ClassId iface : declared.implements) {
    DeclarationOf(iface);
  }
  if (declared.base.has_value()) {
    DeclarationOf(*declared.base);
  }
  return declared;
}

auto UnitLowerer::TypeDefinitionOf(const hir::TypeDeclarationRef& declaration)
    -> const hir::TypeDefinition& {
  if (const hir::TypeDefinition* known =
          unit_.type_definitions.Find(declaration)) {
    return *known;
  }
  // One this unit declares and this specialization did not define is in a
  // block only another specialization built, and is what the unit published.
  const hir::UnitSignature& signature = Signatures().Declaring(declaration);
  hir::TypeImporter importer = ReadingImporter(signature);
  unit_.type_definitions.Define(
      declaration,
      hir::ImportTypeDefinition(
          importer, hir::PublishedTypeDefinition(signature, declaration)));
  return *unit_.type_definitions.Find(declaration);
}

void UnitLowerer::ReadTypeDefinitions() {
  for (base::IdRange<hir::TypeId> joined =
           types_defined_.After(unit_.types.Ids());
       !joined.empty(); joined = joined.After(unit_.types.Ids())) {
    for (const hir::TypeId id : joined) {
      if (const hir::TypeDeclarationRef* declaration =
              unit_.types.Get(id).NamedDeclaration()) {
        TypeDefinitionOf(*declaration);
      }
    }
    types_defined_ = joined;
  }
}

namespace {

// The name of the lowering whose values `decl` is published among. That is
// the namespace holding it -- a package, a `$unit` scope or a class's
// specialization -- which is lowered one way only, so its one lowering is
// named as the unit is.
auto NamespaceLoweringNameOf(
    const slang::ast::Symbol& decl, const InstanceNames& names) -> std::string {
  return CompilationUnitName(UnitHomeOf(decl), names);
}

// The scope of its unit a parameter is published under, each block by where
// it stands: blocks of one class may each settle a constant of their own (LRM
// 27.4), so where each stands is what tells their values apart.
auto HolderOf(
    const slang::ast::ParameterSymbol& param,
    const GenerateConstructs& generates) -> support::DefPath {
  return DefPathOf(param.getParentScope()->asSymbol(), PathNames(generates));
}

}  // namespace

auto UnitLowerer::ParameterValueOf(
    const slang::ast::ParameterSymbol& param, source::SpanId span) const
    -> diag::Result<hir::ConstantValue> {
  if (Owns(param)) {
    return MakeConstantValue(param.getValue(), param.getType(), span);
  }
  // Another instance's parameter is the constant the environment says it
  // settled to; a namespace's is the value it published.
  if (StandsInAnotherInstance(*param.getParentScope())) {
    return MakeConstantValue(
        environment_.SettledValueOf(param), param.getType(), span);
  }
  const std::string holding = NamespaceLoweringNameOf(param, Names());
  const auto& published = Signatures().ValuesOf(holding).parameters;
  const std::optional<hir::PublishedParameterId> found = published.IdOf(
      support::QualifiedName{
          .within = HolderOf(param, Generates()),
          .name = std::string{param.name}});
  if (!found.has_value()) {
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedExpressionForm,
        "a constant of this type is not yet supported");
  }
  return published.Get(*found).value;
}

void UnitLowerer::PublishParameterValues() {
  hir::NamespaceValues& values = values_.emplace();
  const auto publish = [&](const slang::ast::Symbol& member) {
    const auto* param = member.as_if<slang::ast::ParameterSymbol>();
    if (param == nullptr || !Holds(*param->getParentScope())) {
      return;
    }
    auto value = MakeConstantValue(
        param->getValue(), param->getType(),
        InternSpan(frontend::PointSpanOf(param->location)));
    if (!value) return;
    values.parameters.Add(
        hir::PublishedParameter{
            .name = std::string{param->name},
            .holder = HolderOf(*param, Generates()),
            .value = *std::move(value)});
  };
  WalkOwnDeclarations(publish);
}

auto UnitLowerer::TakeValues() -> std::optional<hir::NamespaceValues> {
  return std::exchange(values_, std::nullopt);
}

void UnitLowerer::PublishTypeDefinitions() {
  hir::TypeImportMemo memo;
  hir::TypeImporter importer = PublishingImporter(memo);
  for (const auto& [declaration, definition] : unit_.type_definitions) {
    if (!unit_.IsItself(declaration.unit_name) ||
        signature_.type_definitions.Find(declaration) != nullptr) {
      continue;
    }
    signature_.type_definitions.Define(
        declaration, hir::ImportTypeDefinition(importer, definition));
  }
}

auto UnitLowerer::NamespaceOf(const slang::ast::Symbol& unit)
    -> hir::NamespaceId {
  return NamespaceNamed(CompilationUnitName(unit, Names()));
}

auto UnitLowerer::NamespaceNamed(std::string unit_name) -> hir::NamespaceId {
  hir::NamespaceKey key{.unit_name = std::move(unit_name)};
  const auto [id, entered] = unit_.namespaces.Enter(key);
  if (!entered) return id;
  // What a namespace declares is what it published, read the first time a
  // name reaches it -- by its own unit as by any other, so the two read one
  // declaration.
  const hir::UnitSignature* signature = Signatures().Find(key.unit_name);
  const auto* declared =
      signature == nullptr
          ? nullptr
          : std::get_if<hir::NamespaceDeclaration>(&signature->unit);
  if (declared == nullptr) {
    throw InternalError(
        std::format(
            "UnitLowerer::NamespaceNamed: '{}' declares a name and published "
            "no namespace -- please report this as a bug",
            key.unit_name));
  }
  hir::TypeImporter importer = ReadingImporter(*signature);
  unit_.namespaces.SetDeclaration(
      id, hir::ImportNamespaceDeclaration(importer, *declared));
  return id;
}

auto UnitLowerer::NamespaceSubroutineOf(const slang::ast::SubroutineSymbol& sym)
    -> hir::NamespaceSubroutineRef {
  const slang::ast::Symbol& unit = *DeclaringNamespaceUnit(sym);
  const hir::NamespaceId owner = NamespaceOf(unit);
  const std::optional<hir::NamespaceSubroutineId> subroutine =
      unit_.namespaces.Declaration(owner).subroutines.IdOf(
          std::string{sym.name});
  if (!subroutine.has_value()) {
    throw InternalError(
        std::format(
            "UnitLowerer::NamespaceSubroutineOf: '{}' declares '{}' and "
            "published no such subroutine -- please report this as a bug",
            unit_.namespaces.KeyOf(owner).unit_name, sym.name));
  }
  return hir::NamespaceSubroutineRef{.owner = owner, .subroutine = *subroutine};
}

}  // namespace lyra::lowering::ast_to_hir
