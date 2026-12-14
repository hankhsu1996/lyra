#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

// What a random variable of type `type` is made of, each of which the call
// chooses: the variable itself, or each element of an array, at any depth
// (LRM 18.4).
auto ChosenValueType(const hir::TypePool& types, hir::TypeId type)
    -> hir::TypeId {
  const hir::Type& held = types.Get(type);
  if (const auto* array = held.As<hir::UnpackedArrayType>()) {
    return ChosenValueType(types, array->element_type);
  }
  if (const auto* array = held.As<hir::DynamicArrayType>()) {
    return ChosenValueType(types, array->element_type);
  }
  if (const auto* queue = held.As<hir::QueueType>()) {
    return ChosenValueType(types, queue->element_type);
  }
  return type;
}

// What a listed variable the call cannot yet choose is made of, in the
// standard's words, so a refusal names what it met.
auto ListedKindText(const hir::TypePool& types, hir::TypeId chosen)
    -> std::string_view {
  return types.Get(chosen).Visit(
      Overloaded{
          [](const hir::ScalarBitType&) { return "integral variable"; },
          [](const hir::PackedArrayType&) { return "integral variable"; },
          [](const hir::PackedStructType&) { return "integral variable"; },
          [](const hir::PackedUnionType&) { return "integral variable"; },
          [](const hir::EnumType&) { return "enumerated variable"; },
          [](const hir::UnpackedStructType&) { return "unpacked structure"; },
          [](const hir::UnpackedUnionType&) { return "unpacked union"; },
          [](const hir::UnpackedArrayType&) { return "unpacked array"; },
          [](const hir::DynamicArrayType&) { return "dynamic array"; },
          [](const hir::QueueType&) { return "queue"; },
          [](const hir::AssociativeArrayType&) { return "associative array"; },
          [](const hir::WildcardIndexType&) { return "associative array"; },
          [](const hir::StringType&) { return "'string' variable"; },
          [](const hir::EventType&) { return "'event' variable"; },
          [](const hir::RealType&) { return "'real' variable"; },
          [](const hir::ShortRealType&) { return "'shortreal' variable"; },
          [](const hir::RealTimeType&) { return "'realtime' variable"; },
          [](const hir::ChandleType&) { return "'chandle' variable"; },
          [](const hir::ClassHandleType&) { return "class handle"; },
          [](const hir::ImportedClassHandleType&) { return "class handle"; },
          [](const hir::WeakHandleType&) { return "class handle"; },
          [](const hir::CovergroupHandleType&) { return "covergroup"; },
          [](const hir::UnitObjectType&) { return "instance"; },
          [](const hir::UnitObjectsType&) { return "instance"; },
          [](const hir::VirtualInterfaceType&) { return "virtual interface"; },
          [](const hir::NullType&) { return "'null'"; },
          [](const hir::DynamicType&) { return "variable of this type"; },
          [](const hir::VoidType&) { return "'void'"; }});
}

// The property what a call lists lies in: the class declaring it, whether it
// is static, and its position among that class's properties of its kind.
struct ListedProperty {
  hir::ClassId owner;
  bool is_static;
  std::uint32_t position;
};

// The declared variable what a call lists is part of, and how that part is
// declared random.
struct ListedDeclaration {
  std::optional<ListedProperty> property;
  support::RandomQualifier random = support::RandomQualifier::kNone;
};

// The variable a listed place lies in is the property its outermost property
// select names, since that select leads through a handle into an object's own
// storage, or else the variable its selects begin from: a property, as its
// class declares it, or a variable of a scope, which declares nothing random.
// Within it, the outermost member select of an unpacked
// structure names a part declared by its own qualifier (LRM 18.4); every other
// select -- an element, a bit, a member of a packed structure, which is an
// integral value -- names what lies in the part around it, declared as that
// part is.
auto ListedDeclarationOf(const ConstraintWriter& w, hir::ExprId variable)
    -> ListedDeclaration {
  const hir::CompilationUnit& hir = w.Lowerer().Owner().Hir();
  std::optional<support::RandomQualifier> member_random;
  const auto declared = [&](std::optional<ListedProperty> property,
                            support::RandomQualifier random) {
    return ListedDeclaration{
        .property = property, .random = member_random.value_or(random)};
  };
  const auto instance = [&](const hir::ClassPropertyTarget& property) {
    return declared(
        ListedProperty{
            .owner = property.owner,
            .is_static = false,
            .position = property.field.value},
        hir.classes.Declaration(property.owner)
            .properties.Get(property.field)
            .random);
  };
  const hir::Place place = hir::PlaceOf(w.Lowerer().HirExprs(), variable);
  for (const hir::Projection& projection : place.projections) {
    if (const auto* property =
            std::get_if<hir::PropertyProjection>(&projection.kind)) {
      return instance(property->property);
    }
    const auto* member = std::get_if<hir::FieldProjection>(&projection.kind);
    const auto* structure = hir.types.Get(HirExpr(w, projection.from).type)
                                .As<hir::UnpackedStructType>();
    if (member != nullptr && structure != nullptr &&
        !member_random.has_value()) {
      member_random =
          hir.DefinitionOf(*structure).fields[member->field.value].random;
    }
  }
  const auto* primary =
      std::get_if<hir::PrimaryExpr>(&HirExpr(w, place.base).data);
  if (primary != nullptr) {
    if (const auto* property =
            std::get_if<hir::ClassPropertyRef>(&primary->data)) {
      return instance(property->target);
    }
    if (const auto* property =
            std::get_if<hir::StaticPropertyRef>(&primary->data)) {
      const hir::ClassStaticPropertyTarget target = std::visit(
          Overloaded{
              [](const hir::RunTimeClassStaticTarget& t) { return t.property; },
              [](const hir::ClassStaticPropertyTarget& t) { return t; }},
          property->target);
      return declared(
          ListedProperty{
              .owner = target.owner,
              .is_static = true,
              .position = target.prop.value},
          hir.classes.Declaration(target.owner)
              .static_properties.Get(target.prop)
              .random);
    }
  }
  return declared(std::nullopt, support::RandomQualifier::kNone);
}

// Where the calling object's class declares a variable the call lists, as its
// hooks reach a random handle: the class it extends first, and in each class
// its properties in declaration order, then its static ones (LRM 18.5.13.1).
// A class's call lists only its properties.
auto DeclaredRank(const ConstraintWriter& w, hir::ExprId variable)
    -> std::tuple<std::size_t, bool, std::uint32_t> {
  const std::optional<ListedProperty> property =
      ListedDeclarationOf(w, variable).property;
  if (!property.has_value()) {
    throw InternalError(
        "DeclaredRank: a class's call lists a name that is no property of its "
        "class -- please report this as a bug");
  }
  const hir::ClassRegistry& classes = w.Lowerer().Owner().Hir().classes;
  std::size_t bases = 0;
  for (std::optional<hir::ClassId> at = classes.BaseOf(property->owner);
       at.has_value(); at = classes.BaseOf(*at)) {
    ++bases;
  }
  return {bases, property->is_static, property->position};
}

// The parts of a variable the call lists, each chosen as it would be were the
// variable declared random with its mode on: a value declared `randc` stays
// cyclic, and every other is chosen as `rand` is (LRM 18.11).
auto ListedPartsOf(const ConstraintWriter& w, hir::ExprId variable)
    -> std::vector<RandomPart> {
  return RandomPartsOf(
      w.Lowerer().Owner().Hir(), HirExpr(w, variable).type,
      ListedDeclarationOf(w, variable).random ==
              support::RandomQualifier::kRandc
          ? support::RandomQualifier::kRandc
          : support::RandomQualifier::kRand);
}

// The parts of what a call lists that hold handles, each bringing every
// object it names whatever its mode, as a declared random handle whose mode is
// on does (LRM 18.4), in the order `ranked` holds them, so the objects they
// bring rank in it (LRM 18.5.13.1). Named once, before any object the call
// joins reaches what its own handles name.
auto ListHandles(const ConstraintWriter& w, std::span<const hir::ExprId> ranked)
    -> diag::Result<void> {
  const hir::TypePool& types = w.Lowerer().Owner().Hir().types;
  for (const hir::ExprId variable : ranked) {
    std::vector<RandomPart> handles = ListedPartsOf(w, variable);
    std::erase_if(handles, [&](const RandomPart& part) {
      return !HoldsHandles(types, part.type);
    });
    if (handles.empty()) {
      continue;
    }
    auto reached = NameStorage(w, variable);
    if (!reached) return std::unexpected(std::move(reached.error()));
    for (const RandomPart& part : handles) {
      AppendRandomWalk(
          w.Unit(), w.Block(), [&] { return w.Problem(); },
          BuiltinFn::kRandomizeListNested, {},
          ReferenceBound(
              w, PathToPart(
                     w.Lowerer().Owner(), w.Block(), reached->storage,
                     HirExpr(w, variable).type, part)));
    }
  }
  return {};
}

// The part `part` of the listed variable `variable`, which `reached` names.
// Where the select names bits of the variable, which the front end accepts as
// an extension, only those bits are chosen.
auto ListValue(
    const ConstraintWriter& w, hir::ExprId variable,
    const StorageNamed& reached, const RandomPart& part) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::TypePool& types = unit_lowerer.Hir().types;
  const hir::TypeId chosen = ChosenValueType(types, part.type);
  if (!w.Unit().types.Get(unit_lowerer.TranslateType(chosen)).IsIntegral()) {
    return diag::Fail(
        HirExpr(w, variable).span, diag::DiagCode::kUnsupportedExpressionForm,
        "randomizing a listed {} is not yet supported",
        ListedKindText(types, chosen));
  }
  const NamedReference named = ReferenceBound(
      w, PathToPart(
             unit_lowerer, w.Block(), reached.storage,
             HirExpr(w, variable).type, part));
  const bool cyclic = part.random == support::RandomQualifier::kRandc;
  BuiltinFn listed =
      cyclic ? BuiltinFn::kRandomizeListRandc : BuiltinFn::kRandomizeList;
  std::vector<mir::ExprId> chosen_bits;
  const std::optional<mir::ExprId> members =
      ChosenMembers(unit_lowerer, w.Block(), part.type);
  if (reached.bits.has_value()) {
    // A select naming bits that lie at no position -- an index with an
    // unknown bit, or past the vector (LRM 11.5.1) -- names none, and the call
    // chooses none of them.
    const std::expected<PositionsOfPart, UnnumberedPart>& bits = *reached.bits;
    if (!bits.has_value() || members.has_value()) {
      return diag::Fail(
          HirExpr(w, variable).span, diag::DiagCode::kUnsupportedExpressionForm,
          "randomizing a listed part of a variable other than its bits, or "
          "bits of an enumerated type, is not yet supported");
    }
    listed = cyclic ? BuiltinFn::kRandomizeListBitsRandc
                    : BuiltinFn::kRandomizeListBits;
    chosen_bits = {bits->reached_first, bits->reached_count};
  }
  if (members.has_value()) {
    w.Effect(
        BuiltinFn::kConstraintMembers, {named.Reference(w.Block()), *members});
  }
  AppendRandomWalk(
      w.Unit(), w.Block(), [&] { return w.Problem(); }, listed,
      std::move(chosen_bits), named);
  return {};
}

// The other parts of what a call lists, chosen whether or not they are
// declared random (LRM 18.11).
auto ListValues(const ConstraintWriter& w, std::span<const hir::ExprId> listed)
    -> diag::Result<void> {
  const hir::TypePool& types = w.Lowerer().Owner().Hir().types;
  for (const hir::ExprId variable : listed) {
    std::vector<RandomPart> values = ListedPartsOf(w, variable);
    std::erase_if(values, [&](const RandomPart& part) {
      return HoldsHandles(types, part.type);
    });
    if (values.empty()) {
      continue;
    }
    // A variable is named by the storage of its own the select reaches.
    auto reached = NameStorage(w, variable);
    if (!reached) return std::unexpected(std::move(reached.error()));
    for (const RandomPart& part : values) {
      if (auto r = ListValue(w, variable, *reached, part); !r) {
        return r;
      }
    }
  }
  return {};
}

auto OnArgument(const ConstraintWriter& w, hir::ExprId on)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, on), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return ReduceToCondition(
      w.Unit(), w.Block(), w.Block().Add(*std::move(value)));
}

// The object a call acts on, as the value reaching it, read where a variable
// holds it.
auto ObjectArgument(const ConstraintWriter& w, hir::ExprId object)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, object), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Block().AsValue(w.Unit().types, w.Block().Add(*std::move(value)));
}

auto StringArgument(const ConstraintWriter& w, const std::string& text)
    -> mir::ExprId {
  return BuildStringValueExpr(w.Unit(), w.Block(), text);
}

auto StaticKey(
    const ConstraintWriter& w, const hir::StaticConstraintBlockMode& mode)
    -> std::string {
  return StaticConstraintModeKey(
      w.Lowerer().Owner().Hir(), mode.introducer, mode.block);
}

}  // namespace

auto LowerRandomizeExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandomizeExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter outer(lowerer, steps.Frame());
  mir::CompilationUnit& unit = outer.Unit();
  std::optional<mir::LocalId> object;
  std::optional<mir::LocalId> problem;
  std::vector<hir::ExprId> listed;
  // What the call lists, in the order the objects its handles bring rank: a
  // class's call by where its class declares each, and a scope's call, whose
  // variables no class or structure declares, as it writes them (LRM
  // 18.5.13.1).
  std::vector<hir::ExprId> ranked;
  auto begun = std::visit(
      Overloaded{
          [&](const hir::RandomizedClassObject& target) -> diag::Result<void> {
            auto handle = ObjectArgument(outer, target.object);
            if (!handle) return std::unexpected(std::move(handle.error()));
            const mir::TypeId handle_type = outer.Block().Get(*handle).type;
            object = outer.Bind(handle_type, *handle);
            const BuiltinFn begin = std::visit(
                Overloaded{
                    [](const hir::DeclaredRandomVariables&) {
                      return BuiltinFn::kRandomizeObject;
                    },
                    [&](const hir::ListedRandomVariables& l) {
                      listed = l.variables;
                      ranked = listed;
                      std::ranges::stable_sort(ranked, {}, [&](hir::ExprId v) {
                        return DeclaredRank(outer, v);
                      });
                      return BuiltinFn::kRandomizeObjectListed;
                    }},
                target.variables);
            problem = outer.Bind(
                unit.builtins.constraint_problem,
                outer.Call(
                    begin,
                    {outer.Block().ReadLocal(*object, handle_type),
                     outer.Block().Add(
                         BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()))},
                    unit.builtins.constraint_problem));
            return {};
          },
          [&](const hir::RandomizedScopeVariables& target)
              -> diag::Result<void> {
            listed = target.variables;
            ranked = listed;
            problem = outer.Bind(
                unit.builtins.constraint_problem,
                outer.Call(
                    BuiltinFn::kRandomizeScope,
                    {outer.Block().Add(
                        BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()))},
                    unit.builtins.constraint_problem));
            return {};
          }},
      call.target);
  if (!begun) return std::unexpected(std::move(begun.error()));

  WalkFrame within = steps.Frame().WithConstraintProblem(*problem);
  if (object.has_value()) {
    within = within.WithRandomizedObject(*object);
  }
  // The call is a series of steps, each stating the description whole and
  // ending in what the problem answers next: hold what is chosen first -- a
  // size a `foreach` or a reduction waits for (LRM 18.5.7.1), the variables a
  // function is handed (LRM 18.5.11) -- grow an array a constraint reads past,
  // or solve. Each statement first fixes the objects the call joins: those the
  // handles it lists name, and then what every object it has joined reaches by
  // its own handles, an array of them once its size is held.
  mir::Block pass;
  const ConstraintWriter w(lowerer, within.WithBlock(&pass));
  if (auto r = ListHandles(w, ranked); !r) {
    return std::unexpected(std::move(r.error()));
  }
  w.Effect(BuiltinFn::kRandomizeReachObjects, {});
  if (auto r = ListValues(w, listed); !r) {
    return std::unexpected(std::move(r.error()));
  }
  w.Effect(BuiltinFn::kRandomizeConstrain, {});
  if (call.with.has_value()) {
    if (auto r = LowerConstraintInto(w, *call.with, std::nullopt); !r) {
      return std::unexpected(std::move(r.error()));
    }
  }
  const ConstraintWriter after(lowerer, within);
  after.Block().AppendStmt(
      mir::DoWhileStmt{
          .condition = after.Call(
              BuiltinFn::kRandomizeNextStep, {after.Problem()},
              unit.builtins.machine_bool),
          .scope = after.Block().AddScope(std::move(pass))});
  const mir::ExprId answer =
      after.Call(BuiltinFn::kRandomizeFinish, {after.Problem()}, result_type);
  return steps.Build(answer);
}

auto LowerRandModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeSetExpr& call) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto done = std::visit(
      Overloaded{
          [&](const hir::RandomVariableMode& m) -> diag::Result<mir::ExprId> {
            auto named = NameModeVariables(w, m.variable);
            if (!named) return std::unexpected(std::move(named.error()));
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            const mir::TypeId on_type = w.Block().Get(*on).type;
            const mir::LocalId held = w.Bind(on_type, *on);
            // Each call but the last is a statement; the last is the value
            // the call expression answers.
            std::optional<mir::ExprId> set;
            for (const NamedModeVariable& variable : *named) {
              if (set.has_value()) {
                w.Block().AppendStmt(mir::ExprStmt{.expr = *set});
              }
              set = w.Call(
                  BuiltinFn::kRandModeSet,
                  {variable.declared, variable.positions,
                   w.Block().ReadLocal(held, on_type)},
                  w.Unit().builtins.void_type);
            }
            return *set;
          },
          [&](const hir::ObjectModes& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kObjectRandModeSet, {*object, *on},
                w.Unit().builtins.void_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

auto LowerRandModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::RandModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto named = NameModeVariables(w, call.target.variable);
  if (!named) return std::unexpected(std::move(named.error()));
  // The value form names one variable (LRM 18.8), which the front end checks.
  const NamedModeVariable& variable = named->front();
  return steps.Build(w.Call(
      BuiltinFn::kRandModeGet, {variable.declared, variable.positions},
      result_type));
}

auto RandomPartsOf(
    const hir::CompilationUnit& hir, hir::TypeId type,
    support::RandomQualifier random) -> std::vector<RandomPart> {
  std::vector<RandomPart> parts;
  const auto walk = [&](const auto& self, RandomPart part) -> void {
    const auto* structure_type =
        hir.types.Get(part.type).As<hir::UnpackedStructType>();
    if (structure_type == nullptr) {
      parts.push_back(std::move(part));
      return;
    }
    const hir::UnpackedStructDefinition& structure =
        hir.DefinitionOf(*structure_type);
    for (std::uint32_t i = 0; i < structure.fields.size(); ++i) {
      const hir::UnpackedAggregateField& member = structure.fields[i];
      if (!support::IsRandom(member.random)) {
        continue;
      }
      RandomPart inner{
          .members = part.members,
          .type = member.type,
          .random = member.random};
      inner.members.push_back(base::ComponentIndex{.value = i});
      self(self, std::move(inner));
    }
  };
  walk(walk, RandomPart{.members = {}, .type = type, .random = random});
  return parts;
}

auto PathToPart(
    UnitLowerer& unit_lowerer, mir::Builder block, AccessPath variable,
    hir::TypeId type, const RandomPart& part) -> AccessPath {
  const hir::CompilationUnit& hir = unit_lowerer.Hir();
  for (const base::ComponentIndex member : part.members) {
    const hir::Type& structure = hir.types.Get(type);
    type = hir.DefinitionOf(structure.Get<hir::UnpackedStructType>())
               .fields[member.value]
               .type;
    variable = DescendInto(
        std::move(variable), MemberStep(
                                 unit_lowerer, block, structure, member,
                                 unit_lowerer.TranslateType(type)));
  }
  return variable;
}

auto HoldsHandles(const hir::TypePool& types, hir::TypeId type) -> bool {
  const hir::Type& chosen = types.Get(ChosenValueType(types, type));
  return chosen.Is<hir::ClassHandleType>() ||
         chosen.Is<hir::ImportedClassHandleType>();
}

void AppendRandomWalk(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::function<mir::ExprId()>& problem, support::BuiltinFn begin,
    std::vector<mir::ExprId> begin_operands, const NamedReference& variable) {
  begin_operands.insert(begin_operands.begin(), problem());
  begin_operands.push_back(variable.Reference(block));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = begin}, std::move(begin_operands),
                  unit.builtins.void_type))});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(RandomWalkStep(
              unit, block, variable.Reference(block), problem(),
              variable.type))});
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeBuiltinCall(
                  unit, block.Body(), support::BuiltinFn::kRandomWalkEnd,
                  std::nullopt, {problem()}, unit.builtins.void_type))});
}

auto ChosenMembers(
    UnitLowerer& unit_lowerer, mir::Builder block, hir::TypeId type)
    -> std::optional<mir::ExprId> {
  const mir::TypeId value = unit_lowerer.TranslateType(
      ChosenValueType(unit_lowerer.Hir().types, type));
  if (!unit_lowerer.Unit().types.Get(value).Is<mir::EnumType>()) {
    return std::nullopt;
  }
  return mir::BuildEnumMemberTable(unit_lowerer.Unit(), block, value);
}

auto StaticConstraintModeKey(
    const hir::CompilationUnit& unit, hir::ClassId introducer,
    std::string_view block) -> std::string {
  const hir::ClassKey& key = unit.classes.KeyOf(introducer);
  return std::format(
      "{}::{}::{}", key.unit_name, support::DisplayOf(key.class_path), block);
}

auto LowerConstraintModeSetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeSetExpr& call) -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  const mir::TypeId void_type = w.Unit().builtins.void_type;
  auto done = std::visit(
      Overloaded{
          [&](const hir::ConstraintBlockMode& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kConstraintModeSet,
                {*object, StringArgument(w, m.name), *on}, void_type);
          },
          [&](const hir::StaticConstraintBlockMode& m)
              -> diag::Result<mir::ExprId> {
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kStaticConstraintModeSet,
                {StringArgument(w, StaticKey(w, m)), *on}, void_type);
          },
          [&](const hir::ObjectModes& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            return w.Call(
                BuiltinFn::kObjectConstraintModeSet, {*object, *on}, void_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

auto LowerConstraintModeGetExpr(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    const hir::ConstraintModeGetExpr& call, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  BlockBuilder steps(frame);
  const ConstraintWriter w(lowerer, steps.Frame());
  auto done = std::visit(
      Overloaded{
          [&](const hir::ConstraintBlockMode& m) -> diag::Result<mir::ExprId> {
            auto object = ObjectArgument(w, m.object);
            if (!object) return object;
            return w.Call(
                BuiltinFn::kConstraintModeGet,
                {*object, StringArgument(w, m.name)}, result_type);
          },
          [&](const hir::StaticConstraintBlockMode& m)
              -> diag::Result<mir::ExprId> {
            return w.Call(
                BuiltinFn::kStaticConstraintModeGet,
                {StringArgument(w, StaticKey(w, m))}, result_type);
          }},
      call.target);
  if (!done) return std::unexpected(std::move(done.error()));
  return steps.Build(*done);
}

}  // namespace lyra::lowering::hir_to_mir
