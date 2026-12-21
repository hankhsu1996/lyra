#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <functional>
#include <iterator>
#include <numeric>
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
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/associative_bodies.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

// What a random variable of type `type` is made of, each of which the call
// chooses: the variable itself, or each element of an array of any kind, at
// any depth (LRM 18.4).
auto ChosenValueType(const hir::TypePool& types, hir::TypeId type)
    -> hir::TypeId {
  while (const std::optional<hir::TypeId> element =
             types.Get(type).ContainerElementType()) {
    type = *element;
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

// The declared variable what a call lists is part of, and how it is declared
// random.
struct ListedDeclaration {
  std::optional<ListedProperty> property;
  support::RandomQualifier random = support::RandomQualifier::kNone;
};

// The variable a listed place lies in is the property its outermost property
// select names, since that select leads through a handle into an object's own
// storage, or else the variable its selects begin from: a property, as its
// class declares it, or a variable of a scope, which declares nothing random.
auto ListedDeclarationOf(const ConstraintWriter& w, hir::ExprId variable)
    -> ListedDeclaration {
  const hir::CompilationUnit& hir = w.Lowerer().Owner().Hir();
  const auto declared = [](std::optional<ListedProperty> property,
                           support::RandomQualifier random) {
    return ListedDeclaration{.property = property, .random = random};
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

// The calls that take a walk begun on the whole of the variable `at`'s owner
// holds to the storage `at` reaches, one for each step on the way to storage
// of its own (LRM 18.4): an element by its position, an entry of an
// associative array by its index, and a member of a structure by its place and
// its declaration. A member of a tagged union is storage of its own a union
// lays out under its tag, which no random variable is (LRM 18.4).
auto EnterCallsTo(const ConstraintWriter& w, const AccessPath& at)
    -> std::vector<RandomWalkCall> {
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  mir::TypeId within = OwnerValueType(unit, block.Body(), at.owner);
  std::vector<RandomWalkCall> calls;
  const auto within_value = []() -> void {
    throw InternalError(
        "randomize: a step within a value is taken as a step to storage of its "
        "own -- please report this as a bug");
  };
  for (const DescentStep& step : at.descent.ToStorage()) {
    std::visit(
        Overloaded{
            [&](const StepToElement& element) {
              calls.push_back(
                  {.entry = BuiltinFn::kRandomWalkEnter,
                   .operands = {
                       BuildToInt64Call(unit, block, element.position)}});
            },
            [&](const StepToAssocElement& entry) {
              const mir::TypeId index =
                  unit.types.Get(within).IndexType().value();
              const mir::LocalId key = w.Bind(index, entry.key);
              calls.push_back(RandomWalkEnterEntry(
                  unit, block, within,
                  block.Add(
                      mir::MakeAddressOfExpr(
                          block.LocalPlace(key, index),
                          mir::BorrowedPointerTo(
                              unit.types, index,
                              support::Mutability::kReadOnly)))));
            },
            [&](const StepToComponent& member) {
              std::ranges::move(
                  RandomWalkEnterMember(unit, block, within, member.position),
                  std::back_inserter(calls));
            },
            [&](const StepToTaggedMember&) {
              throw InternalError(
                  "randomize: a member of a tagged union is named as part of "
                  "a random variable -- please report this as a bug");
            },
            [&](const StepToBits&) { within_value(); },
            [&](const StepToWindow&) { within_value(); },
            [&](const StepToCharacter&) { within_value(); },
            [&](const StepToQueueWindow&) { within_value(); },
            [&](const StepToArrayRange&) { within_value(); },
            [&](const StepToUnionMember&) { within_value(); }},
        step.to);
    within = step.part_type;
  }
  return calls;
}

// The walk `begin` begins, handed `operands` before the declared variable
// whole that the storage `reached` names lies in, taken to that storage and
// made there by its own type's code. The enumeration the declared variable is
// made of is stated first, which every part of it below a member takes.
void AppendListedWalk(
    const ConstraintWriter& w, const StorageNamed& reached, BuiltinFn begin,
    std::vector<mir::ExprId> operands) {
  const NamedReference declared = ReferenceBound(
      w, AccessPath{.owner = reached.storage.owner, .descent = {}});
  const std::vector<RandomWalkCall> enter = EnterCallsTo(w, reached.storage);
  if (const std::optional<mir::TypeId> enumeration =
          EnumerationMadeOf(w.Unit(), declared.type)) {
    w.Effect(
        BuiltinFn::kConstraintMembers,
        {declared.Reference(w.Block()),
         mir::BuildEnumMemberTable(w.Unit(), w.Block(), *enumeration)});
  }
  operands.push_back(declared.Reference(w.Block()));
  AppendRandomWalk(
      w.Unit(), w.Block(), [&] { return w.Problem(); },
      RandomWalkCall{.entry = begin, .operands = std::move(operands)}, enter,
      ReferenceBound(w, reached.storage));
}

// Whether what a call lists is chosen as a `randc` variable is: where the
// variable it lies in is declared so, and every other as `rand` is (LRM
// 18.11). A member of a structure below it is chosen by its own declaration.
auto ListedCyclic(const ConstraintWriter& w, hir::ExprId variable) -> bool {
  return support::IsCyclic(ListedDeclarationOf(w, variable).random);
}

// A variable a call lists, and the storage of its own its selects reach, named
// once for every step of a statement that walks it.
struct ListedVariable {
  hir::ExprId variable;
  StorageNamed reached;
};

auto NameListed(const ConstraintWriter& w, std::span<const hir::ExprId> listed)
    -> diag::Result<std::vector<ListedVariable>> {
  std::vector<ListedVariable> named;
  named.reserve(listed.size());
  for (const hir::ExprId variable : listed) {
    auto reached = NameStorage(w, variable);
    if (!reached) return std::unexpected(std::move(reached.error()));
    named.push_back({.variable = variable, .reached = *std::move(reached)});
  }
  return named;
}

// The walk to the part the storage `reached` names, for its mode (LRM 18.8):
// begun on the declared variable whole, and taken part by part to that
// storage.
void AppendModeWalk(const ConstraintWriter& w, const StorageNamed& reached) {
  const std::vector<RandomWalkCall> enter = EnterCallsTo(w, reached.storage);
  w.Effect(
      BuiltinFn::kRandomWalkMode,
      {ReferenceBound(
           w, AccessPath{.owner = reached.storage.owner, .descent = {}})
           .Reference(w.Block())});
  AppendRandomWalkCalls(
      w.Unit(), w.Block(), enter, [&] { return w.Problem(); });
}

// The part each listed variable is, named before any walk of the statement
// reaches it, so that every walk reaching a part within it finds it chosen,
// whichever reaches it first (LRM 18.11).
void ListParts(
    const ConstraintWriter& w, std::span<const ListedVariable> named) {
  for (const ListedVariable& listed : named) {
    AppendModeWalk(w, listed.reached);
    w.Effect(BuiltinFn::kRandomizeListPart, {});
  }
}

// What a call lists that holds handles, each bringing every object it names,
// as a declared random handle whose mode is on does (LRM 18.4), in the order
// `ranked` holds their positions in `named`, so the objects they bring rank in
// it (LRM 18.5.13.1). Walked once, before any object the call joins reaches
// what its own handles name.
void ListHandles(
    const ConstraintWriter& w, std::span<const ListedVariable> named,
    std::span<const std::size_t> ranked) {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  for (const std::size_t at : ranked) {
    const ListedVariable& listed = named[at];
    if (!mir::MayHoldRandomHandle(
            w.Unit(),
            unit_lowerer.TranslateType(HirExpr(w, listed.variable).type))) {
      continue;
    }
    AppendListedWalk(w, listed.reached, BuiltinFn::kRandomizeNested, {});
  }
}

// The listed variable `variable`, which `reached` names, declared as one
// declared random is, its part having been named as one the call lists.
// Where the select names bits of the variable, which the front end accepts
// as an extension, only those bits are chosen.
auto ListValue(
    const ConstraintWriter& w, hir::ExprId variable,
    const StorageNamed& reached) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::TypePool& types = unit_lowerer.Hir().types;
  const hir::TypeId chosen = ChosenValueType(types, HirExpr(w, variable).type);
  if (!types.Get(chosen).Is<hir::UnpackedStructType>() &&
      !w.Unit().types.Get(unit_lowerer.TranslateType(chosen)).IsIntegral()) {
    return diag::Fail(
        HirExpr(w, variable).span, diag::DiagCode::kUnsupportedExpressionForm,
        "randomizing a listed {} is not yet supported",
        ListedKindText(types, chosen));
  }
  const bool cyclic = ListedCyclic(w, variable);
  BuiltinFn listed =
      cyclic ? BuiltinFn::kConstraintRandc : BuiltinFn::kConstraintRand;
  std::vector<mir::ExprId> chosen_bits;
  if (reached.bits.has_value()) {
    // A select naming bits that lie at no position -- an index with an
    // unknown bit, or past the vector (LRM 11.5.1) -- names none, and the call
    // chooses none of them.
    const std::expected<PositionsOfPart, UnnumberedPart>& bits = *reached.bits;
    if (!bits.has_value() ||
        EnumerationMadeOf(
            w.Unit(),
            PathValueType(w.Unit(), w.Block().Body(), reached.storage))
            .has_value()) {
      return diag::Fail(
          HirExpr(w, variable).span, diag::DiagCode::kUnsupportedExpressionForm,
          "randomizing a listed part of a variable other than its bits, or "
          "bits of an enumerated type, is not yet supported");
    }
    listed = cyclic ? BuiltinFn::kRandomizeListBitsRandc
                    : BuiltinFn::kRandomizeListBits;
    chosen_bits = {bits->reached_first, bits->reached_count};
  }
  AppendListedWalk(w, reached, listed, std::move(chosen_bits));
  return {};
}

// The other variables a call lists, chosen whether or not they are declared
// random (LRM 18.11).
auto ListValues(
    const ConstraintWriter& w, std::span<const ListedVariable> named)
    -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  for (const ListedVariable& listed : named) {
    if (mir::HoldsHandles(
            w.Unit(),
            unit_lowerer.TranslateType(HirExpr(w, listed.variable).type))) {
      continue;
    }
    if (auto r = ListValue(w, listed.variable, listed.reached); !r) {
      return r;
    }
  }
  return {};
}

// The walk to the part of a random variable `variable` names, for its mode
// (LRM 18.8), in a problem of its own. The problem is what comes back, which
// the mode is then asked of.
auto ModeWalkTo(const ConstraintWriter& w, hir::ExprId variable)
    -> diag::Result<mir::LocalId> {
  auto reached = NameStorage(w, variable);
  if (!reached) return std::unexpected(std::move(reached.error()));
  mir::CompilationUnit& unit = w.Unit();
  const mir::LocalId problem = w.Bind(
      unit.builtins.constraint_problem,
      w.Call(
          BuiltinFn::kRandomizeScope,
          {w.Block().Add(BuildCurrentRuntimeCallExpr(unit))},
          unit.builtins.constraint_problem));
  AppendModeWalk(
      ConstraintWriter(w.Lowerer(), w.Frame().WithConstraintProblem(problem)),
      *reached);
  return problem;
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
  // The positions in `listed` of what the call lists, in the order the objects
  // its handles bring rank: a class's call by where its class declares each,
  // and a scope's call, whose variables no class or structure declares, as it
  // writes them (LRM 18.5.13.1).
  std::vector<std::size_t> ranked;
  const auto as_written = [&] {
    ranked.resize(listed.size());
    std::ranges::iota(ranked, std::size_t{0});
  };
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
                      as_written();
                      std::ranges::stable_sort(ranked, {}, [&](std::size_t at) {
                        return DeclaredRank(outer, listed[at]);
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
            as_written();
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
  // or solve. Each statement first names the parts the call lists, then fixes
  // the objects the call joins: those the handles it lists name, and then what
  // every object it has joined reaches by its own handles, an array of them
  // once its size is held.
  mir::Block pass;
  const ConstraintWriter w(lowerer, within.WithBlock(&pass));
  auto named = NameListed(w, listed);
  if (!named) return std::unexpected(std::move(named.error()));
  ListParts(w, *named);
  ListHandles(w, *named, ranked);
  w.Effect(BuiltinFn::kRandomizeReachObjects, {});
  if (auto r = ListValues(w, *named); !r) {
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
            // A structure named without a member names every member (LRM
            // 18.8), which its own setting is the nearest of.
            auto problem = ModeWalkTo(w, m.variable);
            if (!problem) return std::unexpected(std::move(problem.error()));
            auto on = OnArgument(w, call.on);
            if (!on) return on;
            const ConstraintWriter walked(
                lowerer, w.Frame().WithConstraintProblem(*problem));
            return walked.Call(
                BuiltinFn::kRandModeSet, {walked.Problem(), *on},
                w.Unit().builtins.void_type);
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
  // The value form names one singular variable (LRM 18.8), which the front
  // end checks.
  auto problem = ModeWalkTo(w, call.target.variable);
  if (!problem) return std::unexpected(std::move(problem.error()));
  const ConstraintWriter walked(
      lowerer, w.Frame().WithConstraintProblem(*problem));
  return steps.Build(
      walked.Call(BuiltinFn::kRandModeGet, {walked.Problem()}, result_type));
}

void AppendRandomWalk(
    const mir::CompilationUnit& unit, mir::Builder block,
    const std::function<mir::ExprId()>& problem, const RandomWalkCall& begin,
    std::span<const RandomWalkCall> enter, const NamedReference& part) {
  std::vector<mir::ExprId> begun = begin.operands;
  begun.insert(begun.begin(), problem());
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = begin.entry}, std::move(begun),
                  unit.builtins.void_type))});
  AppendRandomWalkCalls(unit, block, enter, problem);
  AppendRandomWalkStep(
      unit, block, part.type, [&] { return part.Reference(block); }, problem);
  const std::array end{RandomWalkCall{
      .entry = support::BuiltinFn::kRandomWalkEnd, .operands = {}}};
  AppendRandomWalkCalls(unit, block, end, problem);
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
