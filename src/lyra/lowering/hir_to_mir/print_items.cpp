#include "lyra/lowering/hir_to_mir/print_items.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/expression/saved_values.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/pattern_rendering.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/integral_constant_folding.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/format_parse.hpp"
#include "lyra/value/integral_format.hpp"
#include "lyra/value/tagged_union.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What an empty argument contributes to the text (LRM 21.2.1).
auto EmptyArgumentItem() -> RuntimePrintItem {
  return RuntimePrintLiteral{.text = " "};
}

// A format specification as the machine integers it is built from, in the
// order its constructor takes them (LRM 21.2.1.2). Every field is stated: a
// directive that writes no modifiers states each at its default. A constant's
// text and a run's text are the same text because both specifications are
// built from this one list.
auto FormatSpecFields(const FormatSpec& spec, std::int64_t time_unit_power)
    -> std::array<std::int64_t, 6> {
  return {
      static_cast<std::int64_t>(spec.kind),
      spec.modifiers.width,
      spec.modifiers.precision,
      spec.modifiers.zero_pad ? 1 : 0,
      spec.modifiers.left_align ? 1 : 0,
      time_unit_power};
}

// Whether the text a conversion gives an integral operand follows from the
// operand alone. A time conversion also reads what `$timeformat` set (LRM
// 20.4.3), and the assignment pattern reads the operand's declared type (LRM
// 21.2.1.6).
auto ReadsOnlyItsOperand(value::FormatKind kind) -> bool {
  switch (kind) {
    case value::FormatKind::kDecimal:
    case value::FormatKind::kHex:
    case value::FormatKind::kBinary:
    case value::FormatKind::kOctal:
    case value::FormatKind::kString:
    case value::FormatKind::kChar:
    case value::FormatKind::kRealDecimal:
    case value::FormatKind::kRealExponential:
    case value::FormatKind::kRealGeneral:
    case value::FormatKind::kUnformattedTwoState:
    case value::FormatKind::kUnformattedFourState:
    case value::FormatKind::kStrength:
      return true;
    case value::FormatKind::kAssignmentPattern:
    case value::FormatKind::kTime:
      return false;
  }
  std::unreachable();
}

// The conversion an argument no format specification took is written in (LRM
// 21.2.1.1). The task's radix names the digits of an integral value, and a
// string is written as a character string. A real is written in decimal
// notation in every task, as %f writes it, which is how the front end writes
// one it evaluates; converting it to an integer would write another text for
// the same call.
auto DefaultFormatKind(const hir::Type& type, support::PrintRadix radix)
    -> value::FormatKind {
  if (type.IsFloating()) return value::FormatKind::kRealDecimal;
  if (type.Is<hir::StringType>()) return value::FormatKind::kString;
  switch (radix) {
    case support::PrintRadix::kDecimal:
      return value::FormatKind::kDecimal;
    case support::PrintRadix::kBinary:
      return value::FormatKind::kBinary;
    case support::PrintRadix::kOctal:
      return value::FormatKind::kOctal;
    case support::PrintRadix::kHex:
      return value::FormatKind::kHex;
  }
  std::unreachable();
}

// The members %u and %z write an unpacked structure or union through (LRM
// 21.2.1.1), in declaration order: every member of a structure and the first
// of a union. A tagged union's first member is there to be read only while its
// tag names it (LRM 7.3.2, 11.9), so its reading waits behind that test.
struct UnformattedMembers {
  std::vector<hir::TypeId> types;
  bool behind_tag_test;
};

auto UnformattedMembersOf(const UnitLowerer& owner, hir::TypeId type)
    -> std::optional<UnformattedMembers> {
  const std::optional<mir::RecordKind> kind =
      mir::RecordKindOf(owner.Unit(), owner.TranslateType(type));
  if (!kind.has_value()) return std::nullopt;
  std::vector<hir::TypeId> members =
      MemberTypesOf(owner, owner.Hir().types.Get(type));
  switch (*kind) {
    case mir::RecordKind::kStruct:
      return UnformattedMembers{
          .types = std::move(members), .behind_tag_test = false};
    case mir::RecordKind::kUnion:
      members.resize(1);
      return UnformattedMembers{
          .types = std::move(members), .behind_tag_test = false};
    case mir::RecordKind::kTaggedUnion:
      members.resize(1);
      return UnformattedMembers{
          .types = std::move(members), .behind_tag_test = true};
  }
  std::unreachable();
}

// Whether %u and %z write a value of `type`: an integral one, or an unpacked
// structure or union each member they write it through is itself one they
// write.
auto HasUnformattedForm(const UnitLowerer& owner, hir::TypeId type) -> bool {
  const std::optional<UnformattedMembers> members =
      UnformattedMembersOf(owner, type);
  if (!members.has_value()) {
    return owner.Unit().types.Get(owner.TranslateType(type)).IsIntegral();
  }
  return std::ranges::all_of(members->types, [&](hir::TypeId member) {
    return HasUnformattedForm(owner, member);
  });
}

auto IsRecordWithUnformattedForm(const UnitLowerer& owner, hir::TypeId type)
    -> bool {
  return UnformattedMembersOf(owner, type).has_value() &&
         HasUnformattedForm(owner, type);
}

// The type of the integral value whose unformatted form is what %u and %z
// write a value of `type` as: whole units for each integral member written,
// since the operation on each member writes whole units of it, holding x and z
// where any of those members can.
auto UnformattedFormType(const UnitLowerer& owner, hir::TypeId type)
    -> mir::TypeId {
  const mir::CompilationUnit& unit = owner.Unit();
  const std::optional<UnformattedMembers> members =
      UnformattedMembersOf(owner, type);
  if (!members.has_value()) {
    const mir::IntegralType& integral =
        unit.types.Get(owner.TranslateType(type)).Integral();
    return mir::PackedVectorOf(
        unit.types,
        value::UnformattedUnits(integral.bit_width) *
            value::kUnformattedUnitBits,
        integral.state_kind);
  }
  std::uint64_t width = 0;
  mir::IntegralStateKind state_kind = mir::IntegralStateKind::kTwoState;
  for (const hir::TypeId member : members->types) {
    const mir::IntegralType& form =
        unit.types.Get(UnformattedFormType(owner, member)).Integral();
    width += form.bit_width;
    if (form.state_kind == mir::IntegralStateKind::kFourState) {
      state_kind = mir::IntegralStateKind::kFourState;
    }
  }
  return mir::PackedVectorOf(unit.types, width, state_kind);
}

// What the function answering a type's unformatted form returns: the form,
// and whether every member it is written through was read, as a function with
// an output argument answers its result beside that output. A member left
// unread is zero in the form.
constexpr base::ComponentIndex kUnformattedForm{0};
constexpr base::ComponentIndex kEveryMemberRead{1};

auto UnformattedFormResultType(
    const mir::CompilationUnit& unit, mir::TypeId form) -> mir::TypeId {
  return CompletionPayloadType(unit, {form, unit.builtins.machine_bool});
}

auto UnformattedFormOf(UnitLowerer& owner, hir::TypeId type) -> mir::CallableId;

// What a call of the function answering the unformatted form of an unpacked
// structure or union returned, held in a local: the form, and whether every
// member it is written through was read. Each is read in the block that uses
// it, since an expression belongs to the block it is built in.
struct UnformattedFormResult {
  mir::LocalId result;
  mir::TypeId result_type;
  mir::TypeId form_type;

  [[nodiscard]] auto Form(mir::Builder block) const -> mir::ExprId {
    return ProjectCompletionComponent(
        block, result, result_type, kUnformattedForm, form_type);
  }
  [[nodiscard]] auto EveryMemberRead(
      const mir::CompilationUnit& unit, mir::Builder block) const
      -> mir::ExprId {
    return ProjectCompletionComponent(
        block, result, result_type, kEveryMemberRead,
        unit.builtins.machine_bool);
  }
};

auto CallUnformattedForm(
    UnitLowerer& owner, const WalkFrame& frame, mir::ExprId value,
    hir::TypeId type) -> UnformattedFormResult {
  const mir::CompilationUnit& unit = owner.Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId form_type = UnformattedFormType(owner, type);
  const mir::TypeId result_type = UnformattedFormResultType(unit, form_type);
  const mir::LocalId result = DeclareLocal(
      frame, block.Add(
                 mir::MakeCallExpr(
                     mir::Direct{
                         .target =
                             mir::CallableTarget{
                                 .callable = UnformattedFormOf(owner, type)}},
                     {value}, result_type)));
  return UnformattedFormResult{
      .result = result, .result_type = result_type, .form_type = form_type};
}

// The function answering the unformatted form %u and %z write a value of the
// unpacked structure or union `type` in (LRM 21.2.1.1), over one value
// parameter: each member's form beside the one before it, the first member
// lowest, a member that is itself such a structure or union answered by its
// own type's function. It reads a member as an access to it does, so a tagged
// union's first member only while its tag names it (LRM 11.9), and raises
// nothing: whether every member was read is answered beside the form, for a
// print knowing its conversion to raise at once and one whose format is
// computed to carry to the conversion.
auto BuildUnformattedFormCode(UnitLowerer& owner, hir::TypeId type)
    -> mir::CallableCode {
  mir::CompilationUnit& unit = owner.Unit();
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  CallableBindings bindings(unit, code);
  const mir::TypeId aggregate_type = owner.TranslateType(type);
  const mir::LocalId value = code.AddLocal(aggregate_type);
  code.params = {value};
  const mir::TypeId form_type = UnformattedFormType(owner, type);
  code.result_type = UnformattedFormResultType(unit, form_type);

  WalkFrame frame;
  frame.bindings = &bindings;
  frame.current_block = &code.Body();
  mir::Builder block = frame.Builder();
  const mir::LocalId form = DeclareLocal(
      frame, mir::BuildIntegralLiteral(
                 unit, block, form_type, mir::IntegralConstant{}));
  const mir::LocalId every_member_read =
      DeclareLocal(frame, BuildMachineBool(unit, block, false));

  const hir::Type& t = owner.Hir().types.Get(type);
  const UnformattedMembers members = *UnformattedMembersOf(owner, type);
  mir::Block behind_tag_test;
  const WalkFrame reading =
      members.behind_tag_test ? frame.WithBlock(&behind_tag_test) : frame;
  mir::Builder read_block = reading.Builder();
  AssignLocal(
      unit, read_block, every_member_read,
      BuildMachineBool(unit, read_block, true));
  std::vector<Evaluation> nested_reads;
  std::uint64_t offset = 0;
  for (std::size_t i = 0; i < members.types.size(); ++i) {
    const hir::TypeId member = members.types[i];
    const mir::TypeId member_type = owner.TranslateType(member);
    const mir::ExprId read = read_block.Add(StepRead(
        unit, read_block,
        TestedMemberStep(
            owner, t, base::ComponentIndex{static_cast<std::uint32_t>(i)},
            member_type),
        read_block.LocalPlace(value, aggregate_type)));
    const mir::TypeId units_type = UnformattedFormType(owner, member);
    mir::ExprId units = read;
    if (UnformattedMembersOf(owner, member).has_value()) {
      const UnformattedFormResult nested =
          CallUnformattedForm(owner, reading, read, member);
      units = nested.Form(read_block);
      nested_reads.emplace_back(
          [nested, &unit](const WalkFrame& at) -> diag::Result<mir::ExprId> {
            return nested.EveryMemberRead(unit, at.Builder());
          });
    } else {
      // A member widens to whole units with zeros whatever its signedness, as
      // an integral operand's last unit does, so it is first read as the
      // unsigned vector of its bits.
      const mir::IntegralType& integral =
          unit.types.Get(member_type).Integral();
      units = ConvertToType(
          unit, read_block,
          ConvertToType(
              unit, read_block, read,
              mir::PackedVectorOf(
                  unit.types, integral.bit_width, integral.state_kind)),
          units_type);
    }
    read_block.AppendStmt(
        mir::ExprStmt{
            .expr = read_block.Add(BuildStoreExpr(
                unit, read_block,
                AccessPath{
                    .owner = read_block.LocalPlace(form, form_type),
                    .descent = {DescentStep{
                        .to =
                            StepToBits{
                                .start = BuildConstantPosition(
                                    unit, read_block,
                                    static_cast<std::int64_t>(offset))},
                        .part_type = units_type}}},
                units))});
    offset += unit.types.Get(units_type).Integral().bit_width;
  }
  const diag::Result<void> assigned =
      AssignAllHoldInOrder(unit, reading, every_member_read, nested_reads);
  if (!assigned) {
    throw InternalError(
        "BuildUnformattedFormCode: reading a member's form refused");
  }
  if (members.behind_tag_test) {
    block.AppendIfThen(
        BuildHoldsMember(
            owner, block, block.LocalPlace(value, aggregate_type), type,
            base::ComponentIndex{0}, hir::CaseKeyword::kCase),
        std::move(behind_tag_test));
  }

  block.AppendStmt(
      mir::ReturnStmt{
          .value = block.Add(
              mir::Expr{
                  .data =
                      mir::CompositeExpr{
                          .parts =
                              {block.ReadLocal(form, form_type),
                               block.ReadLocal(
                                   every_member_read,
                                   unit.builtins.machine_bool)}},
                  .type = code.result_type})});
  return code;
}

// The function answering the unformatted form of `type`, built where a print
// first writes a value of it that way and shared by every later one in the
// unit, a structure's own and every one holding it alike.
auto UnformattedFormOf(UnitLowerer& owner, hir::TypeId type)
    -> mir::CallableId {
  return owner.GetOrCreateCallable(owner.UnformattedFormsByType(), type, [&] {
    return BuildUnformattedFormCode(owner, type);
  });
}

// The returned expression is detached for the caller to intern.
auto LowerFormatOperand(
    ExprLowerer& lowerer, WalkFrame frame, hir::ExprId hir_arg)
    -> diag::Result<mir::Expr> {
  const hir::Expr& hir_expr = lowerer.HirExprs().Get(hir_arg);
  auto lowered_or = lowerer.LowerExpr(hir_expr, frame);
  if (!lowered_or) return std::unexpected(std::move(lowered_or.error()));
  return *std::move(lowered_or);
}

// Whether an operand is an integral value named as part of a net whose net type
// resolves its drivers, each bit of which has a strength of its own (LRM
// 28.12). An unpacked aggregate is no scalar and no vector of them, and a
// sampled value (LRM 16.5.1) is a value read earlier and no net.
auto NamesNetWithStrength(
    const ExprLowerer& lowerer, const WalkFrame& frame, hir::ExprId operand)
    -> bool {
  if (frame.reads_as_of == ReadsAsOf::kPreponed) return false;
  const UnitLowerer& owner = lowerer.Owner();
  const mir::TypeId type =
      owner.TranslateType(lowerer.HirExprs().Get(operand).type);
  if (!owner.Unit().types.Get(type).IsIntegral()) return false;
  // The net is what the last virtual interface on the way leads to (LRM 25.9),
  // or, with none on the way, what the name begins from.
  const hir::Place place = hir::PlaceOf(lowerer.HirExprs(), operand);
  const auto component =
      std::ranges::find_if(place.projections, [](const hir::Projection& p) {
        return std::holds_alternative<hir::InterfaceComponentProjection>(
            p.kind);
      });
  const std::optional<hir::PublishedStorage> storage = PublishedStorageOf(
      lowerer, lowerer.HirExprs().Get(
                   component != place.projections.end() ? component->select
                                                        : place.base));
  if (!storage.has_value()) return false;
  const auto* net = std::get_if<hir::NetStorage>(&*storage);
  return net != nullptr && net->declaration.resolved;
}

// Part of a net an operand names, reached once, where the operand is evaluated:
// the statement of a call made later (LRM 16.4), and the print anywhere else.
struct NetOperand {
  AccessPath part;
  WalkFrame evaluated_in;
  bool evaluated_earlier = false;
};

auto LowerNetOperand(
    ExprLowerer& lowerer, const WalkFrame& frame, hir::ExprId operand)
    -> diag::Result<NetOperand> {
  const hir::Expr& expr = lowerer.HirExprs().Get(operand);
  const bool earlier = IsArgumentEvaluatedEarlier(lowerer, expr, frame);
  const WalkFrame evaluated_in =
      (earlier ? *frame.arguments_evaluated_earlier->statement : frame)
          .WithSpan(expr.span);
  auto named = lowerer.LowerAccessPath(expr, evaluated_in);
  if (!named) return std::unexpected(std::move(named.error()));
  return NetOperand{
      .part = Settled(lowerer.Owner().Unit(), evaluated_in, *std::move(named)),
      .evaluated_in = evaluated_in,
      .evaluated_earlier = earlier};
}

// `computed`, built where the operand is evaluated, as the print reads it.
auto ReadWherePrinted(
    ExprLowerer& lowerer, const WalkFrame& frame, const NetOperand& net,
    mir::ExprId computed) -> mir::ExprId {
  if (!net.evaluated_earlier) return computed;
  const BindingOriginId held =
      DeclareSynthesizedLocal(lowerer.Owner(), net.evaluated_in, computed);
  return frame.Builder().Add(HeldPlace(frame, held));
}

// The text LRM 21.2.1.4 writes the strength of `net` as.
auto BuildNetStrengthText(
    ExprLowerer& lowerer, const WalkFrame& frame, const NetOperand& net)
    -> mir::ExprId {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = net.evaluated_in.Builder();
  const PositionsOfPart positions =
      PositionsWithinNet(unit, net.evaluated_in, net.part);
  return ReadWherePrinted(
      lowerer, frame, net,
      block.Add(
          mir::MakeNetStrengthTextCallExpr(
              OwnerPlace(net.part), positions.first,
              mir::BuildMachineCount(unit, block, positions.count),
              positions.reached_first, positions.reached_count,
              unit.builtins.string)));
}

auto BuildPrintValueItem(
    ExprLowerer& lowerer, WalkFrame frame, hir::ExprId hir_arg, FormatSpec spec)
    -> diag::Result<RuntimePrintItem> {
  // The strength conversion writes what drives a net, which the net's value
  // does not say (LRM 21.2.1.4).
  if (spec.kind == value::FormatKind::kStrength &&
      NamesNetWithStrength(lowerer, frame, hir_arg)) {
    const auto net = LowerNetOperand(lowerer, frame, hir_arg);
    if (!net) return std::unexpected(net.error());
    // The operand is read as any operand is, so a member of a tagged union its
    // tag does not name is refused (LRM 11.9).
    mir::Builder evaluated_in = net->evaluated_in.Builder();
    evaluated_in.AppendStmt(
        mir::ExprStmt{
            .expr = PathValueAsDeclared(
                lowerer.Owner().Unit(), evaluated_in, net->part)});
    return RuntimePrintValue(
        BuildNetStrengthText(lowerer, frame, *net),
        FormatSpec(value::FormatKind::kString, value::FormatModifiers{}));
  }

  mir::Builder block = frame.Builder();
  auto lowered_or = LowerFormatOperand(lowerer, frame, hir_arg);
  if (!lowered_or) return std::unexpected(std::move(lowered_or.error()));
  mir::Expr lowered = *std::move(lowered_or);

  const mir::Type& value_type = lowerer.Owner().Unit().types.Get(lowered.type);
  const bool is_integral = value_type.IsIntegral();
  const bool is_handle = value_type.Is<mir::UnmanagedRefType>() ||
                         value_type.Is<mir::ManagedRefType>();
  const hir::TypeId source_type = lowerer.HirExprs().Get(hir_arg).type;

  // LRM 21.2.1.6 gives a handle a text under the assignment pattern, which is
  // what a handle given with no format prints. The front end also accepts one
  // under an integer conversion, where the standard gives a handle no reading,
  // and the handle prints its one text there too. A format
  // string the program computes reaches no directive here, so the runtime
  // formatter answers that one on its own.
  if (is_handle) {
    spec = FormatSpec(value::FormatKind::kAssignmentPattern, spec.modifiers);
  }

  // %s formats by operand type (LRM 21.2.1.7): a String and a packed value
  // each format directly, without building a string value. An unpacked array
  // of bytes formats as its stream, as a packed value holding its bytes does,
  // under %s and with no format specification alike (LRM 21.2.1.1); its
  // assignment pattern is its type's.
  if (IsArrayOfBytes(lowerer.Owner().Unit(), lowered.type) &&
      spec.kind != value::FormatKind::kAssignmentPattern) {
    return RuntimePrintValue(
        CharactersOf(
            lowerer.Owner().Unit(), block, block.Add(std::move(lowered))),
        FormatSpec(value::FormatKind::kString, spec.modifiers));
  }

  // %u and %z write an unpacked structure or union as the integral value whose
  // unformatted form is its members' (LRM 21.2.1.1), reading each member as an
  // access to it does: a tagged union's first member is read only while its tag
  // names it (LRM 11.9).
  if (value::WritesUnformattedData(spec.kind) &&
      IsRecordWithUnformattedForm(lowerer.Owner(), source_type)) {
    const UnformattedFormResult form = CallUnformattedForm(
        lowerer.Owner(), frame, block.Add(std::move(lowered)), source_type);
    mir::AppendRunTimeCheck(
        lowerer.Owner().Unit(), block,
        form.EveryMemberRead(lowerer.Owner().Unit(), block),
        std::string(value::kInconsistentMemberRead));
    return RuntimePrintValue(form.Form(block), spec);
  }

  // A constant has one text under a conversion that reads nothing but its
  // operand, so it is stated here, by the formatter the run would have asked.
  if (is_integral && ReadsOnlyItsOperand(spec.kind)) {
    std::optional<std::string> text = mir::FoldFormattedText(
        lowerer.Owner().Unit(), lowered,
        std::make_from_tuple<value::FormatSpec>(FormatSpecFields(spec, 0)));
    if (text.has_value()) {
      return RuntimePrintLiteral{.text = *std::move(text)};
    }
  }

  const mir::ExprId value = block.Add(std::move(lowered));

  // A type that names how a value of it reads (LRM 21.2.1.6) is rendered where
  // that type is still in hand, and what reaches the runtime is the text --
  // occupying whatever field the directive asked of the operand as a whole.
  if (spec.kind == value::FormatKind::kAssignmentPattern) {
    switch (PatternReadingOf(lowerer.Owner().Hir(), source_type)) {
      case PatternReading::kTheTypeNamesTheValue:
      case PatternReading::kTheTypeNamesItsMembers:
        return RuntimePrintValue(
            BuildAssignmentPatternText(
                lowerer.Owner(), frame, value, source_type),
            FormatSpec(value::FormatKind::kString, spec.modifiers));
      case PatternReading::kTheValueAnswers:
        break;
    }
  }

  return RuntimePrintValue(value, spec);
}

// The readings the type of an operand gives it, held in `value`: an
// enumeration, a packed structure and a packed union carry their value beside
// the text their type gives, an integer conversion printing the one and `%p`
// the other (LRM 21.2.1.6), an unpacked array of bytes its characters beside
// its text, an unpacked structure or union %u and %z write its unformatted form
// beside its text, and any other aggregate only the text (LRM 21.2.1.1).
auto BuildFormatArgOfType(
    UnitLowerer& owner, const WalkFrame& frame, mir::LocalId value,
    mir::TypeId value_type, hir::TypeId source_type) -> mir::ExprId {
  mir::CompilationUnit& unit = owner.Unit();
  mir::Builder block = frame.Builder();
  const auto read_value = [&] { return block.ReadLocal(value, value_type); };

  const auto make_arg = [&](mir::Callee callee,
                            std::vector<mir::ExprId> parts) {
    return block.Add(
        mir::MakeCallExpr(
            std::move(callee), std::move(parts), unit.builtins.format_arg));
  };

  // The text is named too, so the two halves of an operand that reads only as
  // its pattern are one object rather than two renderings of one value.
  const auto bind_text = [&] {
    const mir::LocalId text = DeclareLocal(
        frame,
        BuildAssignmentPatternText(owner, frame, read_value(), source_type));
    return block.ReadLocal(text, unit.builtins.string);
  };

  // An unpacked array of bytes prints as its characters under %s, and as its
  // pattern under %p (LRM 21.2.1.6, 21.2.1.7).
  if (IsArrayOfBytes(unit, value_type)) {
    const mir::LocalId characters =
        DeclareLocal(frame, CharactersOf(unit, block, read_value()));
    return make_arg(
        mir::Direct{.target = support::BuiltinFn::kCharactersFormatArgMake},
        {mir::Borrow(
             unit, block, block.ReadLocal(characters, unit.builtins.bit_vec)),
         mir::Borrow(unit, block, bind_text())});
  }

  const auto make_patterned = [&] {
    return make_arg(
        mir::Direct{.target = support::BuiltinFn::kPatternedFormatArgMake},
        {mir::Borrow(unit, block, read_value()),
         mir::Borrow(unit, block, bind_text())});
  };

  switch (PatternReadingOf(owner.Hir(), source_type)) {
    case PatternReading::kTheValueAnswers:
      return make_arg(
          mir::Construct{}, {mir::Borrow(unit, block, read_value())});
    case PatternReading::kTheTypeNamesTheValue:
      return make_patterned();
    case PatternReading::kTheTypeNamesItsMembers: {
      // A packed structure or union is an integral value (LRM 7.2.1), which
      // every integer conversion prints.
      if (unit.types.Get(value_type).IsIntegral()) return make_patterned();

      // An unpacked structure or union %u and %z write carries its members'
      // unformatted form beside its text (LRM 21.2.1.1). Which conversion reads
      // it is known only at run time, so whether every member was read rides
      // with the form, for the conversion to raise the mismatch an access to
      // the member would (LRM 11.9).
      if (IsRecordWithUnformattedForm(owner, source_type)) {
        const UnformattedFormResult form =
            CallUnformattedForm(owner, frame, read_value(), source_type);
        return make_arg(
            mir::Direct{.target = support::BuiltinFn::kRecordFormatArgMake},
            {mir::Borrow(unit, block, form.Form(block)),
             form.EveryMemberRead(unit, block),
             mir::Borrow(unit, block, bind_text())});
      }
      return make_arg(
          mir::Direct{.target = support::BuiltinFn::kRenderedFormatArgMake},
          {mir::Borrow(unit, block, bind_text())});
    }
  }
  std::unreachable();
}

// One operand of a format string the program computes (LRM 21.3.3). Such a
// string reaches no directive until it is parsed, so each operand carries the
// readings its type gives it, and one that names part of a net the text of its
// strength besides (LRM 21.2.1.4).
//
// Each operand is named once and every use of it refers to that name, so an
// operand used twice is evaluated once -- which is what an operand whose
// evaluation the design can observe requires.
auto BuildRuntimeFormatOperand(
    ExprLowerer& lowerer, WalkFrame frame, hir::ExprId hir_arg)
    -> diag::Result<mir::ExprId> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const hir::TypeId source_type = lowerer.HirExprs().Get(hir_arg).type;
  const auto format_arg = [&](mir::ExprId value) {
    const mir::TypeId value_type = block.Get(value).type;
    return BuildFormatArgOfType(
        lowerer.Owner(), frame, DeclareLocal(frame, value), value_type,
        source_type);
  };
  if (!NamesNetWithStrength(lowerer, frame, hir_arg)) {
    auto lowered = LowerFormatOperand(lowerer, frame, hir_arg);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return format_arg(block.Add(*std::move(lowered)));
  }

  const auto net = LowerNetOperand(lowerer, frame, hir_arg);
  if (!net) return std::unexpected(net.error());
  const mir::ExprId value = block.AsValue(
      unit.types,
      ReadWherePrinted(
          lowerer, frame, *net,
          PathValueAsDeclared(unit, net->evaluated_in.Builder(), net->part)));
  const mir::ExprId text = block.ReadLocal(
      DeclareLocal(
          frame, block.AsValue(
                     unit.types, BuildNetStrengthText(lowerer, frame, *net))),
      unit.builtins.string);
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = support::BuiltinFn::kNetFormatArgMake},
          {mir::Borrow(unit, block, format_arg(value)),
           mir::Borrow(unit, block, text)},
          unit.builtins.format_arg));
}

// The string LRM 33.7 `%l` names: the library and cell of the text the
// directive was written in. Every instance of that text has the same one, so
// it is a constant of the unit and nothing is asked of the run.
auto BuildLibraryBindingExpr(ExprLowerer& lowerer, const WalkFrame& frame)
    -> mir::ExprId {
  const hir::CompilationUnit& unit = lowerer.Owner().Hir();
  return BuildStringValueExpr(
      lowerer.Owner().Unit(), frame.Builder(),
      std::format("{}.{}", unit.definition.library, unit.definition.cell));
}

// What one directive of a format string contributes. A directive that formats
// a value takes the argument at `next_argument` and moves past it.
auto LowerPrintItemForDirective(
    ExprLowerer& lowerer, WalkFrame frame,
    const value::FormatDirective& directive,
    std::span<const std::optional<hir::ExprId>> arguments,
    std::size_t& next_argument) -> diag::Result<RuntimePrintItem> {
  switch (directive.role) {
    case value::FormatDirective::Role::kLiteral:
      return RuntimePrintLiteral{.text = directive.literal};

    case value::FormatDirective::Role::kModulePath:
      // The directive takes no operand, so it leaves the operand cursor where
      // it found it, and it takes no modifier either.
      return RuntimePrintValue(
          BuildHierarchicalNameExpr(lowerer.Owner().Unit(), frame),
          FormatSpec(value::FormatKind::kString, value::FormatModifiers{}));

    case value::FormatDirective::Role::kLibraryBinding:
      return RuntimePrintValue(
          BuildLibraryBindingExpr(lowerer, frame),
          FormatSpec(value::FormatKind::kString, value::FormatModifiers{}));

    case value::FormatDirective::Role::kValue: {
      if (next_argument >= arguments.size()) {
        throw InternalError(
            "a format string the front end checked takes more arguments than "
            "the call gives");
      }
      const std::optional<hir::ExprId> argument = arguments[next_argument++];
      if (!argument.has_value()) return EmptyArgumentItem();
      return BuildPrintValueItem(
          lowerer, frame, *argument,
          FormatSpec(directive.kind, directive.modifiers));
    }
  }
  std::unreachable();
}

// A format string written in the call at `span`, parsed. The front end has
// checked it, and admits a greater width or precision than a field can have
// here.
auto ParseWrittenFormat(const std::string& format, source::SpanId span)
    -> diag::Result<value::FormatParseResult> {
  value::FormatParseResult parsed = value::ParseFormatString(format);
  switch (parsed.error) {
    case value::FormatParseError::kNone:
      return parsed;
    case value::FormatParseError::kWidthOverflow:
    case value::FormatParseError::kPrecisionOverflow:
      return diag::Fail(
          span, diag::DiagCode::kUnsupportedSubroutineArgument,
          "a field width or a precision above 2147483647 in a format string is "
          "not yet supported");
    case value::FormatParseError::kUnknownSpecifier:
    case value::FormatParseError::kModifierNotPermitted:
      throw InternalError(
          "a format string the front end checked fails to parse");
  }
  std::unreachable();
}

// LRM 21.2.1.3: a %t directive scales by the enclosing scope's time unit, known
// only at lowering -- so its power is materialized here as the spec's sixth
// field rather than read from the directive like the others.
auto BuildFormatSpecExpr(
    mir::CompilationUnit& unit, mir::Builder block, const FormatSpec& spec,
    std::int64_t time_unit_power) -> mir::Expr {
  const bool is_time = spec.kind == value::FormatKind::kTime;
  std::vector<mir::ExprId> args;
  for (const std::int64_t field :
       FormatSpecFields(spec, is_time ? time_unit_power : 0)) {
    args.push_back(mir::BuildMachineIntLiteral(unit, block, field));
  }
  return mir::MakeCallExpr(
      mir::Construct{}, std::move(args), unit.builtins.format_spec);
}

auto BuildPrintItemExpr(
    mir::CompilationUnit& unit, mir::Builder block,
    const RuntimePrintItem& item, std::int64_t time_unit_power) -> mir::Expr {
  return std::visit(
      Overloaded{
          // The characters of the literal and how many it writes, so a zero
          // one is written as any other (LRM 21.2.1, 5.9.1).
          [&](const RuntimePrintLiteral& lit) -> mir::Expr {
            const mir::ExprId length =
                mir::BuildMachineCount(unit, block, lit.text.size());
            const mir::ExprId text =
                block.Add(mir::MakeStringLiteral(unit, lit.text));
            return mir::MakeCallExpr(
                mir::Direct{.target = support::BuiltinFn::kTextPrintItemMake},
                {text, length}, unit.builtins.print_item);
          },
          [&](const RuntimePrintValue& v) -> mir::Expr {
            const mir::ExprId spec = block.Add(
                BuildFormatSpecExpr(unit, block, v.spec, time_unit_power));
            return mir::MakeCallExpr(
                mir::Construct{}, {mir::Borrow(unit, block, v.value), spec},
                unit.builtins.print_item);
          }},
      item);
}

}  // namespace

// What a format string contributes: its text, and each argument one of its
// directives formats, taken from `next_argument` on.
auto LowerFormatStringItems(
    ExprLowerer& lowerer, WalkFrame frame,
    const value::FormatParseResult& parsed,
    std::span<const std::optional<hir::ExprId>> arguments,
    std::size_t& next_argument) -> diag::Result<std::vector<RuntimePrintItem>> {
  std::vector<RuntimePrintItem> items;
  items.reserve(parsed.directives.size());
  for (const auto& directive : parsed.directives) {
    auto item_or = LowerPrintItemForDirective(
        lowerer, frame, directive, arguments, next_argument);
    if (!item_or) return std::unexpected(std::move(item_or.error()));
    items.push_back(*std::move(item_or));
  }
  return items;
}

auto BuildDisplayListPrintItems(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    support::PrintRadix default_radix, std::size_t arg_offset)
    -> diag::Result<std::vector<RuntimePrintItem>> {
  const std::span<const std::optional<hir::ExprId>> arguments{call.arguments};
  std::vector<RuntimePrintItem> items;
  std::size_t next_argument = arg_offset;
  while (next_argument < arguments.size()) {
    const std::optional<hir::ExprId> argument = arguments[next_argument++];
    if (!argument.has_value()) {
      items.push_back(EmptyArgumentItem());
      continue;
    }
    // A string literal in a display list is a format string (LRM 21.2.1).
    const hir::StringLiteral* literal =
        hir::AsStringLiteral(lowerer.HirExprs(), *argument);
    if (literal == nullptr) {
      const hir::Type& type = lowerer.Owner().Hir().types.Get(
          lowerer.HirExprs().Get(*argument).type);
      auto item_or = BuildPrintValueItem(
          lowerer, frame, *argument,
          FormatSpec(
              DefaultFormatKind(type, default_radix),
              value::FormatModifiers{}));
      if (!item_or) return std::unexpected(std::move(item_or.error()));
      items.push_back(*std::move(item_or));
      continue;
    }
    const auto parsed = ParseWrittenFormat(
        literal->value, lowerer.HirExprs().Get(*argument).span);
    if (!parsed) return std::unexpected(parsed.error());
    auto formatted = LowerFormatStringItems(
        lowerer, frame, *parsed, arguments, next_argument);
    if (!formatted) return std::unexpected(std::move(formatted.error()));
    std::ranges::move(*formatted, std::back_inserter(items));
  }
  return items;
}

namespace {

// The call formatting at simulation time, where the format string is parsed
// and its directives bound (LRM 21.3.3), yielding the text or, where `as`
// asks, the string it makes.
// The format string lowers to an SV `string`, and each argument after it
// becomes a bare type-erased operand, since no directive is known yet to bind
// it to a conversion.
auto BuildRuntimeFormatCallExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    std::size_t arg_offset, FormattedAs as) -> diag::Result<mir::Expr> {
  auto& unit = lowerer.Owner().Unit();
  std::vector<hir::ExprId> args;
  args.reserve(call.arguments.size());
  for (const std::optional<hir::ExprId>& argument : call.arguments) {
    if (!argument.has_value()) {
      throw InternalError(
          "BuildRuntimeFormatCallExpr: an empty argument reached a call the "
          "front end admits none to");
    }
    args.push_back(*argument);
  }

  // Naming each operand and formatting through those names are the steps of one
  // block expression, so a name lives exactly as long as the call that borrows
  // it and an operand evaluated once stays evaluated once wherever the call is
  // written -- including inside an arm the design may not take.
  BlockBuilder steps(frame);
  const WalkFrame& step_frame = steps.Frame();
  mir::Builder body = steps.Body();

  // An integral format string, or one an unpacked array of bytes holds,
  // carries its text as bytes (LRM 21.3.3), and reaches the parse as the string
  // value those bytes convert to, which holds no zero byte (LRM 6.16).
  auto format_or = LowerFormatOperand(lowerer, step_frame, args[arg_offset]);
  if (!format_or) return std::unexpected(std::move(format_or.error()));
  const mir::ExprId lowered_format = body.Add(*std::move(format_or));
  const mir::ExprId format_id =
      ConvertToType(unit, body, lowered_format, unit.builtins.string);

  std::vector<mir::ExprId> operands;
  operands.reserve(args.size() - arg_offset - 1);
  for (std::size_t i = arg_offset + 1; i < args.size(); ++i) {
    auto operand_or = BuildRuntimeFormatOperand(lowerer, step_frame, args[i]);
    if (!operand_or) return std::unexpected(std::move(operand_or.error()));
    operands.push_back(*operand_or);
  }
  const mir::TypeId operands_type = mir::MachineArrayOf(
      unit.types, unit.builtins.format_arg, operands.size());
  const mir::ExprId operands_array = body.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(operands)},
          .type = operands_type});

  // The hierarchical name a `%m` renders, the library and cell a `%l` renders
  // and the scope's time unit a `%t` scales against are facts of the call site,
  // not of the format text, so they reach the parse as operands.
  const mir::ExprId path_id =
      BuildHierarchicalNameExpr(lowerer.Owner().Unit(), step_frame);
  const mir::ExprId binding_id = BuildLibraryBindingExpr(lowerer, step_frame);

  const mir::ExprId time_format_id = BuildTimeFormatExpr(unit, body);
  const mir::ExprId time_unit_power = mir::BuildMachineIntLiteral(
      unit, body, static_cast<std::int64_t>(lowerer.Resolution().unit_power));

  const auto [entry, type] = [&] {
    switch (as) {
      case FormattedAs::kText:
        return std::pair{
            support::BuiltinFn::kFormatRuntime, unit.builtins.byte_string};
      case FormattedAs::kString:
        return std::pair{
            support::BuiltinFn::kFormatRuntimeAsString, unit.builtins.string};
    }
    std::unreachable();
  }();
  const mir::ExprId formatted = body.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = entry},
          {format_id, operands_array, path_id, binding_id, time_format_id,
           time_unit_power},
          type));
  return steps.Build(formatted);
}

}  // namespace

auto BuildPrintItemsArray(
    mir::CompilationUnit& unit, mir::Builder block,
    const std::vector<RuntimePrintItem>& items, std::int64_t time_unit_power)
    -> mir::Expr {
  std::vector<mir::ExprId> elements;
  elements.reserve(items.size());
  for (const RuntimePrintItem& item : items) {
    elements.push_back(
        block.Add(BuildPrintItemExpr(unit, block, item, time_unit_power)));
  }
  const mir::TypeId array_type =
      mir::MachineArrayOf(unit.types, unit.builtins.print_item, items.size());
  return mir::Expr{
      .data = mir::CompositeExpr{.parts = std::move(elements)},
      .type = array_type};
}

auto BuildFormatStringTextExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    std::size_t arg_offset, FormattedAs as) -> diag::Result<mir::Expr> {
  const std::span<const std::optional<hir::ExprId>> arguments{call.arguments};
  if (arg_offset >= arguments.size() || !arguments[arg_offset].has_value()) {
    throw InternalError(
        "BuildFormatStringTextExpr: the format-string slot is absent; the "
        "subroutine's argument-count policy should have rejected the call");
  }
  const hir::ExprId format = *arguments[arg_offset];
  const hir::StringLiteral* literal =
      hir::AsStringLiteral(lowerer.HirExprs(), format);
  if (literal != nullptr) {
    const auto parsed =
        ParseWrittenFormat(literal->value, lowerer.HirExprs().Get(format).span);
    if (!parsed) return std::unexpected(parsed.error());
    const auto taken = static_cast<std::size_t>(std::ranges::count(
        parsed->directives, value::FormatDirective::Role::kValue,
        &value::FormatDirective::role));
    std::size_t next_argument = arg_offset + 1;
    // Operands past the last directive are evaluated and contribute nothing,
    // with the front end's warning (LRM 21.3.3), as at run time; any other
    // format string is known only when the call runs.
    if (taken == arguments.size() - next_argument) {
      auto items = LowerFormatStringItems(
          lowerer, frame, *parsed, arguments, next_argument);
      if (!items) return std::unexpected(std::move(items.error()));
      auto& unit = lowerer.Owner().Unit();
      mir::Builder block = frame.Builder();
      const mir::ExprId items_array = block.Add(BuildPrintItemsArray(
          unit, block, *items,
          static_cast<std::int64_t>(lowerer.Resolution().unit_power)));
      return BuildFormatCallExpr(unit, block, items_array, as);
    }
  }
  return BuildRuntimeFormatCallExpr(lowerer, frame, call, arg_offset, as);
}

}  // namespace lyra::lowering::hir_to_mir
