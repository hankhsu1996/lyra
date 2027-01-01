#include "lyra/mir_transform/merge_processes.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <set>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/linkage.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/same_expression.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/process_groups.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/part_step.hpp"
#include "lyra/support/read_set.hpp"
#include "lyra/support/start_kind.hpp"

namespace lyra::mir_transform {

namespace {

// The operands of a registration of a process the run is handed in parts: the
// scope it is of, the instance whose text creates it, the scope whose
// execution it runs as, where it is written, and its definition.
constexpr std::size_t kInstanceAt = 1;
constexpr std::size_t kWrittenAt = 3;
constexpr std::size_t kDefinitionAt = 4;

// The value a structure of the library holds in `member`, read off a constant
// that is one.
template <typename Record, typename Member>
auto MemberOf(const mir::ConstantValue& record, Member Record::* member)
    -> const mir::ConstantValue& {
  return std::get<mir::RecordValue>(record.value)
      .parts.at(abi::PositionOf(member));
}

auto NumberIn(const mir::ConstantValue& value) -> std::int64_t {
  return std::get<mir::MachineIntValue>(value.value).value;
}

auto IsNull(const mir::ConstantValue& value) -> bool {
  return std::holds_alternative<mir::NullValue>(value.value);
}

// The entries the view `span` shows.
auto EntriesOf(const mir::CompilationUnit& unit, const mir::ConstantValue& span)
    -> const std::vector<mir::ConstantValue>& {
  const mir::ConstantId array = std::get<mir::SpanValue>(span.value).array;
  return std::get<mir::ArrayValue>(unit.constants.Get(array).value.value)
      .elements;
}

// The constant of the unit whose address `pointer` holds.
auto ConstantAt(
    const mir::CompilationUnit& unit, const mir::ConstantValue& pointer)
    -> const mir::ConstantValue& {
  const auto& to = std::get<mir::PointerValue>(pointer.value).to;
  return unit.constants.Get(std::get<mir::ConstantRef>(to).constant).value;
}

// The function whose address `pointer` holds.
auto FunctionAt(const mir::ConstantValue& pointer) -> mir::CallableId {
  const auto& to = std::get<mir::PointerValue>(pointer.value).to;
  return std::get<mir::FunctionRef>(to).callable;
}

struct ConstantValueHash {
  auto operator()(const mir::ConstantValue& value) const -> std::size_t {
    std::size_t seed = 0;
    mir::HashConstantValue(seed, value);
    return seed;
  }
};

// Whether `location` lies in a variable or net a scope of the design, a package
// or the compilation unit's scope declares: one an object of the design holds,
// or one the program holds for a unit. What a class keeps for all its objects
// (LRM 8.9) is declared by none.
auto IsDeclaredByAScope(
    const mir::CompilationUnit& unit, const mir::ConstantValue& location)
    -> bool {
  const bool reached_by_address_alone = std::ranges::all_of(
      EntriesOf(unit, MemberOf(location, &abi::Location::ops)),
      [](const mir::ConstantValue& op) {
        switch (static_cast<support::LocationOpKind>(
            NumberIn(MemberOf(op, &abi::LocationOp::kind)))) {
          case support::LocationOpKind::kOffset:
          case support::LocationOpKind::kDeref:
            return true;
          case support::LocationOpKind::kRunTimeClassStatics:
          case support::LocationOpKind::kRunTimeClassInstance:
          case support::LocationOpKind::kRunTimeClassResolvedClass:
          case support::LocationOpKind::kRunTimeClassResolvedStatic:
          case support::LocationOpKind::kRunTimeClassPrimarySuper:
            return false;
        }
        throw InternalError("MergeProcesses: unknown LocationOpKind");
      });
  if (!reached_by_address_alone) return false;
  switch (static_cast<support::LocationBase>(
      NumberIn(MemberOf(location, &abi::Location::base)))) {
    case support::LocationBase::kObject:
      return true;
    case support::LocationBase::kAddress: {
      const auto* address = std::get_if<mir::PointerValue>(
          &MemberOf(location, &abi::Location::address).value);
      return address != nullptr &&
             std::holds_alternative<mir::StaticVariableRef>(address->to);
    }
  }
  throw InternalError("MergeProcesses: unknown LocationBase");
}

// The type of the value held at `location`, where that is a variable or a net
// the object declares itself.
auto ValueTypeAt(
    const mir::CompilationUnit& unit, const mir::ConstantValue& location)
    -> std::optional<mir::TypeId> {
  const std::vector<mir::ConstantValue>& steps =
      EntriesOf(unit, MemberOf(location, &abi::Location::ops));
  if (steps.size() != 1) return std::nullopt;
  const auto* offset = std::get_if<mir::OffsetOfValue>(
      &MemberOf(steps.front(), &abi::LocationOp::value).value);
  if (offset == nullptr) return std::nullopt;
  const mir::TypeId cell =
      unit.GetClass(offset->member.owner).fields.Get(offset->member.slot).type;
  const auto* library = unit.types.Get(cell).As<mir::LibraryType>();
  return library != nullptr
             ? library->FindTypeArg(support::LibraryParam::kValue)
             : std::nullopt;
}

// How many positions a value reached by `depth` steps, each into an element,
// within one of `type` has.
auto ExtentOf(
    const mir::CompilationUnit& unit, mir::TypeId type, std::size_t depth)
    -> std::optional<std::int64_t> {
  for (; depth > 0; --depth) {
    const std::optional<mir::ArrayShape> array =
        mir::ArrayShapeOf(unit.types, type);
    if (!array.has_value()) return std::nullopt;
    type = array->element;
  }
  if (const std::optional<mir::ArrayShape> array =
          mir::ArrayShapeOf(unit.types, type)) {
    return static_cast<std::int64_t>(array->count);
  }
  const mir::Type& held = unit.types.Get(type);
  return held.IsIntegral()
             ? std::optional<std::int64_t>{held.Integral().bit_width}
             : std::nullopt;
}

// The number `position` is, where the text fixes it.
auto FixedPosition(const mir::ConstantValue& position)
    -> std::optional<std::int64_t> {
  const auto kind = static_cast<support::PositionKind>(
      NumberIn(MemberOf(position, &abi::Position::kind)));
  switch (kind) {
    case support::PositionKind::kConstant:
      return NumberIn(MemberOf(position, &abi::Position::value));
    case support::PositionKind::kField:
      return std::nullopt;
  }
  throw InternalError("MergeProcesses: unknown PositionKind");
}

// A registration of a process that may run with others as one: the call, the
// constant defining how the process is compiled, and what it accesses.
struct Registration {
  mir::ExprId call;
  mir::ConstantId definition;
  ProcessAccesses accesses;
};

// The processes one body registers of one object, whose accesses name the
// parts `parts` holds, each the static prefix naming it, of the variables whose
// locations `variables` holds.
struct Registered {
  std::vector<Registration> processes;
  base::Interner<mir::ConstantValue, PartId, ConstantValueHash> parts;
  base::Interner<mir::ConstantValue, VariableId, ConstantValueHash> variables;
};

class RegistrationReader {
 public:
  RegistrationReader(const mir::CompilationUnit& unit, Registered& into)
      : unit_(&unit), into_(&into) {
  }

  // Takes the process `call`, an expression of `block`, registers, where it
  // may run with others as one: it runs at once and then waits; it does
  // nothing but access storage, writing as it runs at least one variable and
  // only those a scope declares, and calling no function of the source; and it
  // is told of a change of each value it reads.
  void Take(const mir::Block& block, mir::ExprId call) {
    const auto& registers = std::get<mir::CallExpr>(block.exprs.Get(call).data);
    const mir::ConstantId definition =
        mir::ConstantAddressedBy(block, registers.arguments.at(kDefinitionAt))
            .value();
    const mir::ConstantValue& reaction = unit_->constants.Get(definition).value;
    using Reaction = abi::ReactionDefinition;
    const auto form = static_cast<support::ReactionForm>(
        NumberIn(MemberOf(reaction, &Reaction::form)));
    if (form != support::ReactionForm::kRunThenStop ||
        !OnlyWaitsForChanges(reaction)) {
      return;
    }
    const mir::ConstantValue& process =
        ConstantAt(*unit_, MemberOf(reaction, &Reaction::process));
    using Process = abi::ProcessDefinition;
    // One written apart for each object (LRM 23.11) is handed its place as it
    // is registered, and a registration hands over one place.
    if (IsNull(MemberOf(process, &Process::written_at)) ||
        NumberIn(MemberOf(process, &Process::has_activation)) != 0 ||
        IsNull(MemberOf(process, &Process::summary))) {
      return;
    }
    const mir::ConstantValue& summary =
        ConstantAt(*unit_, MemberOf(process, &Process::summary));
    if (!StatesAllItDoes(summary) || !WritesOnlyWhatScopesDeclare(summary)) {
      return;
    }
    ProcessAccesses accesses = AccessesOf(summary);
    accesses.ignores_its_writes = IsAnImplicitListKind(process);
    accesses.is_idempotent =
        unit_->callables.Get(FunctionAt(MemberOf(reaction, &Reaction::pass)))
            .code.is_idempotent;
    into_->processes.push_back(
        Registration{
            .call = call,
            .definition = definition,
            .accesses = std::move(accesses)});
  }

  static auto IsAnImplicitListKind(const mir::ConstantValue& process) -> bool {
    return static_cast<support::StartKind>(
               NumberIn(MemberOf(process, &abi::ProcessDefinition::kind))) ==
           support::StartKind::kTriggeredProcedure;
  }

 private:
  // Whether the process does nothing before its loop but wait for each change
  // of what it reads, rather than once for all those of an interval.
  static auto OnlyWaitsForChanges(const mir::ConstantValue& reaction) -> bool {
    using Reaction = abi::ReactionDefinition;
    if (!IsNull(MemberOf(reaction, &Reaction::setup)) ||
        IsNull(MemberOf(reaction, &Reaction::waits_on))) {
      return false;
    }
    switch (static_cast<support::RecordedWait>(
        NumberIn(MemberOf(reaction, &Reaction::wait)))) {
      case support::RecordedWait::kContinuous:
      case support::RecordedWait::kImplicitListPerChange:
        return true;
      case support::RecordedWait::kImplicitListPerInterval:
        return false;
    }
    throw InternalError("MergeProcesses: unknown RecordedWait");
  }

  [[nodiscard]] auto StatesAllItDoes(const mir::ConstantValue& summary) const
      -> bool {
    using Summary = abi::AccessSummary;
    const auto none = [&](const mir::ConstantValue& span) {
      return EntriesOf(*unit_, span).empty();
    };
    const std::vector<mir::ConstantValue>& writes =
        EntriesOf(*unit_, MemberOf(summary, &Summary::writes));
    return NumberIn(MemberOf(summary, &Summary::only_accesses_storage)) != 0 &&
           none(MemberOf(summary, &Summary::calls)) &&
           none(MemberOf(summary, &Summary::compared_reads)) &&
           none(MemberOf(summary, &Summary::declared_statics)) &&
           IsNull(MemberOf(summary, &Summary::unreportable)) &&
           IsNull(MemberOf(summary, &Summary::trampoline)) && !writes.empty() &&
           std::ranges::all_of(writes, [](const mir::ConstantValue& write) {
             return static_cast<support::WriteLands>(
                        NumberIn(MemberOf(write, &abi::WrittenPart::lands))) ==
                    support::WriteLands::kAsTheBodyRuns;
           });
  }

  // Whether each variable it writes is one a scope declares. A statement may
  // take a variable over, and the run is told which by the scope declaring it.
  [[nodiscard]] auto WritesOnlyWhatScopesDeclare(
      const mir::ConstantValue& summary) const -> bool {
    return std::ranges::all_of(
        EntriesOf(*unit_, MemberOf(summary, &abi::AccessSummary::writes)),
        [&](const mir::ConstantValue& write) {
          return IsDeclaredByAScope(
              *unit_, MemberOf(
                          MemberOf(write, &abi::WrittenPart::prefix),
                          &abi::StaticPrefix::storage));
        });
  }

  auto AccessesOf(const mir::ConstantValue& summary) -> ProcessAccesses {
    ProcessAccesses accesses;
    for (const mir::ConstantValue& read :
         EntriesOf(*unit_, MemberOf(summary, &abi::AccessSummary::reads))) {
      if (std::optional<VariablePart> part = PartOf(read)) {
        accesses.reads.push_back(*std::move(part));
      }
    }
    for (const mir::ConstantValue& write :
         EntriesOf(*unit_, MemberOf(summary, &abi::AccessSummary::writes))) {
      std::optional<VariablePart> part =
          PartOf(MemberOf(write, &abi::WrittenPart::prefix));
      if (!part.has_value()) continue;
      accesses.writes.push_back(
          PartWritten{
              .part = *std::move(part),
              .whole = static_cast<support::WriteReach>(NumberIn(
                           MemberOf(write, &abi::WrittenPart::reach))) ==
                       support::WriteReach::kWhole});
    }
    return accesses;
  }

  // The part `prefix` names, and none where it names no position at all, as a
  // select past the end of what it selects from does (LRM 11.5.1).
  auto PartOf(const mir::ConstantValue& prefix) -> std::optional<VariablePart> {
    using Prefix = abi::StaticPrefix;
    const mir::ConstantValue& storage = MemberOf(prefix, &Prefix::storage);
    VariablePart part;
    part.id = into_->parts.Intern(prefix);
    part.variable = into_->variables.Intern(storage);
    for (const mir::ConstantValue& step :
         EntriesOf(*unit_, MemberOf(prefix, &Prefix::steps))) {
      const std::optional<std::int64_t> position = FixedPosition(step);
      part.known = part.known && position.has_value();
      part.steps.push_back(position.value_or(0));
    }
    const std::optional<std::int64_t> first =
        FixedPosition(MemberOf(prefix, &Prefix::first));
    const std::optional<std::int64_t> count =
        FixedPosition(MemberOf(prefix, &Prefix::count));
    if (count == 0) return std::nullopt;
    if (!first.has_value() || !count.has_value()) {
      part.known = false;
    } else if (*count != support::kWholePartCount) {
      part.run = PositionRange{.first = *first, .end = *first + *count};
    }
    if (const std::optional<mir::TypeId> type = ValueTypeAt(*unit_, storage);
        type.has_value() && part.known) {
      part.extent = ExtentOf(*unit_, *type, part.steps.size());
    }
    return part;
  }

  const mir::CompilationUnit* unit_;
  Registered* into_;
};

// The processes the statements of `body` register, those of one object, whose
// text one instance creates, together.
auto RegisteredBy(const mir::CompilationUnit& unit, const mir::Block& body)
    -> std::vector<Registered> {
  struct OneObject {
    const mir::CallExpr* first;
    Registered registered;
  };
  std::vector<OneObject> objects;
  for (const mir::StmtId id : body.root_stmts) {
    const auto* evaluates =
        std::get_if<mir::ExprStmt>(&body.stmts.Get(id).data);
    const auto* call = evaluates != nullptr
                           ? mir::BuiltinCallOf(
                                 body.exprs.Get(evaluates->expr),
                                 support::BuiltinFn::kRegisterReaction)
                           : nullptr;
    if (call == nullptr) continue;
    auto object = std::ranges::find_if(objects, [&](const OneObject& seen) {
      return std::ranges::equal(
          std::span(seen.first->arguments).first(kWrittenAt),
          std::span(call->arguments).first(kWrittenAt),
          [&](mir::ExprId a, mir::ExprId b) {
            return mir::IsSameExpression(body, a, b);
          });
    });
    if (object == objects.end()) {
      object = objects.insert(
          objects.end(), OneObject{.first = call, .registered = {}});
    }
    RegistrationReader(unit, object->registered).Take(body, evaluates->expr);
  }
  std::vector<Registered> registered;
  registered.reserve(objects.size());
  for (OneObject& object : objects) {
    registered.push_back(std::move(object.registered));
  }
  return registered;
}

// Processes as one: a pass of its own, and the record naming it, what the one
// waits for and the processes.
class MergedProcess {
 public:
  MergedProcess(
      mir::CompilationUnit& unit, mir::ClassId owner,
      const Registered& registered, const ProcessGroup& group)
      : unit_(&unit),
        owner_(owner),
        registered_(&registered),
        group_(&group),
        summary_(InternSummary()) {
    for (const PartId part : group.waits_for) {
      waited_at_.emplace(part, waited_at_.size());
    }
  }

  auto Intern() -> mir::ConstantId {
    using Record = abi::ReactionDefinition;
    const mir::CallableId pass =
        unit_->AddClassCallable(owner_, std::nullopt, PassCode());
    mir::LibraryRecordBuilder<Record> record(*unit_);
    record.Set(&Record::setup, mir::NullConstant());
    record.Set(
        &Record::pass,
        mir::AddressConstant(
            mir::FunctionRef{.callable = pass}, record.TypeOf(&Record::pass)));
    record.Set(
        &Record::form,
        mir::NumberConstant(
            static_cast<std::int64_t>(support::ReactionForm::kRunThenStop)));
    // On every read stated, since those are what none of the processes writes
    // by that name: an implicit list would leave out one the run finds is
    // storage they write under another.
    record.Set(
        &Record::wait,
        mir::NumberConstant(
            static_cast<std::int64_t>(support::RecordedWait::kContinuous)));
    record.Set(&Record::waits_on, mir::AddressOf(*unit_, summary_));
    record.Set(&Record::process, mir::AddressOf(*unit_, InternProcess()));
    std::vector<mir::ConstantValue> joined;
    joined.reserve(group_->members.size());
    for (const std::size_t member : group_->members) {
      joined.push_back(JoinedOf(member));
    }
    record.Set(
        &Record::joined,
        mir::ViewOf(
            *unit_,
            mir::LibraryTypeOf(
                unit_->types, support::LibraryDecl::kJoinedProcess),
            std::move(joined)));
    return std::move(record).Intern();
  }

 private:
  [[nodiscard]] auto DefinitionOf(std::size_t member) const -> mir::ConstantId {
    return registered_->processes.at(member).definition;
  }

  [[nodiscard]] auto ReactionOf(std::size_t member) const
      -> const mir::ConstantValue& {
    return unit_->constants.Get(DefinitionOf(member)).value;
  }

  [[nodiscard]] auto ProcessOf(std::size_t member) const
      -> const mir::ConstantValue& {
    return ConstantAt(
        *unit_,
        MemberOf(ReactionOf(member), &abi::ReactionDefinition::process));
  }

  [[nodiscard]] auto PassOf(std::size_t member) const -> mir::CallableId {
    return FunctionAt(
        MemberOf(ReactionOf(member), &abi::ReactionDefinition::pass));
  }

  // What the processes access as one: what each writes, and of what they read
  // only what none of them writes, since that is what the one waits for.
  [[nodiscard]] auto InternSummary() const -> mir::ConstantId {
    using Record = abi::AccessSummary;
    std::vector<mir::ConstantValue> reads;
    reads.reserve(group_->waits_for.size());
    for (const PartId part : group_->waits_for) {
      reads.push_back(registered_->parts.Get(part));
    }
    std::vector<mir::ConstantValue> writes;
    for (const std::size_t member : group_->members) {
      const mir::ConstantValue& accesses = ConstantAt(
          *unit_,
          MemberOf(ProcessOf(member), &abi::ProcessDefinition::summary));
      const std::vector<mir::ConstantValue>& written =
          EntriesOf(*unit_, MemberOf(accesses, &Record::writes));
      writes.insert(writes.end(), written.begin(), written.end());
    }
    const auto table = [&](support::LibraryDecl element,
                           std::vector<mir::ConstantValue> entries) {
      return mir::ViewOf(
          *unit_, mir::LibraryTypeOf(unit_->types, element),
          std::move(entries));
    };
    mir::LibraryRecordBuilder<Record> record(*unit_);
    record.Set(
        &Record::reads,
        table(support::LibraryDecl::kStaticPrefix, std::move(reads)));
    record.Set(
        &Record::compared_reads,
        table(support::LibraryDecl::kStaticPrefix, {}));
    record.Set(
        &Record::declared_statics,
        table(support::LibraryDecl::kStaticPrefix, {}));
    record.Set(
        &Record::writes,
        table(support::LibraryDecl::kWrittenPart, std::move(writes)));
    record.Set(&Record::calls, table(support::LibraryDecl::kCallSite, {}));
    record.Set(&Record::observe, mir::NullConstant());
    record.Set(&Record::unreportable, mir::NullConstant());
    record.Set(&Record::trampoline, mir::NullConstant());
    record.Set(&Record::only_accesses_storage, mir::NumberConstant(1));
    return std::move(record).Intern();
  }

  // The one process, which starts as an `always_comb` does where any of them is
  // one. What the result of each rests on, and why where nothing says, is asked
  // of each, so what the one states of it is the first's.
  [[nodiscard]] auto InternProcess() -> mir::ConstantId {
    using Record = abi::ProcessDefinition;
    const bool triggered =
        std::ranges::any_of(group_->members, [&](std::size_t member) {
          return RegistrationReader::IsAnImplicitListKind(ProcessOf(member));
        });
    const mir::ConstantValue& first = ProcessOf(group_->members.front());
    mir::LibraryRecordBuilder<Record> record(*unit_);
    record.Set(
        &Record::kind,
        mir::NumberConstant(
            static_cast<std::int64_t>(
                triggered ? support::StartKind::kTriggeredProcedure
                          : support::StartKind::kContinuousDriver)));
    record.Set(&Record::has_activation, mir::NumberConstant(0));
    record.Set(&Record::summary, mir::AddressOf(*unit_, summary_));
    record.Set(&Record::demanded, mir::NullConstant());
    record.Set(
        &Record::waits_on_every_input,
        MemberOf(first, &Record::waits_on_every_input));
    record.Set(&Record::written_at, MemberOf(first, &Record::written_at));
    record.Set(&Record::description, MemberOf(first, &Record::description));
    record.Set(&Record::activation_offset, mir::NumberConstant(0));
    return std::move(record).Intern();
  }

  // How `member` runs by itself, and which reads of the one each of its reads
  // stands for.
  [[nodiscard]] auto JoinedOf(std::size_t member) const -> mir::ConstantValue {
    const mir::ConstantValue& accesses = ConstantAt(
        *unit_, MemberOf(ProcessOf(member), &abi::ProcessDefinition::summary));
    std::vector<mir::ConstantValue> reads;
    for (const mir::ConstantValue& part :
         EntriesOf(*unit_, MemberOf(accesses, &abi::AccessSummary::reads))) {
      const auto waited =
          waited_at_.find(registered_->parts.Find(part).value());
      const support::ReadSet of_the_one =
          waited != waited_at_.end() ? support::ReadSet::Of(waited->second)
                                     : support::ReadSet::None();
      reads.push_back(mir::NumberConstant(of_the_one.AsNumber()));
    }
    using Record = abi::JoinedProcess;
    mir::LibraryRecordBuilder<Record> record(*unit_);
    record.Set(&Record::alone, mir::AddressOf(*unit_, DefinitionOf(member)));
    record.Set(
        &Record::reads_of_the_one,
        mir::ViewOf(*unit_, unit_->builtins.machine_int64, std::move(reads)));
    return std::move(record).Build();
  }

  // `for each: pass_i(object);`
  [[nodiscard]] auto PassCode() const -> mir::CallableCode {
    mir::CallableCode code = mir::CallableCode::Defined(
        unit_->callables.Get(PassOf(group_->members.front())).code.span);
    const mir::TypeId erased =
        mir::ErasedPointer(unit_->types, support::Mutability::kMutable);
    const mir::LocalId object = code.AddLocal(erased);
    code.params = {object};
    code.result_type = unit_->builtins.void_type;
    mir::Builder block(code.Body(), code.span);
    for (const std::size_t member : group_->members) {
      const mir::ExprId on = block.ReadLocal(object, erased);
      block.AppendStmt(
          mir::ExprStmt{
              .expr = block.Add(
                  mir::MakeCallExpr(
                      mir::Direct{
                          .target =
                              mir::CallableTarget{.callable = PassOf(member)}},
                      {on}, code.result_type))});
    }
    return code;
  }

  mir::CompilationUnit* unit_;
  mir::ClassId owner_;
  const Registered* registered_;
  const ProcessGroup* group_;
  mir::ConstantId summary_;
  // Which of its reads, in the order its record states them, each part it
  // waits for is.
  std::unordered_map<PartId, std::size_t> waited_at_;
};

// What becomes of the registrations of one body, by the call each is: the
// first of the processes running as one registers the one, and each other only
// takes the seed it would have been created with, so a process created after
// it is seeded as it would be (LRM 18.14.1).
struct Rewritten {
  std::unordered_map<mir::ExprId, mir::ConstantId> registers;
  std::set<mir::ExprId> registers_nothing;
};

auto RewriteRegistrations(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    const Rewritten& rewritten) -> mir::CallableCode {
  const RebuildRules rules{
      .expr = [&](BlockRebuild& rebuild,
                  mir::ExprId id) -> std::optional<mir::Expr> {
        if (&rebuild.From() != &*code.body) return std::nullopt;
        const auto one = rewritten.registers.find(id);
        const bool nothing = rewritten.registers_nothing.contains(id);
        if (one == rewritten.registers.end() && !nothing) return std::nullopt;
        const mir::Expr& expr = rebuild.From().exprs.Get(id);
        const std::vector<mir::ExprId>& handed =
            std::get<mir::CallExpr>(expr.data).arguments;
        if (nothing) {
          return mir::MakeCallExpr(
              mir::Direct{
                  .target = support::BuiltinFn::kSeedUnregisteredProcess},
              {rebuild.Expr(handed.at(kInstanceAt))}, expr.type);
        }
        std::vector<mir::ExprId> operands;
        for (std::size_t at = 0; at < kDefinitionAt; ++at) {
          operands.push_back(rebuild.Expr(handed.at(at)));
        }
        operands.push_back(
            mir::BuildConstantAddress(unit, one->second, rebuild));
        return mir::MakeCallExpr(
            mir::Direct{.target = support::BuiltinFn::kRegisterReaction},
            std::move(operands), expr.type);
      }};
  return RebuildCode(unit.types, code, rules);
}

}  // namespace

auto MergeProcesses(mir::CompilationUnit unit) -> mir::CompilationUnit {
  std::unordered_map<mir::CallableId, Rewritten> rewritten;
  for (const mir::ClassId owner : unit.classes.Ids()) {
    // Only a class no other unit can name has had its processes split.
    if (mir::LinkageOf(unit, owner) != support::Linkage::kInternal) continue;
    const std::vector<mir::CallableId> declared =
        unit.CallablesOf(owner).callables;
    for (const mir::CallableId callable : declared) {
      const mir::CallableCode& code = unit.callables.Get(callable).code;
      if (!code.body.has_value()) continue;
      const std::vector<Registered> objects = RegisteredBy(unit, *code.body);
      for (const Registered& registered : objects) {
        std::vector<ProcessAccesses> accesses;
        accesses.reserve(registered.processes.size());
        for (const Registration& process : registered.processes) {
          accesses.push_back(process.accesses);
        }
        for (const ProcessGroup& group : GroupsRestingOnTheSame(accesses)) {
          const mir::ConstantId one =
              MergedProcess(unit, owner, registered, group).Intern();
          const std::size_t first = *std::ranges::min_element(group.members);
          for (const std::size_t member : group.members) {
            const mir::ExprId call = registered.processes.at(member).call;
            if (member == first) {
              rewritten[callable].registers.emplace(call, one);
            } else {
              rewritten[callable].registers_nothing.insert(call);
            }
          }
        }
      }
    }
  }
  if (rewritten.empty()) return unit;
  return mir::RewriteEachCode(
      std::move(unit),
      [&](const mir::CompilationUnit& unit, const mir::CodeSource& at,
          const mir::CallableCode& code) -> std::optional<mir::CallableCode> {
        const auto* method = std::get_if<mir::CallableTarget>(&at);
        if (method == nullptr) return std::nullopt;
        const auto found = rewritten.find(method->callable);
        if (found == rewritten.end()) return std::nullopt;
        return RewriteRegistrations(unit, code, found->second);
      });
}

}  // namespace lyra::mir_transform
