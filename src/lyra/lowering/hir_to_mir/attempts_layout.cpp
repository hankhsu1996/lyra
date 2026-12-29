#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <initializer_list>
#include <iterator>
#include <limits>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/assertion_clock.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/reads_storage_only.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/attempts_values.hpp"
#include "lyra/lowering/hir_to_mir/kept_regions.hpp"
#include "lyra/lowering/hir_to_mir/property_condition.hpp"
#include "lyra/lowering/hir_to_mir/property_locals.hpp"
#include "lyra/lowering/hir_to_mir/property_recursion.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"
#include "lyra/lowering/hir_to_mir/sequence_matches.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/evaluation_words.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

auto IsStrong(hir::Strength strength) -> bool {
  switch (strength) {
    case hir::Strength::kWeak:
      return false;
    case hir::Strength::kStrong:
      return true;
  }
  throw InternalError("LayOutAttempts: unknown strength");
}

// The window `ticks` ticks shorter at both ends, neither below none.
auto Shorter(hir::TickRange range, std::uint32_t ticks) -> hir::TickRange {
  const auto fewer = [ticks](std::uint32_t bound) {
    return bound > ticks ? bound - ticks : 0;
  };
  return hir::TickRange{
      .min = fewer(range.min),
      .max = range.max.has_value() ? std::optional(fewer(*range.max))
                                   : std::nullopt};
}

auto Reaches(const hir::TickRange& range, std::uint32_t ticks) -> bool {
  return !range.max.has_value() || *range.max >= ticks;
}

// What is left of a window for something that takes one tick at least.
auto FromOne(const hir::TickRange& range) -> hir::TickRange {
  return hir::TickRange{
      .min = std::max(range.min, std::uint32_t{1}), .max = range.max};
}

constexpr hir::TickRange kNoTicks{.min = 0, .max = 0};
constexpr hir::TickRange kNextTick{.min = 1, .max = 1};

// What a sequence matches: how its matches ending at a tick are found, absent
// where it has none, and whether it matches empty.
struct Matches {
  std::optional<LaidSequenceId> at_ticks;
  bool empty = false;
};

// What an attempt can come to.
struct Outcomes {
  bool holds = false;
  bool fails = false;
};

auto AnyOf(const Outcomes& lhs, const Outcomes& rhs) -> Outcomes {
  return Outcomes{
      .holds = lhs.holds || rhs.holds, .fails = lhs.fails || rhs.fails};
}

// What an attempt comes to by something that only begins others, which waits
// for what has to come before the run ends where it is `strong`.
auto OfBegun(bool strong) -> Outcomes {
  return Outcomes{.holds = true, .fails = strong};
}

// Where the source gives local variables values: as the instance `path` ends at
// is entered, or at the end of a match of the sequence it ends at. The
// instances around it come before, since each entry of a declaration is one of
// its own. A repetition whose iterations a value counts gives that one its
// values.
using ExprPath =
    std::vector<std::variant<hir::PropertyExprId, hir::SequenceExprId>>;
enum class SetWhen : std::uint8_t {
  kEntered,
  kMatched,
};
struct SettingSite {
  ExprPath path;
  SetWhen when = SetWhen::kMatched;

  auto operator<=>(const SettingSite&) const = default;
};

// Lays a property out. What follows one of `apart`, settings the source has, is
// evaluated apart from what came before it, with the values set there its own.
class LayoutBuilder {
 public:
  LayoutBuilder(
      const hir::CompilationUnit& unit, const hir::ProceduralBody& body,
      std::set<SettingSite> apart, bool waits_for_steps,
      const std::optional<ProceduralInstances>& instances)
      : unit_(&unit),
        body_(&body),
        apart_(std::move(apart)),
        uses_(
            body, locals_,
            instances.has_value() ? std::span(instances->saved)
                                  : std::span<const SavedOperand>()),
        instances_(&instances),
        waits_for_steps_(waits_for_steps) {
  }

  void Lay(const hir::PropertySpec& spec, std::uint64_t acting) {
    NumberClocks(spec.body);
    scope_.clock = kInForce;
    // An attempt begins at a tick of the clock its property does, which need
    // not be the one in force around it (LRM 16.16.1).
    const hir::AssertionClockId begins_at = layout_.clocks.front();
    if (layout_.clocks.size() == 1 && !waits_for_steps_) {
      always_ticks_ = begins_at;
    }
    layout_.evaluates_between_ticks =
        spec.disable.has_value() &&
        !hir::ReadsStorageOnly(
            *unit_, body_->code.exprs, spec.disable->condition);
    AddPropertyTable();
    if (instances_->has_value()) LayInstances(**instances_, spec);
    const auto asking = [&](Question question) {
      return ComingAt(begins_at, [&] { return Property(question, spec.body); });
    };
    LayPlace(kAttemptsTable, AddPlace(kAttemptsTable), [&] {
      return asking(Question::kHolds);
    });
    if ((acting & support::kAssertionPasses) != 0 &&
        OutcomesOf(layout_.PropertyOf(kAttemptsTable)).holds &&
        !IsNonvacuous(spec.body, false)) {
      matches_call_ = false;
      const LaidPropertyId vacuous = In(kAttemptsTable, kAttemptsPlace, [&] {
        return asking(Question::kIsVacuous);
      });
      layout_.vacuity =
          AttemptVacuity{.vacuous = vacuous, .nonvacuous = Word()};
    }
    PassValues();
    NameCounts();
  }
  // The settings to evaluate what follows of apart too, for each value to have
  // one place at a time that something still reads it from.
  [[nodiscard]] auto SettingsToTakeApart() -> std::set<SettingSite> {
    if (!only_apart_.empty()) return only_apart_;
    std::set<SettingSite> sites;
    for (const ValueDefId set : ResolveUses(layout_)) {
      sites.insert(site_of_.at(set));
    }
    return sites;
  }
  // Whether something laid out waits for the next step, whichever clock ticks
  // there, which one built as though nothing did has to be built again for.
  [[nodiscard]] auto WaitsForSteps() const -> bool {
    return waits_for_steps_;
  }
  [[nodiscard]] auto Finish(std::uint64_t acting) -> AttemptsLayout {
    layout_.steps_without_tick =
        !always_ticks_.has_value() || layout_.aborts_between_ticks;
    const LaidTable& attempts = layout_.tables[kAttemptsTable.value];
    layout_.answered_as_begun =
        !layout_.steps_without_tick && !layout_.matured.has_value() &&
        attempts.inner.empty() && layout_.values.empty() &&
        std::ranges::all_of(
            layout_.AnsweredFrom(kAttemptsTable, kAttemptsPlace),
            [this](LaidPropertyId id) { return AnswersAtOnce(id); });
    KeepWhatIsReported(acting);
    std::ranges::stable_partition(
        layout_.tables[kAttemptsTable.value].inner, [this](LaidTableId id) {
          return !std::holds_alternative<RunsList>(
              layout_.tables[id.value].evaluates);
        });
    FindRegions(layout_);
    return std::move(layout_);
  }

 private:
  // What the instances of an assertion in a procedure have before any of the
  // property is evaluated, and what is read of them outside it.
  void LayInstances(
      const ProceduralInstances& instances, const hir::PropertySpec& spec) {
    const auto count = static_cast<std::uint32_t>(instances.saved.size());
    for (const SavedOperandId id : base::IdRange<SavedOperandId>{count}) {
      saved_.push_back(Bind(id));
    }
    layout_.matured =
        MaturedInstances{.waiting = Word(), .saved = instances.saved};
    const auto of_action = [&](std::optional<hir::StmtId> action) {
      return action.has_value() ? ReadsOf(uses_.Of(*action))
                                : std::vector<ValueUseId>{};
    };
    if (spec.disable.has_value()) {
      layout_.read_by_disable = Condition(spec.disable->condition).reads;
    }
    layout_.read_by_pass = of_action(instances.pass);
    layout_.read_by_fail = of_action(instances.fail);
    for (const auto& reads :
         {layout_.read_by_disable, layout_.read_by_pass,
          layout_.read_by_fail}) {
      std::ranges::copy(
          reads, std::back_inserter(
                     layout_.tables[kAttemptsTable.value].read_throughout));
    }
  }

  [[nodiscard]] auto Trees() const -> hir::PropertyTrees {
    return *body_->Trees().properties;
  }
  // The clock in force where the property begins.
  static constexpr hir::AssertionClockId kInForce{0};
  void NumberClocks(hir::PropertyExprId body) {
    const std::set<hir::AssertionClockId> leading =
        hir::LeadingClocks(Trees(), body, kInForce);
    layout_.clocks.assign(leading.begin(), leading.end());
    std::ranges::copy_if(
        hir::ClocksRead(Trees(), body, kInForce),
        std::back_inserter(layout_.clocks),
        [&](hir::AssertionClockId clock) { return !leading.contains(clock); });
  }
  // The one clock the sequence `id` reads at, absent where there are several.
  [[nodiscard]] auto OnlyClockOf(hir::SequenceExprId id) const
      -> std::optional<hir::AssertionClockId> {
    const std::set<hir::AssertionClockId> read =
        hir::ClocksRead(Trees(), id, scope_.clock);
    if (read.empty()) return scope_.clock;
    return read.size() == 1 ? std::optional(*read.begin()) : std::nullopt;
  }
  // Whether the property `id` reads at no clock but the one in force.
  [[nodiscard]] auto ReadsOnlyInForce(hir::PropertyExprId id) const -> bool {
    return std::ranges::all_of(
        hir::ClocksRead(Trees(), id, scope_.clock),
        [&](hir::AssertionClockId clock) { return clock == scope_.clock; });
  }

  // One entry's own local variable, or one repetition's count, which has a
  // value for each place something reads it from.
  struct BindingIdTag {};
  using BindingId = base::Id<BindingIdTag>;
  struct Binding {
    ValueSource source;
    LaidTableId table;
  };
  // An instance whose variables are set where a part of its body begins. Parts
  // that begin at several clocks each set them for itself (LRM 16.13.7).
  struct ToEnter {
    hir::PropertyInstantiationId instantiation;
    std::vector<hir::LocalArgument> arguments;
    SettingSite site;
  };
  // What a name in the property being laid out means where it stands.
  struct Scope {
    std::map<hir::ProceduralVarId, BindingId> value_of;
    ExprPath path;
    std::optional<LaidRepetitionId> repetition;
    // The clock in force, which flows into every part up to where another is
    // written (LRM 16.13.3).
    hir::AssertionClockId clock;
    std::vector<ToEnter> to_enter;
  };

  // What a thread that begins an evaluation gives it: what it runs, the values
  // that takes, and those it sets.
  struct Arguments {
    std::vector<LaidRun> runs;
    std::vector<ValueUseId> reads;
    std::set<BindingId> given;
    // What the evaluation has under a binding of its own, and which of the
    // thread's that is the value of.
    std::map<BindingId, BindingId> taken_as;
  };
  // Where an evaluation is that begins another, and what it sets for that one.
  struct BegunFrom {
    LaidTableId table;
    LaidPlaceId place;
    std::set<BindingId> given;
    std::map<BindingId, BindingId> taken_as;
  };
  // What an evaluation begun for a match of each of two sequences has of the
  // one ending at `ends`: the values that one sets.
  struct FromMatches {
    BeginsId begins;
    std::vector<MatchEndId> ends;
    std::set<BindingId> sets;
  };

  // What follows a point of a sequence, laid out where it is come to or once as
  // a place evaluations begin from.
  struct ContinuationIdTag {};
  using ContinuationId = base::Id<ContinuationIdTag>;
  using LaysOutContinuation =
      std::function<LaidPropertyId(ContinuationId self)>;
  using AddsArguments = std::function<void(Arguments&)>;
  // Goes on at `to` with what `add` gives it.
  struct Onward {
    ContinuationId to;
    AddsArguments add;
  };
  struct Continuation {
    std::variant<LaysOutContinuation, Onward> does;
    // Whether an evaluation can come to it at several ticks and be told as one:
    // it answers where it begins, or fails where any beginning of it does.
    bool joins = false;
    // Whether it enters again a property being laid out, so that its
    // evaluations are in the table of that one's.
    bool enters_again = false;
    Scope scope;
    std::optional<LaidPlaceId> place;
  };
  // A property still to be laid out: what `rest` lays out, or, where `denied`,
  // what holds where that fails.
  struct Part {
    ContinuationId rest;
    bool denied = false;
  };
  // What is laid out of a property of the source: what it comes to, or whether
  // an attempt of it is vacuous so far.
  enum class Question : std::uint8_t {
    kHolds,
    kIsVacuous,
  };
  // What an entry goes on at that is still to be made, and the values of the
  // variables around it there.
  struct BodyOfEntry {
    ContinuationId rest;
    std::map<hir::ProceduralVarId, BindingId> around;
  };
  // Properties that enter one another again, whose evaluations are in one
  // table, and the continuation each entry of one goes on at, by what is asked
  // of it and the clock flowing into it.
  struct Recursion {
    std::set<hir::PropertyInstantiationId> entered;
    std::map<
        std::tuple<
            Question, hir::PropertyInstantiationId, hir::AssertionClockId>,
        ContinuationId>
        bodies;
    // The same for each instance whose body's parts enter it for themselves,
    // with arguments of its own.
    std::map<
        std::tuple<Question, hir::PropertyExprId, hir::AssertionClockId>,
        BodyOfEntry>
        bodies_of_entries;
  };

  static auto WordOf(LaidTable& table) -> KeptWordId {
    return KeptWordId{table.words++};
  }
  auto Word() -> KeptWordId {
    return WordOf(layout_.tables[table_.value]);
  }
  auto Queue() -> WaitQueueId {
    return WaitQueueId{layout_.tables[table_.value].queues++};
  }
  auto AddTable(Evaluates evaluates) -> LaidTableId {
    const LaidTableId id{static_cast<std::uint32_t>(layout_.tables.size())};
    layout_.tables.push_back(
        LaidTable{
            .evaluates = std::move(evaluates),
            .words = support::kFixedEvaluationWords,
            .queues = 0,
            .inner = {},
            .lists = {},
            .aborts = {},
            .read_throughout = {},
            .waiting = {}});
    return id;
  }
  auto AddPropertyTable() -> LaidTableId {
    return AddTable(
        EvaluatesProperty{.places = {}, .needs = false, .told = {}});
  }
  // Puts `inner` inside the table being laid out. What leads to it is laid by
  // then, so that all a part keeps stays in one run.
  void PutInside(LaidTableId inner) {
    const KeptWordId waiting = Word();
    layout_.tables[inner.value].waiting = waiting;
    layout_.tables[table_.value].inner.push_back(inner);
  }
  // What `lay` lays out of what an evaluation of `table` does that began from
  // `place`, which it comes to once.
  template <typename Lay>
  auto In(LaidTableId table, LaidPlaceId place, const Lay& lay)
      -> decltype(lay()) {
    const LaidTableId table_around = std::exchange(table_, table);
    const LaidPlaceId place_around = std::exchange(place_, place);
    auto laid = ComingAt(always_ticks_, [&] {
      const bool once_around = std::exchange(begins_once_, true);
      auto inside = lay();
      begins_once_ = once_around;
      return inside;
    });
    table_ = table_around;
    place_ = place_around;
    return laid;
  }
  // What `lay` lays out for those that come to it at a step where `clock` is
  // known to tick, absent where none is.
  template <typename Lay>
  auto ComingAt(std::optional<hir::AssertionClockId> clock, const Lay& lay)
      -> decltype(lay()) {
    const auto around = std::exchange(ticks_here_, clock);
    auto laid = lay();
    ticks_here_ = around;
    return laid;
  }
  // The same under the clock `clock`.
  template <typename Lay>
  auto Under(hir::AssertionClockId clock, const Lay& lay) {
    Scope inside = scope_;
    inside.clock = clock;
    return InScope(inside, lay);
  }
  // Another place of `table`, still to be laid out, which what is laid out
  // there can go on from too.
  auto AddPlace(LaidTableId table) -> LaidPlaceId {
    std::vector<EvaluatedFrom>& places = PlacesOf(table);
    const LaidPlaceId id{static_cast<std::uint32_t>(places.size())};
    places.push_back(
        EvaluatedFrom{
            .place = LaidPlace{.begins = kBeginsWord, .parameters = {}},
            .property = LaidPropertyId{0},
            .repetition = {},
            .done = {}});
    return id;
  }
  // Lays out by `lay` what an evaluation that began from `place` does.
  template <typename Lay>
  void LayPlace(LaidTableId table, LaidPlaceId place, const Lay& lay) {
    const LaidPropertyId property = In(table, place, lay);
    PlacesOf(table)[place.value].property = property;
  }
  auto EvaluatedIn(LaidTableId table) -> EvaluatesProperty& {
    return std::get<EvaluatesProperty>(layout_.tables[table.value].evaluates);
  }
  auto PlacesOf(LaidTableId table) -> std::vector<EvaluatedFrom>& {
    return EvaluatedIn(table).places;
  }

  // What leads to continuations, and the table those are evaluated in.
  struct ContinuationsApart {
    LaidPropertyId leads;
    LaidTableId table;
  };
  // What `lay` lays out as a property whose continuations are evaluated in a
  // table of their own. Where `strong`, it fails as the run ends while more
  // could be begun.
  template <typename Lay>
  auto LayContinuationsApart(bool strong, const Lay& lay)
      -> ContinuationsApart {
    const LaidTableId table = AddPropertyTable();
    const LaidTableId table_around = std::exchange(continuations_in_, table);
    const bool strong_around = std::exchange(strong_, strong);
    const LaidPropertyId leads = lay();
    continuations_in_ = table_around;
    strong_ = strong_around;
    PutInside(table);
    if (PlacesOf(table).size() > 1) {
      for (EvaluatedFrom& from : PlacesOf(table)) {
        from.place.begins = WordOf(layout_.tables[table.value]);
      }
    }
    return ContinuationsApart{.leads = leads, .table = table};
  }
  // The same, holding where what it began there does.
  template <typename Lay>
  auto WithContinuationsApart(bool strong, const Lay& lay) -> LaidPropertyId {
    const ContinuationsApart laid = LayContinuationsApart(strong, lay);
    return Add(
        BothHold{
            .lhs = laid.leads, .rhs = Add(Evaluated{.table = laid.table})});
  }
  // What `lay` lays out where `entered` enter one another again, with a table
  // of their own.
  template <typename Lay>
  auto WithRecursion(
      std::set<hir::PropertyInstantiationId> entered, const Lay& lay)
      -> LaidPropertyId {
    Recursion around = std::exchange(
        recursion_, Recursion{
                        .entered = std::move(entered),
                        .bodies = {},
                        .bodies_of_entries = {}});
    const LaidPropertyId laid = WithContinuationsApart(false, [&] {
      EvaluatedIn(continuations_in_).needs = true;
      return lay();
    });
    recursion_ = std::move(around);
    return laid;
  }

  auto AddBegins(
      LaidTableId table, LaidPlaceId place, Arguments arguments,
      std::optional<NeededOutcome> needs) -> BeginsId {
    if (table == table_) EvaluatedIn(table).begins_its_own = true;
    const BeginsId id{static_cast<std::uint32_t>(layout_.begins.size())};
    layout_.begins.push_back(
        BeginsEvaluation{
            .table = table,
            .place = place,
            .runs = std::move(arguments.runs),
            .reads = std::move(arguments.reads),
            .needs = needs});
    begun_from_.push_back(
        BegunFrom{
            .table = table_,
            .place = place_,
            .given = std::move(arguments.given),
            .taken_as = std::move(arguments.taken_as)});
    return id;
  }

  auto AddContinuation(Continuation rest) -> ContinuationId {
    const ContinuationId id{static_cast<std::uint32_t>(continuations_.size())};
    continuations_.push_back(std::move(rest));
    return id;
  }
  auto ContinuationOf(bool joins, LaysOutContinuation lay) -> ContinuationId {
    return AddContinuation(
        Continuation{
            .does = std::move(lay),
            .joins = joins,
            .enters_again = false,
            .scope = scope_,
            .place = {}});
  }
  // One made of sequences, up to where it goes on at others.
  auto ContinuationOf(LaysOutContinuation lay) -> ContinuationId {
    return ContinuationOf(true, std::move(lay));
  }
  auto GoingOnAt(ContinuationId to, AddsArguments add) -> ContinuationId {
    return AddContinuation(
        Continuation{
            .does = Onward{.to = to, .add = std::move(add)},
            .joins = true,
            .enters_again = false,
            .scope = scope_,
            .place = {}});
  }
  // `rest`, laid out once for all that come to it.
  auto Joined(ContinuationId rest) -> ContinuationId {
    return GoingOnAt(rest, [](Arguments&) {});
  }

  // What `lay` lays out, for a part an attempt begins once where what it stands
  // in does and `once` says so.
  template <typename Lay>
  auto Beginning(bool once, const Lay& lay) {
    const bool around = begins_once_;
    begins_once_ = around && once;
    auto laid = lay();
    begins_once_ = around;
    return laid;
  }

  template <typename Lay>
  auto InScope(const Scope& scope, const Lay& lay) {
    const Scope around = std::exchange(scope_, scope);
    auto laid = lay();
    scope_ = around;
    return laid;
  }

  // `rest` begun as another evaluation, where one comes to it. What that is to
  // come to is stated where evaluations of the table need one another.
  auto BeginContinuation(
      ContinuationId id, Arguments arguments, const NeededOutcome& needs = {})
      -> LaidPropertyId {
    return Add(Begins{.begins = BeginsAt(id, std::move(arguments), needs)});
  }
  auto BeginsAt(
      ContinuationId id, Arguments arguments, const NeededOutcome& needs = {})
      -> BeginsId {
    ContinuationId at = id;
    while (const auto* onward =
               std::get_if<Onward>(&continuations_[at.value].does)) {
      const AddsArguments add = onward->add;
      at = onward->to;
      InScope(continuations_[id.value].scope, [&] {
        add(arguments);
        return true;
      });
      id = at;
    }
    const LaidPlaceId place = LayPlaceOf(at);
    const bool is_needed =
        table_ == continuations_in_ && EvaluatedIn(table_).needs;
    return AddBegins(
        continuations_in_, place, std::move(arguments),
        is_needed ? std::optional(needs) : std::nullopt);
  }
  // The place of a continuation that begins others only within what it lays
  // out.
  auto LayPlaceOf(ContinuationId id) -> LaidPlaceId {
    if (continuations_[id.value].place.has_value())
      return *continuations_[id.value].place;
    const LaidPlaceId place = AddPlace(continuations_in_);
    continuations_[id.value].place = place;
    PlacesOf(continuations_in_)[place.value].repetition =
        continuations_[id.value].scope.repetition;
    LayPlace(continuations_in_, place, [&] { return LayHere(id); });
    return place;
  }
  auto LayHere(ContinuationId id) -> LaidPropertyId {
    const Scope scope = continuations_[id.value].scope;
    const LaysOutContinuation lay =
        std::get<LaysOutContinuation>(continuations_[id.value].does);
    return InScope(scope, [&] { return lay(id); });
  }
  // `rest` where an evaluation comes to it: as part of what that evaluates,
  // unless it can come there again before this is answered.
  auto ComeTo(ContinuationId id) -> LaidPropertyId {
    const Continuation& rest = continuations_[id.value];
    const bool here = std::holds_alternative<LaysOutContinuation>(rest.does) &&
                      (rest.joins || begins_once_);
    return here ? LayHere(id) : BeginContinuation(id, {});
  }
  // `sequence` at the ticks of `clock`, come to here.
  auto Clocked(LaidSequenceId sequence, hir::AssertionClockId clock)
      -> ClockedSequence {
    const bool ticks = ticks_here_ == clock;
    return ClockedSequence{
        .sequence = sequence,
        .clock = clock,
        .before = ticks ? std::nullopt : std::optional(Word())};
  }
  // `sequence`, which is over at the step it is come to.
  static auto AtThisStep(LaidSequenceId sequence) -> ClockedSequence {
    return ClockedSequence{.sequence = sequence, .clock = {}, .before = {}};
  }
  // `matches |-> consequent`, the consequent being what `lay` lays out.
  template <typename Lay>
  auto LeadsTo(const ClockedSequence& matches, bool strong, const Lay& lay)
      -> LaidPropertyId {
    const LaidPropertyId consequent =
        Beginning(MatchesAtOneTick(layout_, matches.sequence), [&] {
          return ComingAt(
              matches.clock.has_value() ? matches.clock : ticks_here_, lay);
        });
    return Add(
        Implies{
            .antecedent = matches, .consequent = consequent, .strong = strong});
  }
  // `matches |-> rest`.
  auto Leads(const ClockedSequence& matches, ContinuationId rest)
      -> LaidPropertyId {
    return LeadsTo(matches, strong_, [&] { return ComeTo(rest); });
  }
  auto Leads(LaidSequenceId matches, ContinuationId rest) -> LaidPropertyId {
    return Leads(Clocked(matches, scope_.clock), rest);
  }
  // What `lay` lays out of something that reads where it begins, or counts from
  // there: from the first tick of `clock` on. Where that never comes the whole
  // fails if `strong`.
  template <typename Lay>
  auto FromTick(hir::AssertionClockId clock, bool strong, const Lay& lay)
      -> LaidPropertyId {
    if (ticks_here_ == clock) return lay();
    return LeadsTo(Clocked(Ticks(kNoTicks), clock), strong, lay);
  }
  // `rest`, come to at the step after the one this is.
  auto NextStep(ContinuationId rest) -> ContinuationId {
    waits_for_steps_ = true;
    const ContinuationId id = ContinuationOf(
        continuations_[rest.value].joins, [this, rest](ContinuationId) {
          const KeptWordId due = Word();
          const LaidPropertyId operand =
              ComingAt(std::nullopt, [&] { return ComeTo(rest); });
          return Add(
              AtNextStep{.operand = operand, .due = due, .strong = strong_});
        });
    continuations_[id.value].enters_again =
        continuations_[rest.value].enters_again;
    return id;
  }
  // `##range 1 |-> rest`.
  auto LeadsAfter(const hir::TickRange& range, ContinuationId rest)
      -> LaidPropertyId {
    if (range == kNoTicks) return ComeTo(rest);
    return Leads(Ticks(range), rest);
  }
  // Every one of `parts` holds, as with none it does.
  auto AllOf(const std::vector<LaidPropertyId>& parts) -> LaidPropertyId {
    if (parts.empty()) return Add(Selects{});
    LaidPropertyId all = parts.front();
    for (const LaidPropertyId part : parts | std::views::drop(1)) {
      all = Add(BothHold{.lhs = all, .rhs = part});
    }
    return all;
  }
  auto Add(LaidSequence sequence) -> LaidSequenceId {
    return layout_.sequences.Add(std::move(sequence));
  }
  auto Add(LaidProperty property) -> LaidPropertyId {
    return layout_.properties.Add(std::move(property));
  }

  // The sequence `lay` lays out, whose matches are told by the tick each began
  // at. Where an attempt begins it at several, it is one a table evaluates,
  // unless its matches end where they begin, as `at_once` says.
  template <typename Lay>
  auto FromEachBeginning(bool at_once, const Lay& lay)
      -> std::optional<LaidSequenceId> {
    if (begins_once_ || at_once) return lay();
    const LaidPlace place{.begins = kBeginsWord, .parameters = {}};
    const LaidTableId table = AddTable(
        EvaluatesSequence{
            .clock = scope_.clock,
            .place = place,
            .root = LaidSequenceId{0},
            .matched = kBeginsWord,
            .waits = kBeginsWord,
            .ended = kBeginsWord});
    constexpr LaidPlaceId kOnlyPlace{0};
    const EvaluatesSequence evaluates = In(table, kOnlyPlace, [&] {
      const LaidSequenceId root = AtTicks(lay());
      return EvaluatesSequence{
          .clock = scope_.clock,
          .place = place,
          .root = root,
          .matched = Word(),
          .waits = Word(),
          .ended = Word()};
    });
    layout_.tables[table.value].evaluates = evaluates;
    PutInside(table);
    return Add(
        MatchesEvaluated{
            .begins = AddBegins(table, kOnlyPlace, {}, std::nullopt)});
  }

  // A sequence with no match that ends at a tick is a concatenation nothing
  // leads through.
  auto AtTicks(std::optional<LaidSequenceId> matched) -> LaidSequenceId {
    return matched.has_value() ? *matched : Add(Concatenates{});
  }

  // The word an operator on `operands`, laid out already, has who is in
  // progress in them in.
  auto WaitingIn(std::initializer_list<LaidSequenceId> operands)
      -> std::optional<KeptWordId> {
    const bool at_once = std::ranges::all_of(
        operands,
        [this](LaidSequenceId id) { return EndsAtOnce(layout_, id); });
    return at_once ? std::nullopt : std::optional(Word());
  }
  auto HoldingThroughout(LaidCondition condition, LaidSequenceId sequence)
      -> LaidSequenceId {
    return Add(
        MatchesThroughout{
            .condition = std::move(condition),
            .sequence = sequence,
            .waiting = WaitingIn({sequence})});
  }
  // Whoever is in progress in one side alone has no match of the whole to come,
  // so nobody is where either ends at the tick it begins at.
  auto BothMatching(LaidSequenceId lhs, LaidSequenceId rhs) -> LaidSequenceId {
    const bool at_once = EndsAtOnce(layout_, lhs) || EndsAtOnce(layout_, rhs);
    return Add(
        MatchesTogether{
            .lhs = lhs,
            .rhs = rhs,
            .waiting = at_once ? std::nullopt : std::optional(Word())});
  }

  // A wait of `range`, one at least.
  auto WaitOf(const hir::TickRange& range) -> Wait {
    if (range.min == 1 && !range.max.has_value()) {
      return WaitFromNext{.word = Word()};
    }
    if (range.min == 1 && range.max == 1) return WaitForNext{.word = Word()};
    if (!range.max.has_value()) {
      return WaitFrom{.queue = Queue(), .released = Word(), .least = range.min};
    }
    return WaitWindow{.queue = Queue(), .least = range.min, .most = *range.max};
  }

  auto WayOf(bool from_start, const hir::TickRange& range) -> Way {
    Way way{.from_start = from_start, .at_once = range.min == 0, .wait = {}};
    if (Reaches(range, 1)) way.wait = WaitOf(FromOne(range));
    return way;
  }

  // The ticks `range` after the one it begins at: `##[m:n] 1`.
  auto Ticks(const hir::TickRange& range) -> LaidSequenceId {
    return Add(
        Concatenates{
            .head = std::nullopt,
            .to_tail = {},
            .tail = std::nullopt,
            .to_end = {WayOf(true, range)}});
  }

  auto Bind(ValueSource source) -> BindingId {
    const BindingId id{static_cast<std::uint32_t>(bindings_.size())};
    bindings_.push_back(Binding{.source = source, .table = table_});
    layout_.variables.insert(source);
    return id;
  }
  // `var` is another one of its own, until the instance declaring it is laid
  // out.
  void Declare(hir::ProceduralVarId var) {
    locals_.insert(var);
    scope_.value_of.insert_or_assign(var, Bind(var));
  }
  [[nodiscard]] auto IsSaved(BindingId binding) const -> bool {
    return std::holds_alternative<SavedOperandId>(
        bindings_[binding.value].source);
  }
  // The value `binding` has for the evaluations of `table` begun from `place`.
  // One saved is read of an evaluation wherever it began from.
  auto ValueIn(LaidTableId table, LaidPlaceId place, BindingId binding)
      -> KeptValueId {
    constexpr LaidPlaceId kAnyPlace{0};
    const KeptValueId next{static_cast<std::uint32_t>(layout_.values.size())};
    const auto [kept, added] = value_in_.emplace(
        std::tuple{table, IsSaved(binding) ? kAnyPlace : place, binding}, next);
    if (added) {
      layout_.values.push_back(
          KeptValue{
              .source = bindings_[binding.value].source,
              .table = table,
              .kept_as_before = false,
              .live_in = {},
              .live_in_queues = {}});
      binding_of_.push_back(binding);
    }
    return kept->second;
  }
  auto AddRead(KeptValueId value) -> ValueUseId {
    const ValueUseId id{static_cast<std::uint32_t>(layout_.reads.size())};
    layout_.reads.push_back(ValueUse{.value = value, .as_before = false});
    return id;
  }
  auto AddSet(KeptValueId value, bool first) -> ValueDefId {
    const ValueDefId id{static_cast<std::uint32_t>(layout_.sets.size())};
    layout_.sets.push_back(ValueDef{.value = value, .first = first});
    return id;
  }
  auto Reads(BindingId binding) -> ValueUseId {
    return AddRead(ValueIn(table_, place_, binding));
  }
  [[nodiscard]] auto BindingsOf(const AttemptReads& reads) const
      -> std::set<BindingId> {
    std::set<BindingId> bindings;
    for (const hir::ProceduralVarId var : reads.locals) {
      bindings.insert(scope_.value_of.at(var));
    }
    for (const SavedOperandId saved : reads.saved) {
      bindings.insert(saved_[saved.value]);
    }
    return bindings;
  }
  auto ReadsOf(const AttemptReads& read) -> std::vector<ValueUseId> {
    std::vector<ValueUseId> reads;
    for (const BindingId binding : BindingsOf(read)) {
      reads.push_back(Reads(binding));
    }
    return reads;
  }

  // Has every evaluation be given the values it reads that are older than it.
  // Giving one takes it from the evaluation that begins it, which may then be
  // reading one older than itself.
  void PassValues() {
    bool passed = true;
    while (passed) {
      passed = false;
      for (const auto& [from, live] : ComputeLiveness(layout_)) {
        const auto& [table, place] = from;
        std::vector<ValueDefId>& parameters =
            layout_.PlaceOf(table, place).parameters;
        for (const KeptValueId value : live) {
          // An attempt begins with what it saved and nothing else.
          if (table == kAttemptsTable && !IsSaved(binding_of_[value.value])) {
            continue;
          }
          const bool given =
              std::ranges::any_of(parameters, [&](ValueDefId set) {
                return layout_.sets[set.value].value == value;
              });
          if (given) continue;
          parameters.push_back(AddSet(value, true));
          passed = true;
        }
      }
      const auto begins = static_cast<std::uint32_t>(layout_.begins.size());
      for (const BeginsId id : base::IdRange<BeginsId>{begins}) {
        passed = TakeArguments(id) || passed;
      }
      for (const FromMatches& from : from_matches_) {
        passed = TakeFromMatches(from) || passed;
      }
    }
  }

  // Has each place in the body of a repetition say which of its values are how
  // many are done.
  void NameCounts() {
    for (const auto& [from, value] : value_in_) {
      const auto& [table, place, binding] = from;
      auto* evaluates = std::get_if<EvaluatesProperty>(
          &layout_.tables[table.value].evaluates);
      if (evaluates == nullptr) continue;
      EvaluatedFrom& here = evaluates->places[place.value];
      for (std::optional<LaidRepetitionId> in = here.repetition; in.has_value();
           in = layout_.repetitions[in->value].around) {
        const auto count = counted_by_.find(*in);
        if (count != counted_by_.end() && count->second == binding) {
          here.done.emplace(*in, value);
        }
      }
    }
  }

  // Has the matches of a side have all its place is given that the side sets,
  // and says whether that is any more.
  auto TakeFromMatches(const FromMatches& from) -> bool {
    const BeginsEvaluation& begins = layout_.begins[from.begins.value];
    bool grown = false;
    for (const ValueDefId parameter :
         layout_.PlaceOf(begins.table, begins.place).parameters) {
      const BindingId binding =
          binding_of_[layout_.sets[parameter.value].value.value];
      if (!from.sets.contains(binding)) continue;
      for (const MatchEndId id : from.ends) {
        MatchEnd& end = layout_.ends[id.value];
        const KeptValueId value = ValueIn(end.table, end.place, binding);
        if (IsRead(end.reads, value)) continue;
        end.reads.push_back(AddRead(value));
        grown = true;
      }
    }
    return grown;
  }
  [[nodiscard]] auto IsRead(
      const std::vector<ValueUseId>& reads, KeptValueId value) const -> bool {
    return std::ranges::any_of(reads, [&](ValueUseId read) {
      return layout_.reads[read.value].value == value;
    });
  }

  // Has `id` take all its place is given, and says whether that is any more.
  auto TakeArguments(BeginsId id) -> bool {
    BeginsEvaluation& begins = layout_.begins[id.value];
    const BegunFrom& from = begun_from_[id.value];
    bool grown = false;
    for (const ValueDefId parameter :
         layout_.PlaceOf(begins.table, begins.place).parameters) {
      const BindingId binding =
          binding_of_[layout_.sets[parameter.value].value.value];
      if (from.given.contains(binding)) continue;
      const auto taken = from.taken_as.find(binding);
      const KeptValueId value = ValueIn(
          from.table, from.place,
          taken == from.taken_as.end() ? binding : taken->second);
      if (IsRead(begins.reads, value)) continue;
      begins.reads.push_back(AddRead(value));
      grown = true;
    }
    return grown;
  }
  auto Condition(PropertyCondition test) -> LaidCondition {
    std::vector<ValueUseId> reads = ReadsOf(uses_.Of(test));
    return LaidCondition{.test = std::move(test), .reads = std::move(reads)};
  }
  auto Condition(hir::ExprId condition) -> LaidCondition {
    return Condition(PropertyCondition{BooleanCondition{.expr = condition}});
  }

  [[nodiscard]] auto SiteAt(
      std::variant<hir::PropertyExprId, hir::SequenceExprId> expr,
      SetWhen when) const -> SettingSite {
    SettingSite site{.path = scope_.path, .when = when};
    site.path.push_back(expr);
    return site;
  }
  auto SetsOf(const PropertyLocals& locals, const SettingSite& site)
      -> std::vector<ValueDefId> {
    std::vector<ValueDefId> sets;
    for (const hir::ProceduralVarId var : locals) {
      const BindingId binding = scope_.value_of.at(var);
      // A match in a table of its own says when it ends there, and not with
      // what values.
      const bool is_of_match = std::holds_alternative<EvaluatesSequence>(
          layout_.tables[table_.value].evaluates);
      if (is_of_match && bindings_[binding.value].table != table_) {
        only_apart_.insert(site);
      }
      const ValueDefId set = AddSet(ValueIn(table_, place_, binding), false);
      site_of_.emplace(set, site);
      sets.push_back(set);
    }
    return sets;
  }

  // What match items read and set.
  struct ItemsRun {
    RunsMatchItems run;
    AttemptReads reads;
    PropertyLocals sets;
  };
  // The items `site` has.
  auto RunOf(std::vector<hir::MatchItem> items, const SettingSite& site)
      -> ItemsRun {
    const auto calls_one = [this](const hir::MatchItem& item) {
      return CallsSubroutine(*body_, item);
    };
    if (!matches_call_) std::erase_if(items, calls_one);
    LocalUse use = uses_.Of(items);
    PropertyLocals sets = std::move(use.sets);
    sets.insert(use.changes.begin(), use.changes.end());
    for (const hir::ProceduralVarId var : use.writes_part) {
      written_in_part_.insert(scope_.value_of.at(var));
    }
    const bool calls = std::ranges::any_of(items, calls_one);
    layout_.calls = layout_.calls || calls;
    std::optional<BeginsId> caller;
    if (calls) caller = BeginsList(items, use.reads, site);
    return ItemsRun{
        .run = RunsMatchItems{.items = std::move(items), .caller = caller},
        .reads = std::move(use.reads),
        .sets = std::move(sets)};
  }
  // What runs `items` for the attempts a match here is of, given what `reads`
  // are as the match ended. An attempt can come to one end point several ways,
  // from evaluations of several tables, and those with equal values are one
  // match. So a list has one table, whichever a match with it is in.
  auto BeginsList(
      const std::vector<hir::MatchItem>& items, const AttemptReads& reads,
      const SettingSite& site) -> BeginsId {
    constexpr LaidPlaceId kOnlyPlace{0};
    Arguments arguments;
    arguments.given = BindingsOf(reads);
    const auto [known, is_new] =
        lists_.try_emplace(std::pair{site, arguments.given}, kAttemptsTable);
    if (is_new) {
      const LaidTableId table = AddTable(
          RunsList{
              .place = LaidPlace{.begins = kBeginsWord, .parameters = {}},
              .items = items,
              .reads = {}});
      known->second = table;
      layout_.tables[kAttemptsTable.value].inner.push_back(table);
      std::vector<ValueUseId> taken =
          In(table, kOnlyPlace, [&] { return ReadsOf(reads); });
      std::get<RunsList>(layout_.tables[table.value].evaluates).reads =
          std::move(taken);
    }
    layout_.tables[table_.value].lists.insert(known->second);
    return AddBegins(
        known->second, kOnlyPlace, std::move(arguments), std::nullopt);
  }
  // What follows `site` is laid out with what comes before it, so it is not a
  // continuation evaluated apart: whatever is laid out around such a one is
  // laid out part by part instead.
  void KeptTogether(const SettingSite& site) const {
    if (!apart_.contains(site)) return;
    throw InternalError(
        "LayOutAttempts: what follows a setting is laid out with it, though "
        "it has to be evaluated apart");
  }
  // The matches of `sequence` with `items` run at the end of each.
  auto Running(
      LaidSequenceId sequence, std::vector<hir::MatchItem> items,
      const SettingSite& site) -> LaidSequenceId {
    KeptTogether(site);
    ItemsRun ran = RunOf(std::move(items), site);
    return Add(
        MatchesRunning{
            .sequence = sequence,
            .action = LaidAction{
                .run = std::move(ran.run),
                .reads = ReadsOf(ran.reads),
                .sets = SetsOf(ran.sets, site),
                .at_entry = site.when == SetWhen::kEntered}});
  }
  // Has a thread run `run`, which `reads` and `sets` are of, before it gives
  // what it begins its values.
  void Give(
      Arguments& arguments, LaidRun run, const AttemptReads& reads,
      const PropertyLocals& sets) {
    for (const BindingId binding : BindingsOf(reads)) {
      if (arguments.given.contains(binding)) continue;
      arguments.reads.push_back(Reads(binding));
    }
    for (const hir::ProceduralVarId var : sets) {
      arguments.given.insert(scope_.value_of.at(var));
    }
    arguments.runs.push_back(std::move(run));
  }
  void Give(
      Arguments& arguments, std::vector<hir::MatchItem> items,
      const SettingSite& site) {
    ItemsRun ran = RunOf(std::move(items), site);
    Give(arguments, std::move(ran.run), ran.reads, ran.sets);
  }
  // `rest`, come to at the end of a match that runs `items`.
  auto RunningInto(
      std::vector<hir::MatchItem> items, const SettingSite& site,
      ContinuationId rest) -> ContinuationId {
    if (apart_.contains(site)) {
      return GoingOnAt(rest, [this, items, site](Arguments& arguments) {
        Give(arguments, items, site);
      });
    }
    return ContinuationOf([this, items, site, rest](ContinuationId) {
      return Leads(AtThisStep(Running(Ticks(kNoTicks), items, site)), rest);
    });
  }
  static auto Assignments(std::span<const hir::ExprId> exprs)
      -> std::vector<hir::MatchItem> {
    std::vector<hir::MatchItem> items;
    for (const hir::ExprId expr : exprs) {
      items.push_back(hir::MatchItem{.expr = expr, .can_stop = false});
    }
    return items;
  }

  // What sets the variables an instance declares as it is entered, and which it
  // does. Where its body is not all laid out, any may turn out to be written in
  // part.
  struct Entry {
    EntersInstance run;
    PropertyLocals sets;
  };
  template <typename Instantiation>
  [[nodiscard]] auto EntryOf(
      const Instantiation& entered,
      const std::vector<hir::LocalArgument>& arguments, bool is_laid_out) const
      -> Entry {
    Entry entry{
        .run = EntersInstance{.arguments = arguments, .at_default = {}},
        .sets = {}};
    for (const hir::ProceduralVarId local : entered.locals) {
      const bool given =
          std::ranges::contains(arguments, local, &hir::LocalArgument::formal);
      if (!given && is_laid_out &&
          !written_in_part_.contains(scope_.value_of.at(local))) {
        continue;
      }
      if (!given) entry.run.at_default.push_back(local);
      entry.sets.insert(local);
    }
    return entry;
  }

  // What `lay` lays out where the names an instance at `site` declares, of
  // `entered`, are its own.
  template <typename Instantiation, typename Lay>
  auto Inside(
      const Instantiation& entered, const SettingSite& site, const Lay& lay) {
    Scope inside = scope_;
    inside.path = site.path;
    return InScope(inside, [&] {
      for (const hir::ProceduralVarId local : entered.locals) Declare(local);
      return lay();
    });
  }
  // An instance at `site` of `entered`: what `lay` lays out, with the variables
  // it declares values of their own. What is to be done where it begins matches
  // at that tick, absent where nothing is.
  template <typename Instantiation, typename Lay>
  auto Entering(
      const Instantiation& entered,
      const std::vector<hir::LocalArgument>& arguments, const SettingSite& site,
      const Lay& lay) {
    KeptTogether(site);
    std::vector<ValueUseId> actuals = ReadsOf(uses_.Of(arguments).reads);
    return Inside(entered, site, [&] {
      auto body = lay();
      std::optional<LaidSequenceId> matched;
      Entry entry = EntryOf(entered, arguments, true);
      const LaidSequenceId here = Ticks(kNoTicks);
      if (!entry.sets.empty()) {
        matched =
            Add(MatchesRunning{
                .sequence = here,
                .action = LaidAction{
                    .run = std::move(entry.run),
                    .reads = std::move(actuals),
                    .sets = SetsOf(entry.sets, site),
                    .at_entry = true}});
      }
      if (!entered.initializers.empty()) {
        matched = Running(
            matched.value_or(here), Assignments(entered.initializers), site);
      }
      return std::pair{matched, body};
    });
  }

  // Whether what follows some point of the sequence `id` is evaluated apart,
  // since a value is set there or its clock changes.
  auto TakesApart(hir::SequenceExprId id) -> bool {
    return !OnlyClockOf(id).has_value() || SetsApart(id);
  }
  auto SetsApart(hir::SequenceExprId id) -> bool {
    if (apart_.empty()) return false;
    const auto either = [this](const auto& pair) {
      return SetsApart(pair.lhs) || SetsApart(pair.rhs);
    };
    return std::visit(
        Overloaded{
            [](const hir::SequenceBoolean&) { return false; },
            [&](const hir::SequenceDelay& delay) {
              return (delay.head.has_value() && SetsApart(*delay.head)) ||
                     SetsApart(delay.tail);
            },
            [&](const hir::SequenceRepetition& repetition) {
              return apart_.contains(SiteAt(id, SetWhen::kEntered)) ||
                     SetsApart(repetition.body);
            },
            [&](const hir::SequenceBooleanRepetition&) {
              return apart_.contains(SiteAt(id, SetWhen::kEntered));
            },
            [&](const hir::SequenceBinary& binary) { return either(binary); },
            [&](const hir::SequenceThroughout& throughout) {
              return SetsApart(throughout.sequence);
            },
            [&](const hir::SequenceFirstMatch& first) {
              return SetsApart(first.sequence);
            },
            [&](const hir::SequenceMatchItems& attached) {
              return apart_.contains(SiteAt(id, SetWhen::kMatched)) ||
                     SetsApart(attached.sequence);
            },
            [&](const hir::SequenceInstance& instance) {
              const SettingSite entry = SiteAt(id, SetWhen::kEntered);
              if (apart_.contains(entry) ||
                  apart_.contains(SiteAt(id, SetWhen::kMatched))) {
                return true;
              }
              Scope inside = scope_;
              inside.path = entry.path;
              return InScope(inside, [&] {
                return SetsApart(
                    body_->sequence_instantiations.Get(instance.instantiation)
                        .body);
              });
            },
            [&](const hir::SequenceClocking& clocking) {
              return SetsApart(clocking.operand);
            }},
        body_->sequence_exprs.Get(id).data);
  }

  // Whether no ticks give the sequence `id` a match that is not empty, so that
  // nothing is to wait for one.
  [[nodiscard]] auto NeverMatches(hir::SequenceExprId id) const -> bool {
    return !IsNondegenerate(*body_, id);
  }

  // Whether the text of the sequence `id` has every match of it end at the tick
  // it begins at, or be empty. It is asked of the text since the answer selects
  // which table the sequence is laid out in.
  [[nodiscard]] auto EndsWhereItBegins(hir::SequenceExprId id) const -> bool {
    return std::visit(
        Overloaded{
            [](const hir::SequenceBoolean&) { return true; },
            [&](const hir::SequenceDelay& delay) {
              return delay.delay.max == 0 && EndsWhereItBegins(delay.tail) &&
                     (!delay.head.has_value() ||
                      EndsWhereItBegins(*delay.head));
            },
            [&](const hir::SequenceRepetition& repetition) {
              const hir::TickRange& count = repetition.count;
              return count.max == 0 ||
                     (count.max == 1 && EndsWhereItBegins(repetition.body));
            },
            [](const hir::SequenceBooleanRepetition&) { return false; },
            [&](const hir::SequenceBinary& binary) {
              return EndsWhereItBegins(binary.lhs) &&
                     EndsWhereItBegins(binary.rhs);
            },
            [&](const hir::SequenceThroughout& throughout) {
              return EndsWhereItBegins(throughout.sequence);
            },
            [&](const hir::SequenceFirstMatch& first) {
              return EndsWhereItBegins(first.sequence);
            },
            [&](const hir::SequenceMatchItems& attached) {
              return EndsWhereItBegins(attached.sequence);
            },
            [&](const hir::SequenceInstance& instance) {
              return EndsWhereItBegins(
                  body_->sequence_instantiations.Get(instance.instantiation)
                      .body);
            },
            [&](const hir::SequenceClocking& clocking) {
              return EndsWhereItBegins(clocking.operand);
            }},
        body_->sequence_exprs.Get(id).data);
  }
  // Whether the text of the property `id` has it answered at the tick it begins
  // at, by the evaluation that comes to it alone.
  auto AnswersWhereItBegins(hir::PropertyExprId id) -> bool {
    const auto of = [this](hir::PropertyExprId operand) {
      return AnswersWhereItBegins(operand);
    };
    const auto of_sequence = [this](hir::SequenceExprId sequence) {
      return EndsWhereItBegins(sequence) && !TakesApart(sequence);
    };
    const auto implied = [&](const auto& pair) {
      switch (pair.start) {
        case hir::ConsequentStart::kSameTick:
          return of_sequence(pair.antecedent) && of(pair.consequent);
        case hir::ConsequentStart::kNextTick:
          return false;
      }
      throw InternalError("LayOutAttempts: unknown consequent start");
    };
    return std::visit(
        Overloaded{
            [&](const hir::PropertySequence& sequence) {
              return of_sequence(sequence.sequence);
            },
            [&](const hir::PropertyImplication& implication) {
              return implied(implication);
            },
            [&](const hir::PropertyFollowedBy& followed) {
              return implied(followed);
            },
            [&](const hir::PropertyNot& negation) {
              return of(negation.operand);
            },
            [&](const hir::PropertyBinary& binary) {
              return of(binary.lhs) && of(binary.rhs);
            },
            [&](const hir::PropertyConditional& conditional) {
              return of(conditional.then_property) &&
                     (!conditional.else_property.has_value() ||
                      of(*conditional.else_property));
            },
            [&](const hir::PropertyCase& selection) {
              return std::ranges::all_of(
                         selection.items, of,
                         &hir::PropertyCaseItem::property) &&
                     (!selection.default_property.has_value() ||
                      of(*selection.default_property));
            },
            [&](const hir::PropertyNextTime& next) {
              return next.count == 0 && of(next.operand);
            },
            [&](const hir::PropertyRange& range) {
              return range.range.max == 0 && of(range.operand);
            },
            [](const hir::PropertyUntil&) { return false; },
            [&](const hir::PropertyAbort& abort) { return of(abort.operand); },
            // One that is entered again inside itself is so at a later tick
            // (LRM 16.12.17).
            [&](const hir::PropertyInstance& instance) {
              return EnteredAgainWith(*body_, instance.instantiation).empty() &&
                     of(body_->property_instantiations
                            .Get(instance.instantiation)
                            .body);
            },
            [&](const hir::PropertyClocking& clocking) {
              return of(clocking.operand);
            }},
        body_->property_exprs.Get(id).data);
  }

  // `s |-> matched`, `s` being the sequence `id`, and `empty` too where there
  // is one and `s` matches empty. It is laid out from its beginning on, each
  // part of it told what follows it, so that what follows a setting is a
  // continuation one more evaluation can begin at.
  auto Following(
      hir::SequenceExprId id, ContinuationId matched,
      std::optional<ContinuationId> empty) -> LaidPropertyId {
    std::vector<LaidPropertyId> parts;
    if (!NeverMatches(id)) parts.push_back(Following(id, matched));
    if (empty.has_value() && CanMatchEmpty(*body_, id)) {
      parts.push_back(ComeTo(*empty));
    }
    return AllOf(parts);
  }

  // `s |-> matched` of the matches of `s` that end at a tick, `s` having some.
  auto Following(hir::SequenceExprId id, ContinuationId matched)
      -> LaidPropertyId {
    if (!TakesApart(id)) {
      return Under(*OnlyClockOf(id), [&] {
        const Matches matches = Sequence(id);
        return matches.at_ticks.has_value() ? Leads(*matches.at_ticks, matched)
                                            : AllOf({});
      });
    }
    const hir::SequenceExpr& expr = body_->sequence_exprs.Get(id);
    const diag::FailureContext at(expr.span);
    return std::visit(
        Overloaded{
            [](const hir::SequenceBoolean&) -> LaidPropertyId {
              throw InternalError("LayOutAttempts: a Boolean sets nothing");
            },
            [&](const hir::SequenceBooleanRepetition& repetition) {
              return Following(repetition, matched);
            },
            [&](const hir::SequenceDelay& delay) {
              return Following(delay, matched);
            },
            [&](const hir::SequenceRepetition& repetition) {
              return Following(repetition, matched);
            },
            [&](const hir::SequenceBinary& binary) {
              return Following(binary, matched);
            },
            [&](const hir::SequenceThroughout& throughout) {
              return Following(throughout, matched);
            },
            [&](const hir::SequenceFirstMatch& first) {
              return Following(first, matched);
            },
            [&](const hir::SequenceMatchItems& attached) {
              return Following(
                  attached.sequence,
                  RunningInto(
                      attached.items, SiteAt(id, SetWhen::kMatched), matched));
            },
            [&](const hir::SequenceInstance& instance) {
              return Following(
                  instance, SiteAt(id, SetWhen::kEntered),
                  SiteAt(id, SetWhen::kMatched), matched);
            },
            [&](const hir::SequenceClocking& clocking) {
              return Under(clocking.clock, [&] {
                return Following(clocking.operand, matched);
              });
            }},
        expr.data);
  }

  // An empty match of either side is as `Concatenation` has it.
  auto Following(const hir::SequenceDelay& delay, ContinuationId matched)
      -> LaidPropertyId {
    const bool tail_empty = CanMatchEmpty(*body_, delay.tail);
    const bool head_empty = delay.head.has_value() &&
                            CanMatchEmpty(*body_, *delay.head) &&
                            Reaches(delay.delay, 1);
    const ContinuationId ends =
        tail_empty || head_empty ? Joined(matched) : matched;
    const hir::SequenceExprId tail_id = delay.tail;
    const ContinuationId laid_tail =
        ContinuationOf([this, tail_id, ends](ContinuationId) {
          return Following(tail_id, ends);
        });
    const ContinuationId tail = head_empty ? Joined(laid_tail) : laid_tail;
    const bool tail_matches = !NeverMatches(delay.tail);
    // Where the clock changes, one tick is over at the next step, and the tail
    // begins at the first tick of its own from there (LRM 16.13.1).
    const bool to_another =
        hir::LeadingClock(Trees(), delay.tail, scope_.clock) != scope_.clock;
    const auto after = [this, tail, ends, tail_empty, tail_matches,
                        to_another](const hir::TickRange& range) {
      std::vector<LaidPropertyId> parts;
      const bool changes = to_another || ticks_here_ != scope_.clock;
      if (tail_matches && changes) {
        const bool either = range.min == 0 && Reaches(range, 1);
        const ContinuationId from = either ? Joined(tail) : tail;
        if (range.min == 0) parts.push_back(ComeTo(from));
        if (Reaches(range, 1)) {
          parts.push_back(LeadsAfter(Shorter(range, 1), NextStep(from)));
        }
      } else if (tail_matches) {
        parts.push_back(LeadsAfter(range, tail));
      }
      if (tail_empty && Reaches(range, 1)) {
        parts.push_back(LeadsAfter(Shorter(range, 1), ends));
      }
      return AllOf(parts);
    };
    const hir::TickRange range = delay.delay;
    if (!delay.head.has_value()) {
      return FromTick(scope_.clock, strong_, [&] { return after(range); });
    }
    std::optional<ContinuationId> after_empty;
    if (head_empty) {
      after_empty = ContinuationOf(
          [after, range](ContinuationId) { return after(Shorter(range, 1)); });
    }
    return Following(
        *delay.head,
        ContinuationOf([after, range](ContinuationId) { return after(range); }),
        after_empty);
  }

  // The bindings here of what the sequence `id` gives a value.
  [[nodiscard]] auto SetBy(hir::SequenceExprId id) const
      -> std::set<BindingId> {
    std::set<BindingId> sets;
    const auto by_items = [&](std::span<const hir::MatchItem> items) {
      const LocalUse use = uses_.Of(items);
      for (const hir::ProceduralVarId var : use.sets) {
        sets.insert(scope_.value_of.at(var));
      }
      for (const hir::ProceduralVarId var : use.changes) {
        sets.insert(scope_.value_of.at(var));
      }
    };
    const auto within = [&](hir::SequenceExprId part) {
      sets.merge(SetBy(part));
    };
    std::visit(
        Overloaded{
            [](const hir::SequenceBoolean&) {},
            [&](const hir::SequenceDelay& delay) {
              if (delay.head.has_value()) within(*delay.head);
              within(delay.tail);
            },
            [&](const hir::SequenceRepetition& repetition) {
              within(repetition.body);
            },
            [](const hir::SequenceBooleanRepetition&) {},
            [&](const hir::SequenceBinary& binary) {
              within(binary.lhs);
              within(binary.rhs);
            },
            [&](const hir::SequenceThroughout& throughout) {
              within(throughout.sequence);
            },
            [&](const hir::SequenceFirstMatch& first) {
              within(first.sequence);
            },
            [&](const hir::SequenceMatchItems& attached) {
              within(attached.sequence);
              by_items(attached.items);
            },
            // What it sets inside is its own but for what it hands back.
            [&](const hir::SequenceInstance& instance) {
              by_items(Assignments(instance.outputs));
            },
            [&](const hir::SequenceClocking& clocking) {
              within(clocking.operand);
            }},
        body_->sequence_exprs.Get(id).data);
    return sets;
  }

  // One of the sequences another is made of, and which values it sets.
  struct Side {
    MatchesApart matches;
    std::set<BindingId> sets;
  };
  // The matches of what `lay` lays out up to where they end, each `stays` for
  // the later ones of another, and an empty one too where `can_be_empty`.
  template <typename Lay>
  auto LaySide(
      bool stays, bool can_be_empty, std::set<BindingId> sets, const Lay& lay)
      -> Side {
    std::vector<MatchEndId> ends;
    const auto end = [&](bool is_empty) {
      const MatchEndId id{static_cast<std::uint32_t>(layout_.ends.size())};
      layout_.ends.push_back(
          MatchEnd{
              .table = continuations_in_,
              .place = LaidPlaceId{0},
              .is_empty = is_empty,
              .kept = {},
              .reads = {}});
      const ContinuationId rest =
          ContinuationOf([this, id, stays](ContinuationId) {
            MatchEnd& laid = layout_.ends[id.value];
            laid.place = place_;
            if (stays) laid.kept = Word();
            return Add(EndsMatch{.end = id});
          });
      LayPlaceOf(rest);
      ends.push_back(id);
      return Joined(rest);
    };
    // All there is in it leads to where it ends, whatever the whole is in.
    const auto repetition = std::exchange(scope_.repetition, std::nullopt);
    const ContinuationsApart laid = LayContinuationsApart(false, [&] {
      std::vector<LaidPropertyId> parts{lay(end(false))};
      if (can_be_empty) parts.push_back(ComeTo(end(true)));
      return AllOf(parts);
    });
    scope_.repetition = repetition;
    return Side{
        .matches =
            MatchesApart{
                .leads = laid.leads,
                .table = laid.table,
                .ends = std::move(ends)},
        .sets = std::move(sets)};
  }
  auto LaySide(hir::SequenceExprId id, bool stays) -> Side {
    return LaySide(
        stays, stays && CanMatchEmpty(*body_, id), SetBy(id),
        [&](ContinuationId matched) {
          return Following(id, matched, std::nullopt);
        });
  }

  // `matched` begun for matches of `sides`, with the values those have.
  auto BeginsWith(ContinuationId matched, std::span<const Side> sides)
      -> BeginsId {
    // What is run on the way there is run once for all matches that have the
    // same values, in an evaluation they share.
    const bool runs =
        std::holds_alternative<Onward>(continuations_[matched.value].does);
    const ContinuationId to =
        runs ? ContinuationOf(
                   [this, matched](ContinuationId) { return ComeTo(matched); })
             : matched;
    Arguments arguments;
    for (const Side& side : sides) {
      arguments.given.insert(side.sets.begin(), side.sets.end());
    }
    const BeginsId begins = BeginsAt(to, std::move(arguments));
    for (const Side& side : sides) {
      from_matches_.push_back(
          FromMatches{
              .begins = begins, .ends = side.matches.ends, .sets = side.sets});
    }
    return begins;
  }
  auto Pairs(
      const Side& lhs, const Side& rhs, ContinuationId matched, bool compared)
      -> LaidPropertyId {
    const BeginsId begins = BeginsWith(matched, std::array{lhs, rhs});
    return Add(
        PairsMatches{
            .lhs = lhs.matches,
            .rhs = rhs.matches,
            .begins = begins,
            .strong = strong_,
            .compared = compared,
            .waiting = Word()});
  }
  // Which matches make one is told from where they begin together, so an
  // evaluation comes to `lay` once.
  auto FromOneBeginning(LaysOutContinuation lay) -> LaidPropertyId {
    return ComeTo(ContinuationOf(false, std::move(lay)));
  }

  auto Following(const hir::SequenceBinary& binary, ContinuationId matched)
      -> LaidPropertyId {
    if (binary.op == hir::SequenceOperator::kOr) {
      const ContinuationId once = Joined(matched);
      const LaidPropertyId lhs = Following(binary.lhs, once, std::nullopt);
      return Add(
          BothHold{
              .lhs = lhs, .rhs = Following(binary.rhs, once, std::nullopt)});
    }
    return FromOneBeginning([this, binary, matched](ContinuationId) {
      switch (binary.op) {
        // Each side's match goes with any of the other from it on.
        case hir::SequenceOperator::kAnd: {
          const Side lhs = LaySide(binary.lhs, true);
          return Pairs(lhs, LaySide(binary.rhs, true), matched, false);
        }
        case hir::SequenceOperator::kIntersect: {
          const Side lhs = LaySide(binary.lhs, false);
          return Pairs(lhs, LaySide(binary.rhs, false), matched, true);
        }
        // The contained sequence begins at any tick of the other.
        case hir::SequenceOperator::kWithin: {
          const Side lhs = LaySide(
              true, CanMatchEmpty(*body_, binary.lhs), SetBy(binary.lhs),
              [&](ContinuationId ended) {
                return Following(
                    hir::SequenceDelay{
                        .head = std::nullopt,
                        .tail = binary.lhs,
                        .delay = {.min = 0, .max = std::nullopt}},
                    ended);
              });
          return Pairs(lhs, LaySide(binary.rhs, false), matched, true);
        }
        case hir::SequenceOperator::kOr:
          break;
      }
      throw InternalError("LayOutAttempts: unknown sequence operator");
    });
  }

  // `condition[*0:$] intersect sequence` (LRM 16.9.9), which has the condition
  // read the values there were where both begin.
  auto Following(
      const hir::SequenceThroughout& throughout, ContinuationId matched)
      -> LaidPropertyId {
    return FromOneBeginning([this, throughout, matched](ContinuationId) {
      const Side holds = LaySide(false, false, {}, [&](ContinuationId ended) {
        const LaidSequenceId any =
            Ticks(hir::TickRange{.min = 0, .max = std::nullopt});
        return Leads(
            HoldingThroughout(Condition(throughout.condition), any), ended);
      });
      return Pairs(holds, LaySide(throughout.sequence, false), matched, false);
    });
  }

  auto Following(const hir::SequenceFirstMatch& first, ContinuationId matched)
      -> LaidPropertyId {
    return FromOneBeginning([this, first, matched](ContinuationId) {
      const Side side = LaySide(first.sequence, false);
      const BeginsId begins = BeginsWith(matched, {&side, 1});
      return Add(
          TakesFirst{
              .of = side.matches,
              .begins = begins,
              .strong = strong_,
              .waiting = Word()});
    });
  }

  auto Following(
      const hir::SequenceRepetition& repetition, ContinuationId matched)
      -> LaidPropertyId {
    const hir::TickRange& count = repetition.count;
    if (count.max == 1) return Following(repetition.body, matched);
    return Repeating(
        Repeats{
            .body =
                [this, body = repetition.body](ContinuationId ended) {
                  return Following(body, ended);
                },
            .least = CanMatchEmpty(*body_, repetition.body)
                         ? 1
                         : std::max(count.min, std::uint32_t{1}),
            .most = count.max},
        matched);
  }

  // `b[->m:n]` is `b[->1]` as many times over, and `b[=m:n]` goes on from each
  // end of one at every tick until `b` holds again (LRM 16.9.2).
  auto Following(
      const hir::SequenceBooleanRepetition& repetition, ContinuationId matched)
      -> LaidPropertyId {
    const hir::TickRange& count = repetition.count;
    const hir::ExprId condition = repetition.condition;
    std::vector<LaidPropertyId> parts;
    ContinuationId ended = matched;
    if (repetition.kind == hir::BooleanRepetition::kNonconsecutive) {
      const ContinuationId once = Joined(matched);
      const auto until_it_holds = [this, condition, once] {
        return Leads(
            Add(MatchesAtCount{
                .condition = Condition(condition),
                .counted = {},
                .between = Word(),
                .none_is_enough = true}),
            once);
      };
      if (count.min == 0) parts.push_back(until_it_holds());
      const ContinuationId until = ContinuationOf(
          [until_it_holds](ContinuationId) { return until_it_holds(); });
      ended = ContinuationOf([this, once, until](ContinuationId) {
        const LaidPropertyId here = ComeTo(once);
        return Add(BothHold{.lhs = here, .rhs = LeadsAfter(kNextTick, until)});
      });
    }
    if (count.max == 0) return AllOf(parts);
    parts.push_back(Repeating(
        Repeats{
            .body =
                [this, condition](ContinuationId counted) {
                  return Leads(
                      Add(MatchesAtCount{
                          .condition = Condition(condition),
                          .counted = WaitForNext{.word = Word()},
                          .between = {},
                          .none_is_enough = false}),
                      counted);
                },
            .least = std::max(count.min, std::uint32_t{1}),
            .most = count.max},
        ended));
    return AllOf(parts);
  }

  struct Repeats {
    // One repetition, going on at what it is handed from each of its matches.
    std::function<LaidPropertyId(ContinuationId)> body;
    std::uint32_t least = 1;
    std::optional<std::uint32_t> most;

    [[nodiscard]] auto Counts() const -> bool {
      return least > 1 || most.has_value();
    }
  };
  // How many repetitions are done is a value of each thread, but where any
  // number ends a match and allows another.
  auto Repeating(const Repeats& repeats, ContinuationId matched)
      -> LaidPropertyId {
    if (!repeats.Counts()) {
      return ComeTo(Joined(BeginsRepetition(repeats, matched, {})));
    }
    const RepetitionCountId done{counts_++};
    const BindingId binding = Bind(done);
    const ContinuationId first = BeginsRepetition(
        repeats, matched, Counted{.count = done, .binding = binding});
    return ComeTo(GoingOnAt(first, [done, binding](Arguments& arguments) {
      arguments.runs.emplace_back(StartsCount{.count = done});
      arguments.given.insert(binding);
    }));
  }

  struct Counted {
    RepetitionCountId count;
    BindingId binding;
  };
  // Where a repetition begins, and from where each of its matches goes on: to
  // what follows them all, and to another repetition at the next tick.
  auto BeginsRepetition(
      const Repeats& repeats, ContinuationId matched,
      std::optional<Counted> done) -> ContinuationId {
    return ContinuationOf([this, repeats, matched, done](ContinuationId self) {
      const LaidRepetitionId id{
          static_cast<std::uint32_t>(layout_.repetitions.size())};
      layout_.repetitions.push_back(
          LaidRepetition{
              .table = table_,
              .body = place_,
              .ended = {},
              .follows = {},
              .again = {},
              .least = repeats.least,
              .most = repeats.most,
              .around = scope_.repetition});
      if (done.has_value()) counted_by_.emplace(id, done->binding);
      PlacesOf(table_)[place_.value].repetition = id;
      scope_.repetition = id;
      const ContinuationId ended = ContinuationOf(
          [this, repeats, matched, done, self, id](ContinuationId) {
            const auto where_done = [&](std::uint32_t least) {
              return LaidCondition{
                  .test = CountReaches{.count = done->count, .least = least},
                  .reads = {Reads(done->binding)}};
            };
            LaidPropertyId follows = ComeTo(matched);
            LaidPropertyId again = LeadsAfter(kNextTick, Joined(self));
            LaidRepetition& laid = layout_.repetitions[id.value];
            laid.ended = place_;
            laid.follows = follows;
            laid.again = again;
            if (repeats.least > 1) {
              follows =
                  Add(Selects{
                      .arms = {Selects::Arm{
                          .condition = where_done(repeats.least),
                          .property = follows}},
                      .otherwise = {}});
            }
            if (repeats.most.has_value()) {
              again =
                  Add(Selects{
                      .arms = {Selects::Arm{
                          .condition = where_done(*repeats.most),
                          .property = Add(Selects{})}},
                      .otherwise = again});
            }
            return Add(BothHold{.lhs = follows, .rhs = again});
          });
      const auto count_one = [this, repeats, done](Arguments& arguments) {
        if (!done.has_value()) return;
        if (!arguments.given.contains(done->binding)) {
          arguments.reads.push_back(Reads(done->binding));
        }
        arguments.given.insert(done->binding);
        arguments.runs.emplace_back(
            CountsRepetition{
                .count = done->count,
                .most = repeats.most.value_or(repeats.least)});
      };
      return repeats.body(GoingOnAt(ended, count_one));
    });
  }

  auto Following(
      const hir::SequenceInstance& instance, const SettingSite& entry_site,
      const SettingSite& match_site, ContinuationId matched) -> LaidPropertyId {
    const hir::SequenceInstantiation& entered =
        body_->sequence_instantiations.Get(instance.instantiation);
    const hir::AssertionClockId begins_at =
        hir::LeadingClock(Trees(), entered.body, scope_.clock);
    const auto lay = [&] {
      const ContinuationId ends =
          instance.outputs.empty()
              ? matched
              : RunningInto(Assignments(instance.outputs), match_site, matched);
      return Following(entered.body, ends);
    };
    if (!apart_.contains(entry_site)) {
      const auto [entry, body] =
          Entering(entered, instance.arguments, entry_site, lay);
      if (!entry.has_value()) return body;
      return Add(
          Implies{
              .antecedent = Clocked(*entry, begins_at),
              .consequent = body,
              .strong = strong_});
    }
    std::vector<ValueUseId> actuals =
        ReadsOf(uses_.Of(instance.arguments).reads);
    return Inside(entered, entry_site, [&] {
      const ContinuationId body =
          ContinuationOf([&](ContinuationId) { return lay(); });
      const ContinuationId begins = GoingOnAt(body, [&](Arguments& arguments) {
        // Which variables are written in part is known of a body laid out.
        LayPlaceOf(body);
        Entry entry = EntryOf(entered, instance.arguments, true);
        arguments.reads = std::move(actuals);
        Give(arguments, std::move(entry.run), {}, entry.sets);
        if (!entered.initializers.empty()) {
          Give(arguments, Assignments(entered.initializers), entry_site);
        }
      });
      return FromTick(
          begins_at, strong_, [&] { return BeginContinuation(begins, {}); });
    });
  }

  auto Sequence(hir::SequenceExprId id) -> Matches {
    return Matches{
        .at_ticks = NeverMatches(id) ? std::nullopt : MatchedAtTicks(id),
        .empty = CanMatchEmpty(*body_, id)};
  }

  // The matches of the sequence `id` that end at a tick, absent where the
  // layout finds it to have none.
  auto MatchedAtTicks(hir::SequenceExprId id) -> std::optional<LaidSequenceId> {
    using Matched = std::optional<LaidSequenceId>;
    const hir::SequenceExpr& expr = body_->sequence_exprs.Get(id);
    const diag::FailureContext at(expr.span);
    return std::visit(
        Overloaded{
            [&](const hir::SequenceBoolean& boolean) -> Matched {
              return Add(
                  MatchesWhere{.condition = Condition(boolean.condition)});
            },
            [&](const hir::SequenceDelay& delay) {
              const std::optional<Matches> head =
                  delay.head.has_value() ? std::optional(Sequence(*delay.head))
                                         : std::nullopt;
              const bool from_one_tick =
                  !head.has_value() ||
                  (!head->empty &&
                   (!head->at_ticks.has_value() ||
                    MatchesAtOneTick(layout_, *head->at_ticks)));
              const Matches tail = Beginning(
                  from_one_tick && delay.delay.min == delay.delay.max,
                  [&] { return Sequence(delay.tail); });
              return Concatenation(head, delay.delay, tail);
            },
            [&](const hir::SequenceRepetition& repetition) {
              return Repetition(repetition, SiteAt(id, SetWhen::kEntered));
            },
            [&](const hir::SequenceBooleanRepetition& repetition) {
              return RepetitionWithTicksBetween(
                  repetition, SiteAt(id, SetWhen::kEntered));
            },
            [&](const hir::SequenceBinary& binary) { return Binary(binary); },
            [&](const hir::SequenceThroughout& throughout) {
              return Throughout(
                  throughout.condition, Sequence(throughout.sequence).at_ticks);
            },
            [&](const hir::SequenceFirstMatch& first) {
              return FromEachBeginning(EndsWhereItBegins(id), [&] {
                return FirstOf(Sequence(first.sequence).at_ticks);
              });
            },
            // The front end refuses items attached to a sequence that matches
            // empty, and an instance handing a formal back from one (LRM
            // 16.8.2, 16.10, 16.11).
            [&](const hir::SequenceMatchItems& attached) -> Matched {
              const Matched matched = Sequence(attached.sequence).at_ticks;
              if (!matched.has_value()) return matched;
              return Running(
                  *matched, attached.items, SiteAt(id, SetWhen::kMatched));
            },
            [&](const hir::SequenceInstance& instance) -> Matched {
              const hir::SequenceInstantiation& entered =
                  body_->sequence_instantiations.Get(instance.instantiation);
              const SettingSite match_site = SiteAt(id, SetWhen::kMatched);
              const auto [entry, body] = Entering(
                  entered, instance.arguments, SiteAt(id, SetWhen::kEntered),
                  [&] -> Matched {
                    const Matched matched = Sequence(entered.body).at_ticks;
                    if (!matched.has_value() || instance.outputs.empty()) {
                      return matched;
                    }
                    return Running(
                        *matched, Assignments(instance.outputs), match_site);
                  });
              if (!entry.has_value() || !body.has_value()) return body;
              return Add(
                  Concatenates{
                      .head = entry,
                      .to_tail = {Way{
                          .from_start = false, .at_once = true, .wait = {}}},
                      .tail = body,
                      .to_end = {}});
            },
            [&](const hir::SequenceClocking& clocking) {
              return Under(clocking.clock, [&] {
                return Sequence(clocking.operand).at_ticks;
              });
            }},
        expr.data);
  }

  // `head ##[m:n] tail`, or `##[m:n] tail` where there is no head. An empty
  // match follows LRM 16.9.2.1: `empty ##0 s` and `s ##0 empty` never match,
  // `empty ##n s` is `##(n-1) s`, and `s ##n empty` is `s ##(n-1) 1`. With no
  // head the delay counts from the tick the sequence begins at.
  auto Concatenation(
      const std::optional<Matches>& head, const hir::TickRange& delay,
      const Matches& tail) -> std::optional<LaidSequenceId> {
    Concatenates parts;
    const bool headless = !head.has_value();
    if (!headless) parts.head = head->at_ticks;
    const bool head_matches = headless || parts.head.has_value();
    if (tail.at_ticks.has_value()) {
      if (head_matches) parts.to_tail.push_back(WayOf(headless, delay));
      if (!headless && head->empty && Reaches(delay, 1)) {
        parts.to_tail.push_back(WayOf(true, Shorter(delay, 1)));
      }
      if (!parts.to_tail.empty()) parts.tail = tail.at_ticks;
    }
    if (tail.empty) {
      if (head_matches && Reaches(delay, 1)) {
        parts.to_end.push_back(WayOf(headless, Shorter(delay, 1)));
      }
      if (!headless && head->empty && Reaches(delay, 2)) {
        parts.to_end.push_back(WayOf(true, Shorter(delay, 2)));
      }
    }
    if (parts.to_tail.empty() && parts.to_end.empty()) return std::nullopt;
    return Add(std::move(parts));
  }

  // `s[*m:n]` (LRM 16.9.2). An operand that matches empty repeats as its other
  // matches do, since an empty repetition beside one that is not adds no tick.
  auto Repetition(
      const hir::SequenceRepetition& repetition, const SettingSite& site)
      -> std::optional<LaidSequenceId> {
    const hir::TickRange& count = repetition.count;
    if (count.max == 0) return std::nullopt;
    if (count.max == 1) return Sequence(repetition.body).at_ticks;
    const auto* boolean = std::get_if<hir::SequenceBoolean>(
        &body_->sequence_exprs.Get(repetition.body).data);
    // A Boolean holds throughout as many ticks as it is repeated.
    if (boolean != nullptr) {
      const LaidSequenceId ticks = Ticks(Shorter(count, 1));
      return HoldingThroughout(Condition(boolean->condition), ticks);
    }
    // How many repetitions are done is told by the tick each evaluation began
    // at, unless any number is enough.
    if (count.max.has_value() || count.min > 1) {
      return FromEachBeginning(
          false, [&] { return Repeated(repetition, site); });
    }
    return Repeated(repetition, site);
  }

  auto Repeated(
      const hir::SequenceRepetition& repetition, const SettingSite& site)
      -> std::optional<LaidSequenceId> {
    const hir::TickRange& count = repetition.count;
    const Matches body =
        Beginning(false, [&] { return Sequence(repetition.body); });
    if (!body.at_ticks.has_value()) return std::nullopt;
    const std::uint32_t least =
        body.empty ? 1 : std::max(count.min, std::uint32_t{1});
    const LaidSequenceId any =
        Add(MatchesRepeatedly{.body = *body.at_ticks, .again = Word()});
    if (least == 1 && !count.max.has_value()) return any;
    // Repetitions of one length end at ticks that tell how many are done, and
    // while one of those ticks is to come so is the repetition ending at it, so
    // neither side is ever left waiting for the other. No tick tells it of
    // repetitions of several lengths, nor of one a window of ticks cannot
    // reach.
    const std::optional<TickSpan> length = SpanOf(layout_, *body.at_ticks);
    if (!length.has_value()) return std::nullopt;
    const auto end_of = [&](std::uint32_t repetitions) {
      return (repetitions * (length->first + 1)) - 1;
    };
    constexpr std::uint64_t kMost = std::numeric_limits<std::uint32_t>::max();
    if (length->last != length->first ||
        end_of(count.max.value_or(least)) > kMost) {
      only_apart_.insert(site);
      return any;
    }
    hir::TickRange window{
        .min = static_cast<std::uint32_t>(end_of(least)), .max = std::nullopt};
    if (count.max.has_value()) {
      window.max = static_cast<std::uint32_t>(end_of(*count.max));
    }
    return BothMatching(any, Ticks(window));
  }

  // `b[->m:n]` and `b[=m:n]` (LRM 16.9.2).
  auto RepetitionWithTicksBetween(
      const hir::SequenceBooleanRepetition& repetition, const SettingSite& site)
      -> std::optional<LaidSequenceId> {
    const hir::TickRange& count = repetition.count;
    MatchesAtCount matches{
        .condition = Condition(repetition.condition),
        .counted = {},
        .between = {},
        .none_is_enough = false};
    if (Reaches(count, 1)) matches.counted = WaitOf(FromOne(count));
    // Where the condition reads a value, each evaluation counts for itself.
    if (!matches.condition.reads.empty() && Reaches(count, 2)) {
      only_apart_.insert(site);
    }
    switch (repetition.kind) {
      case hir::BooleanRepetition::kGoto:
        if (!matches.counted.has_value()) return std::nullopt;
        break;
      case hir::BooleanRepetition::kNonconsecutive:
        matches.between = Word();
        matches.none_is_enough = count.min == 0;
        break;
    }
    return Add(std::move(matches));
  }

  auto Binary(const hir::SequenceBinary& binary)
      -> std::optional<LaidSequenceId> {
    const bool at_once =
        EndsWhereItBegins(binary.lhs) && EndsWhereItBegins(binary.rhs);
    switch (binary.op) {
      case hir::SequenceOperator::kOr: {
        const Matches lhs = Sequence(binary.lhs);
        return Either(lhs.at_ticks, Sequence(binary.rhs).at_ticks);
      }
      case hir::SequenceOperator::kAnd:
        return FromEachBeginning(at_once, [&] {
          const Matches lhs = Sequence(binary.lhs);
          return Both(lhs, Sequence(binary.rhs));
        });
      case hir::SequenceOperator::kIntersect:
        return FromEachBeginning(at_once, [&] {
          const Matches lhs = Sequence(binary.lhs);
          return Together(lhs.at_ticks, Sequence(binary.rhs).at_ticks);
        });
      case hir::SequenceOperator::kWithin:
        return FromEachBeginning(at_once, [&] {
          // The contained sequence begins at any tick of the other.
          const Matches lhs =
              Beginning(false, [&] { return Sequence(binary.lhs); });
          // An empty match is contained wherever the other matches.
          if (lhs.empty && (!lhs.at_ticks.has_value() ||
                            !CallsSubroutine(layout_, *lhs.at_ticks))) {
            return Sequence(binary.rhs).at_ticks;
          }
          const std::optional<LaidSequenceId> contained =
              Containing(lhs, EndsWhereItBegins(binary.rhs));
          return Together(contained, Sequence(binary.rhs).at_ticks);
        });
    }
    throw InternalError("LayOutAttempts: unknown sequence operator");
  }

  auto Either(
      std::optional<LaidSequenceId> lhs, std::optional<LaidSequenceId> rhs)
      -> std::optional<LaidSequenceId> {
    if (!lhs.has_value()) return rhs;
    if (!rhs.has_value()) return lhs;
    return Add(MatchesEither{.lhs = *lhs, .rhs = *rhs});
  }

  // `lhs and rhs` (LRM 16.9.5). A side matching empty is matched from the tick
  // both begin at, so there the other side's matches are matches of the whole.
  auto Both(const Matches& lhs, const Matches& rhs)
      -> std::optional<LaidSequenceId> {
    if (!lhs.at_ticks.has_value()) {
      return lhs.empty ? rhs.at_ticks : std::nullopt;
    }
    if (!rhs.at_ticks.has_value()) {
      return rhs.empty ? lhs.at_ticks : std::nullopt;
    }
    const auto unseen = [&](const Matches& side) {
      return side.empty && !CallsSubroutine(layout_, *side.at_ticks);
    };
    if (EndsAtOnce(layout_, *lhs.at_ticks) &&
        EndsAtOnce(layout_, *rhs.at_ticks)) {
      if (lhs.empty && rhs.empty) return Either(lhs.at_ticks, rhs.at_ticks);
      if (unseen(lhs)) return rhs.at_ticks;
      if (unseen(rhs)) return lhs.at_ticks;
      if (!lhs.empty && !rhs.empty) return Together(lhs.at_ticks, rhs.at_ticks);
    }
    const auto side = [&](const Matches& matches) {
      return MatchesBoth::Side{
          .sequence = *matches.at_ticks,
          .empty = matches.empty,
          .matched = Word()};
    };
    const MatchesBoth::Side left = side(lhs);
    const MatchesBoth::Side right = side(rhs);
    return Add(
        MatchesBoth{
            .lhs = left,
            .rhs = right,
            .waiting = WaitingIn({left.sequence, right.sequence})});
  }

  // `lhs intersect rhs` (LRM 16.9.6).
  auto Together(
      std::optional<LaidSequenceId> lhs, std::optional<LaidSequenceId> rhs)
      -> std::optional<LaidSequenceId> {
    if (!lhs.has_value() || !rhs.has_value()) return std::nullopt;
    const LaidSequenceId together = BothMatching(*lhs, *rhs);
    ComparedByAnother(*lhs);
    ComparedByAnother(*rhs);
    if (!EndsAtOnce(layout_, together)) layout_.compared.insert(together);
    return together;
  }

  void ComparedByAnother(LaidSequenceId id) {
    if (layout_.compared.erase(id) != 0) return;
    for (const LaidSequenceId part : PartsOf(layout_, id)) {
      ComparedByAnother(part);
    }
  }

  // `1[*0:$] ##1 matches ##1 1[*0:$]`, what `matches within` another intersects
  // that with (LRM 16.9.10). Where the other ends at the tick it begins at, as
  // `at_once` says, so does all that can go with it.
  auto Containing(const Matches& matches, bool at_once)
      -> std::optional<LaidSequenceId> {
    if (!matches.at_ticks.has_value() || (!matches.empty && at_once)) {
      return matches.at_ticks;
    }
    const hir::TickRange any{.min = 0, .max = std::nullopt};
    const LaidSequenceId to_any =
        Add(Concatenates{
            .head = matches.at_ticks,
            .to_tail = {},
            .tail = std::nullopt,
            .to_end = {WayOf(false, any)}});
    const LaidSequenceId from_any =
        Add(Concatenates{
            .head = std::nullopt,
            .to_tail = {WayOf(true, any)},
            .tail = to_any,
            .to_end = {}});
    return matches.empty ? Either(from_any, Ticks(any)) : from_any;
  }

  auto Throughout(hir::ExprId condition, std::optional<LaidSequenceId> sequence)
      -> std::optional<LaidSequenceId> {
    if (!sequence.has_value()) return sequence;
    return HoldingThroughout(Condition(condition), *sequence);
  }

  auto FirstOf(std::optional<LaidSequenceId> sequence)
      -> std::optional<LaidSequenceId> {
    if (!sequence.has_value() || MatchesAtOneTick(layout_, *sequence)) {
      return sequence;
    }
    return Add(MatchesFirst{.sequence = *sequence});
  }

  // The property `into`, which `instances` were entered through, the outermost
  // first: `(1, x = v) |-> into`, at the first tick of the clock `into` begins
  // at (LRM 16.13.7, F.4.3).
  auto Entered(
      std::span<const ToEnter> instances, Question question,
      hir::PropertyExprId into) -> LaidPropertyId {
    if (instances.empty()) return Property(question, into);
    const ToEnter& first = instances.front();
    const auto [entry, body] = Entering(
        body_->property_instantiations.Get(first.instantiation),
        first.arguments, first.site,
        [&] { return Entered(instances.subspan(1), question, into); });
    if (!entry.has_value()) return body;
    const hir::AssertionClockId begins_at =
        *hir::LeadingClocks(Trees(), into, scope_.clock).begin();
    return Add(
        Implies{
            .antecedent = Clocked(*entry, begins_at),
            .consequent = body,
            .strong = !HoldsWithNoTick(question, into)});
  }

  // What the property `id`, `question` being asked of it, comes to where the
  // clocks it begins at never tick.
  [[nodiscard]] auto HoldsWithNoTick(
      Question question, hir::PropertyExprId id) const -> bool {
    switch (question) {
      case Question::kHolds:
        return HoldsWithNoTick(id);
      case Question::kIsVacuous:
        return !IsNonvacuous(id, true);
    }
    throw InternalError("LayOutAttempts: unknown question");
  }
  [[nodiscard]] auto HoldsWithNoTick(hir::PropertyExprId id) const -> bool {
    const auto of = [this](hir::PropertyExprId operand) {
      return HoldsWithNoTick(operand);
    };
    return std::visit(
        Overloaded{
            [](const hir::PropertySequence& sequence) {
              return !IsStrong(sequence.strength);
            },
            [](const hir::PropertyImplication&) { return true; },
            [](const hir::PropertyFollowedBy&) { return false; },
            [&](const hir::PropertyNot& negation) {
              return !of(negation.operand);
            },
            [&](const hir::PropertyBinary& binary) {
              const bool lhs = of(binary.lhs);
              const bool rhs = of(binary.rhs);
              switch (binary.connective) {
                case hir::PropertyConnective::kAnd:
                  return lhs && rhs;
                case hir::PropertyConnective::kOr:
                  return lhs || rhs;
                case hir::PropertyConnective::kImplies:
                  return !lhs || rhs;
                case hir::PropertyConnective::kIff:
                  return lhs == rhs;
              }
              throw InternalError("LayOutAttempts: unknown connective");
            },
            [](const hir::PropertyConditional&) { return true; },
            [](const hir::PropertyCase&) { return true; },
            [](const hir::PropertyNextTime& next) {
              return !IsStrong(next.strength);
            },
            [](const hir::PropertyRange& range) {
              return !IsStrong(range.strength);
            },
            [](const hir::PropertyUntil& until) {
              return !IsStrong(until.strength);
            },
            [&](const hir::PropertyAbort& abort) { return of(abort.operand); },
            [&](const hir::PropertyInstance& instance) {
              return of(
                  body_->property_instantiations.Get(instance.instantiation)
                      .body);
            },
            [&](const hir::PropertyClocking& clocking) {
              return of(clocking.operand);
            }},
        body_->property_exprs.Get(id).data);
  }

  auto Property(Question question, hir::PropertyExprId id) -> LaidPropertyId {
    // A part with one clock to begin at enters what is around it for itself.
    if (!scope_.to_enter.empty() &&
        hir::LeadingClocks(Trees(), id, scope_.clock).size() == 1) {
      Scope inside = scope_;
      const std::vector<ToEnter> instances = std::exchange(inside.to_enter, {});
      return InScope(inside, [&] { return Entered(instances, question, id); });
    }
    const diag::FailureContext at(body_->property_exprs.Get(id).span);
    switch (question) {
      case Question::kHolds:
        return Holds(id);
      case Question::kIsVacuous:
        return IsVacuous(id);
    }
    throw InternalError("LayOutAttempts: unknown question");
  }

  // The property the conditions of `conditional` select, `question` being asked
  // of it.
  auto Selected(Question question, const hir::PropertyConditional& conditional)
      -> LaidPropertyId {
    return FromTick(scope_.clock, false, [&] {
      Selects selects;
      selects.arms.push_back(
          Selects::Arm{
              .condition = Condition(conditional.condition),
              .property = Property(question, conditional.then_property)});
      if (conditional.else_property.has_value()) {
        selects.otherwise = Property(question, *conditional.else_property);
      }
      return Add(std::move(selects));
    });
  }
  auto Selected(Question question, const hir::PropertyCase& selection)
      -> LaidPropertyId {
    return FromTick(scope_.clock, false, [&] {
      Selects selects;
      for (const hir::PropertyCaseItem& item : selection.items) {
        selects.arms.push_back(
            Selects::Arm{
                .condition = Condition(
                    CaseItemCondition{
                        .subject = selection.subject, .labels = item.labels}),
                .property = Property(question, item.property)});
      }
      if (selection.default_property.has_value()) {
        selects.otherwise = Property(question, *selection.default_property);
      }
      return Add(std::move(selects));
    });
  }

  // The instance `id` of a declared property, `question` being asked of it.
  auto Entering(
      Question question, hir::PropertyExprId id,
      const hir::PropertyInstance& instance) -> LaidPropertyId {
    const SettingSite site = SiteAt(id, SetWhen::kEntered);
    if (recursion_.entered.contains(instance.instantiation)) {
      return EnteringAgain(question, id, instance, site);
    }
    const std::set<hir::PropertyInstantiationId> again =
        EnteredAgainWith(*body_, instance.instantiation);
    if (!again.empty()) {
      return WithRecursion(
          again, [&] { return EnteringAgain(question, id, instance, site); });
    }
    Scope inside = scope_;
    inside.path = site.path;
    inside.to_enter.push_back(
        ToEnter{
            .instantiation = instance.instantiation,
            .arguments = instance.arguments,
            .site = site});
    return InScope(inside, [&] {
      return Property(
          question,
          body_->property_instantiations.Get(instance.instantiation).body);
    });
  }

  auto Holds(hir::PropertyExprId id) -> LaidPropertyId {
    constexpr Question kHolds = Question::kHolds;
    return std::visit(
        Overloaded{
            [&](const hir::PropertySequence& sequence) {
              return Matched(sequence.sequence, IsStrong(sequence.strength));
            },
            [&](const hir::PropertyImplication& implication) {
              return Implied(
                  implication, PartOf(kHolds, implication.consequent).rest);
            },
            // `s #-# p` is `not (s |-> not p)` (LRM 16.12.9).
            [&](const hir::PropertyFollowedBy& followed) {
              const Part consequent = PartOf(kHolds, followed.consequent);
              return Lay(Not(PartOf(
                  false, EntersAgain(consequent), [this, followed, consequent] {
                    return Implied(followed, RestOf(Not(consequent)));
                  })));
            },
            [&](const hir::PropertyNot& negation) {
              return Lay(Not(PartOf(kHolds, negation.operand)));
            },
            [&](const hir::PropertyBinary& binary) { return Binary(binary); },
            [&](const hir::PropertyConditional& conditional) {
              return Selected(kHolds, conditional);
            },
            [&](const hir::PropertyCase& selection) {
              return Selected(kHolds, selection);
            },
            [&](const hir::PropertyNextTime& next) {
              return AtEachTick(
                  hir::TickRange{.min = next.count, .max = next.count},
                  IsStrong(next.strength), PartOf(kHolds, next.operand).rest);
            },
            [&](const hir::PropertyRange& range) {
              const Part operand = PartOf(kHolds, range.operand);
              const bool strong = IsStrong(range.strength);
              if (!Decides(range.op)) {
                return AtEachTick(range.range, strong, operand.rest);
              }
              // Some tick where it holds is not every one where it does not
              // (Annex F.3.4.3.9).
              return Lay(Not(PartOf(
                  false, EntersAgain(operand), [this, range, strong, operand] {
                    return AtEachTick(
                        range.range, !strong, RestOf(Not(operand)));
                  })));
            },
            [&](const hir::PropertyUntil& until) { return UntilOf(until); },
            [&](const hir::PropertyAbort& abort) {
              // A condition reading nothing is settled before any tick.
              if (!abort.synchronous &&
                  (!abort.sensitivity.empty() ||
                   !hir::ReadsStorageOnly(
                       *unit_, body_->code.exprs, abort.condition))) {
                std::ranges::copy_if(
                    abort.sensitivity,
                    std::back_inserter(layout_.read_between_ticks),
                    [&](const hir::StaticPrefix& read) {
                      return !std::ranges::contains(
                          layout_.read_between_ticks, read);
                    });
                layout_.aborts_between_ticks = true;
                layout_.evaluates_between_ticks = true;
              }
              return LayOrBegin(
                  Aborted(abort, abort.outcome, PartOf(kHolds, abort.operand)));
            },
            [&](const hir::PropertyInstance& instance) {
              return Entering(kHolds, id, instance);
            },
            [&](const hir::PropertyClocking& clocking) {
              return Under(clocking.clock, [&] {
                return Property(kHolds, clocking.operand);
              });
            }},
        body_->property_exprs.Get(id).data);
  }

  // `operand`, which comes to `outcome` where the condition of `abort` holds
  // before it has an answer.
  auto Aborted(
      const hir::PropertyAbort& abort, hir::AbortOutcome outcome,
      const Part& operand) -> Part {
    return PartOf(false, EntersAgain(operand), [this, abort, outcome, operand] {
      return AbortsOf(abort, outcome, operand);
    });
  }
  auto AbortsOf(
      const hir::PropertyAbort& abort, hir::AbortOutcome outcome,
      const Part& aborted) -> LaidPropertyId {
    const bool over_needs = EntersAgain(aborted);
    const LaidPropertyId operand = Lay(aborted);
    const LaidPropertyId aborts =
        Add(Aborts{
            .condition = Condition(abort.condition),
            .operand = operand,
            .accept = Accepts(outcome),
            .only_at =
                abort.synchronous ? std::optional(scope_.clock) : std::nullopt,
            .over_needs = over_needs,
            .aborted = Word(),
            .waiting =
                AnswersAtOnce(operand) ? std::nullopt : std::optional(Word())});
    LaidTable& table = layout_.tables[table_.value];
    table.aborts.push_back(aborts);
    if (over_needs) {
      std::ranges::copy(
          std::get<Aborts>(layout_.properties.Get(aborts)).condition.reads,
          std::back_inserter(table.read_throughout));
    }
    return aborts;
  }

  // Whether the property `id` enters again one being laid out.
  [[nodiscard]] auto EntersAgain(hir::PropertyExprId id) const -> bool {
    return Instantiates(*body_, id, recursion_.entered);
  }
  [[nodiscard]] auto EntersAgain(const Part& part) const -> bool {
    return continuations_[part.rest.value].enters_again;
  }

  // What the property `operand` comes to, `question` being asked of it.
  auto PartOf(Question question, hir::PropertyExprId operand) -> Part {
    // Parts under different clocks answer at different steps.
    const bool at_one_step =
        hir::ClocksRead(Trees(), operand, scope_.clock).size() <= 1;
    return PartOf(
        at_one_step && AnswersWhereItBegins(operand), EntersAgain(operand),
        [this, question, operand] { return Property(question, operand); });
  }
  template <typename Lays>
  auto PartOf(bool joins, bool enters_again, const Lays& lays) -> Part {
    const ContinuationId rest =
        ContinuationOf(joins, [lays](ContinuationId) { return lays(); });
    continuations_[rest.value].enters_again = enters_again;
    return Part{.rest = rest};
  }

  static auto Not(Part part) -> Part {
    part.denied = !part.denied;
    return part;
  }
  auto And(const Part& lhs, const Part& rhs) -> Part {
    return PartOf(
        false, EntersAgain(lhs) || EntersAgain(rhs), [this, lhs, rhs] {
          const LaidPropertyId first = Lay(lhs);
          return Add(BothHold{.lhs = first, .rhs = Lay(rhs)});
        });
  }
  auto Or(const Part& lhs, const Part& rhs) -> Part {
    if (EntersAgain(lhs) || EntersAgain(rhs)) {
      return Not(And(Not(lhs), Not(rhs)));
    }
    return PartOf(false, false, [this, lhs, rhs] {
      const LaidPropertyId first = Lay(lhs);
      return Add(EitherHolds{.lhs = first, .rhs = Lay(rhs)});
    });
  }
  auto Iff(const Part& lhs, const Part& rhs) -> Part {
    if (!EntersAgain(lhs) && !EntersAgain(rhs)) {
      return PartOf(false, false, [this, lhs, rhs] {
        BothAgree agree{.lhs = Lay(lhs), .rhs = Lay(rhs), .held = {}};
        if (!AnswersAtOnce(agree.lhs) || !AnswersAtOnce(agree.rhs)) {
          agree.held = Word();
        }
        return Add(agree);
      });
    }
    // Each side is one evaluation, needed to hold by the one and to fail by the
    // other.
    const auto only = [this](const Part& holds, const Part& fails) {
      return PartOf(false, true, [this, holds, fails] {
        const LaidPropertyId held = Begun(holds);
        return Add(BothHold{.lhs = held, .rhs = Begun(Not(fails))});
      });
    };
    return And(Not(only(lhs, rhs)), Not(only(rhs, lhs)));
  }
  // `part and not part`, which has no answer until `part` has one and fails
  // then.
  auto Unanswered(const Part& part) -> Part {
    return PartOf(false, EntersAgain(part), [this, part] {
      const LaidPropertyId holds = LayOrBegin(part);
      return Add(BothHold{.lhs = holds, .rhs = LayOrBegin(Not(part))});
    });
  }

  // `part` where an evaluation comes to it, as part of what that evaluates. An
  // evaluation that needs others can be waited for only whole, so where it
  // enters again what is to fail is another.
  auto Lay(const Part& part) -> LaidPropertyId {
    if (part.denied && EntersAgain(part)) return Begun(part);
    const LaidPropertyId laid = LayHere(part.rest);
    return part.denied ? Add(Negates{.operand = laid}) : laid;
  }
  // `part` as part of what an evaluation that comes to it evaluates, or as
  // another where it enters again, so that all who come to it need the one.
  auto LayOrBegin(const Part& part) -> LaidPropertyId {
    return EntersAgain(part) ? Begun(part) : Lay(part);
  }
  // `part` as another evaluation of a table whose evaluations need one another.
  auto Begun(const Part& part) -> LaidPropertyId {
    return BeginContinuation(
        part.rest, {}, NeededOutcome{.holds = !part.denied});
  }
  // `part` as what follows a point of a sequence.
  auto RestOf(const Part& part) -> ContinuationId {
    if (!part.denied) return part.rest;
    return PartOf(
               continuations_[part.rest.value].joins, EntersAgain(part),
               [this, part] { return Lay(part); })
        .rest;
  }
  // `1 |=> part`, another evaluation being what `part` is.
  auto AfterOne(bool strong, const Part& part) -> LaidPropertyId {
    const ContinuationId begun =
        ContinuationOf([this, part](ContinuationId) { return Begun(part); });
    return Implied(Ticks(kNextTick), strong, begun);
  }

  // `holds until_with ends`, which is `holds and (ends or 1 |=> itself)`, begun
  // again a tick later as a recursive property is (LRM 16.12.17). Where `more`
  // is there, it is over with the tick that many after its first.
  auto UntilWith(
      const Part& holds, const Part& ends, bool strong,
      std::optional<std::uint32_t> more) -> Part {
    if (!more.has_value()) {
      return UntilWith(holds, [this, ends, strong](ContinuationId self) {
        const LaidPropertyId not_yet = Lay(Not(ends));
        const LaidPropertyId later = AfterOne(!strong, Not(Part{.rest = self}));
        return Add(BothHold{.lhs = not_yet, .rhs = later});
      });
    }
    const RepetitionCountId done{counts_++};
    const BindingId binding = Bind(done);
    const Part counted = UntilWith(
        holds, [this, ends, strong, more, done, binding](ContinuationId self) {
          const ContinuationId next =
              GoingOnAt(self, [this, more, done, binding](Arguments& given) {
                given.reads.push_back(Reads(binding));
                given.given.insert(binding);
                given.runs.emplace_back(
                    CountsRepetition{.count = done, .most = *more});
              });
          LaidCondition is_last{
              .test = CountReaches{.count = done, .least = *more},
              .reads = {Reads(binding)}};
          const LaidPropertyId over = Never();
          const LaidPropertyId not_yet = Lay(Not(ends));
          const LaidPropertyId later =
              AfterOne(!strong, Not(Part{.rest = next}));
          return Add(
              Selects{
                  .arms = {Selects::Arm{
                      .condition = std::move(is_last), .property = over}},
                  .otherwise = Add(BothHold{.lhs = not_yet, .rhs = later})});
        });
    const ContinuationId first =
        GoingOnAt(counted.rest, [done, binding](Arguments& given) {
          given.runs.emplace_back(StartsCount{.count = done});
          given.given.insert(binding);
        });
    return Part{.rest = first};
  }
  // `holds and not goes_on`, `goes_on` being handed the whole.
  template <typename GoesOn>
  auto UntilWith(const Part& holds, const GoesOn& goes_on) -> Part {
    const ContinuationId whole =
        ContinuationOf(false, [this, holds, goes_on](ContinuationId self) {
          const Part going_on =
              PartOf(false, true, [goes_on, self] { return goes_on(self); });
          return Lay(And(holds, Not(going_on)));
        });
    continuations_[whole.value].enters_again = true;
    return Part{.rest = whole};
  }
  // `whole`, which begins itself again a tick later, in a table of its own
  // unless it `enters_again` a property being laid out.
  auto Recurring(bool enters_again, const Part& whole) -> LaidPropertyId {
    if (enters_again) return Begun(whole);
    const LaidPropertyId laid =
        WithRecursion({}, [&] { return Begun(Part{.rest = whole.rest}); });
    return whole.denied ? Add(Negates{.operand = laid}) : laid;
  }

  // Whether an attempt of the property `id` is nonvacuous whatever comes, as
  // one that begins a sequence is (LRM 16.14.8), `no_tick` having the clocks it
  // begins at never tick.
  [[nodiscard]] auto IsNonvacuous(hir::PropertyExprId id, bool no_tick) const
      -> bool {
    const auto of = [&](hir::PropertyExprId operand) {
      return IsNonvacuous(operand, no_tick);
    };
    return std::visit(
        Overloaded{
            [](const hir::PropertySequence&) { return true; },
            [](const hir::PropertyImplication&) { return false; },
            [](const hir::PropertyFollowedBy&) { return false; },
            [&](const hir::PropertyNot& negation) {
              return of(negation.operand);
            },
            [&](const hir::PropertyBinary& binary) {
              if (binary.connective != hir::PropertyConnective::kImplies) {
                return of(binary.lhs) || of(binary.rhs);
              }
              return no_tick && of(binary.lhs) && of(binary.rhs) &&
                     HoldsWithNoTick(binary.lhs);
            },
            [](const hir::PropertyConditional&) { return false; },
            [](const hir::PropertyCase&) { return false; },
            [](const hir::PropertyNextTime&) { return false; },
            [](const hir::PropertyRange&) { return false; },
            [](const hir::PropertyUntil&) { return false; },
            [&](const hir::PropertyAbort& abort) {
              return no_tick && of(abort.operand);
            },
            [&](const hir::PropertyInstance& instance) {
              return of(
                  body_->property_instantiations.Get(instance.instantiation)
                      .body);
            },
            [&](const hir::PropertyClocking& clocking) {
              return of(clocking.operand);
            }},
        body_->property_exprs.Get(id).data);
  }

  // Whether an attempt of the property `id` is vacuous so far, by the rule
  // LRM 16.14.8 has for each operator. Where no sequence begins it holds, so it
  // is weak throughout, and an operator that chooses which of its operands
  // decide the property chooses alike here.
  auto IsVacuous(hir::PropertyExprId id) -> LaidPropertyId {
    if (IsNonvacuous(id, false)) return Never();
    constexpr Question kHolds = Question::kHolds;
    constexpr Question kIsVacuous = Question::kIsVacuous;
    return std::visit(
        Overloaded{
            [&](const hir::PropertySequence&) { return Never(); },
            [&](const hir::PropertyImplication& implication) {
              return Implied(
                  implication, PartOf(kIsVacuous, implication.consequent).rest);
            },
            [&](const hir::PropertyFollowedBy& followed) {
              return Implied(
                  followed, PartOf(kIsVacuous, followed.consequent).rest);
            },
            [&](const hir::PropertyNot& negation) {
              return Property(kIsVacuous, negation.operand);
            },
            [&](const hir::PropertyBinary& binary) {
              const Part lhs = PartOf(kIsVacuous, binary.lhs);
              const Part rhs = PartOf(kIsVacuous, binary.rhs);
              if (binary.connective != hir::PropertyConnective::kImplies) {
                return Lay(And(lhs, rhs));
              }
              return Lay(Or(Not(PartOf(kHolds, binary.lhs)), Or(lhs, rhs)));
            },
            [&](const hir::PropertyConditional& conditional) {
              return Selected(kIsVacuous, conditional);
            },
            [&](const hir::PropertyCase& selection) {
              return Selected(kIsVacuous, selection);
            },
            [&](const hir::PropertyNextTime& next) {
              return AtEachTick(
                  hir::TickRange{.min = next.count, .max = next.count}, false,
                  PartOf(kIsVacuous, next.operand).rest);
            },
            [&](const hir::PropertyRange& range) {
              return IsVacuousOver(range);
            },
            [&](const hir::PropertyUntil& until) {
              const Part lhs = PartOf(kIsVacuous, until.lhs);
              const Part holds = until.overlapping
                                     ? lhs
                                     : And(lhs, PartOf(kIsVacuous, until.rhs));
              const bool at_once =
                  IsNonvacuous(until.lhs, false) ||
                  (!until.overlapping && IsNonvacuous(until.rhs, false));
              return FromTick(scope_.clock, false, [&] {
                if (at_once) return Never();
                const Part ends = Or(
                    Not(PartOf(kHolds, until.lhs)), PartOf(kHolds, until.rhs));
                return Recurring(
                    EntersAgain(ends), UntilWith(holds, ends, false, {}));
              });
            },
            // An attempt the abort ends is vacuous whatever of the operand was
            // nonvacuous by then, and the condition ends nothing once the
            // operand has its answer.
            [&](const hir::PropertyAbort& abort) {
              const Part ended = Aborted(
                  abort, hir::AbortOutcome::kAccept,
                  Unanswered(PartOf(kHolds, abort.operand)));
              return Lay(Or(PartOf(kIsVacuous, abort.operand), ended));
            },
            [&](const hir::PropertyInstance& instance) {
              return Entering(kIsVacuous, id, instance);
            },
            [&](const hir::PropertyClocking& clocking) {
              return Under(clocking.clock, [&] {
                return Property(kIsVacuous, clocking.operand);
              });
            }},
        body_->property_exprs.Get(id).data);
  }
  // The same of a range of ticks: the attempt of the operand at each of them
  // counts, up to the first that decides the whole.
  auto IsVacuousOver(const hir::PropertyRange& range) -> LaidPropertyId {
    const hir::TickRange first{.min = range.range.min, .max = range.range.min};
    const Part vacuous = PartOf(Question::kIsVacuous, range.operand);
    if (range.range == first || IsNonvacuous(range.operand, false)) {
      return AtEachTick(first, false, vacuous.rest);
    }
    const Part holds = PartOf(Question::kHolds, range.operand);
    const Part whole = UntilWith(
        vacuous, Decides(range.op) ? holds : Not(holds), false,
        range.range.max.has_value()
            ? std::optional(*range.range.max - range.range.min)
            : std::nullopt);
    const bool enters_again = EntersAgain(range.operand);
    const Part from_first = PartOf(
        false, enters_again,
        [this, enters_again, whole] { return Recurring(enters_again, whole); });
    return Implied(Ticks(first), false, from_first.rest);
  }
  // Whether a range of `op` is decided where its operand holds, rather than
  // where it fails.
  static auto Decides(hir::PropertyRangeOperator op) -> bool {
    switch (op) {
      case hir::PropertyRangeOperator::kAlways:
        return false;
      case hir::PropertyRangeOperator::kEventually:
        return true;
    }
    throw InternalError("LayOutAttempts: unknown range operator");
  }

  auto UntilOf(const hir::PropertyUntil& until) -> LaidPropertyId {
    const bool strong = IsStrong(until.strength);
    const bool enters_again = EntersAgain(until.lhs) || EntersAgain(until.rhs);
    if (!enters_again && ReadsOnlyInForce(until.lhs) &&
        ReadsOnlyInForce(until.rhs) && AnswersWhereItBegins(until.lhs) &&
        AnswersWhereItBegins(until.rhs)) {
      const auto asked = [&](hir::PropertyExprId operand) {
        return Beginning(false, [&] {
          return ComingAt(scope_.clock, [&] {
            return Property(Question::kHolds, operand);
          });
        });
      };
      const LaidPropertyId lhs = asked(until.lhs);
      const LaidPropertyId rhs = asked(until.rhs);
      if (!AnswersAtOnce(lhs) || !AnswersAtOnce(rhs)) {
        throw InternalError(
            "LayOutAttempts: an operand of until waits past its own tick");
      }
      return Add(
          Until{
              .lhs = lhs,
              .rhs = rhs,
              .clock = scope_.clock,
              .again = Word(),
              .strong = strong,
              .overlapping = until.overlapping});
    }
    // `p until q` is `not ((not q) until_with (not p))`.
    return FromTick(scope_.clock, strong, [&] {
      const Part lhs = PartOf(Question::kHolds, until.lhs);
      const Part rhs = PartOf(Question::kHolds, until.rhs);
      return Recurring(
          enters_again, until.overlapping
                            ? UntilWith(lhs, rhs, strong, {})
                            : Not(UntilWith(Not(rhs), Not(lhs), !strong, {})));
    });
  }

  // The instance `id` of a recursive property whose body begins at several
  // clocks: another evaluation of its body, which has the values its arguments
  // read until each part sets the variables it declares, at a clock of its own
  // (LRM 16.13.7).
  auto EnteredByItsParts(
      Question question, hir::PropertyExprId id,
      const hir::PropertyInstance& instance, const SettingSite& site)
      -> LaidPropertyId {
    const std::tuple as{question, id, scope_.clock};
    if (!recursion_.bodies_of_entries.contains(as)) {
      Scope inside = scope_;
      inside.path = site.path;
      inside.to_enter.push_back(
          ToEnter{
              .instantiation = instance.instantiation,
              .arguments = instance.arguments,
              .site = site});
      for (auto& [var, binding] : inside.value_of) {
        binding = Bind(bindings_[binding.value].source);
      }
      std::map<hir::ProceduralVarId, BindingId> around = inside.value_of;
      const hir::PropertyExprId body =
          body_->property_instantiations.Get(instance.instantiation).body;
      const ContinuationId laid = InScope(inside, [&] {
        return ContinuationOf(false, [this, question, body](ContinuationId) {
          return Property(question, body);
        });
      });
      recursion_.bodies_of_entries.emplace(
          as, BodyOfEntry{.rest = laid, .around = std::move(around)});
    }
    const BodyOfEntry& body = recursion_.bodies_of_entries.at(as);
    Arguments arguments;
    for (const auto& [var, binding] : body.around) {
      arguments.taken_as.emplace(binding, scope_.value_of.at(var));
    }
    return BeginContinuation(body.rest, std::move(arguments));
  }

  // The instance `id`, at `site`, of a recursive property: another evaluation
  // of its body, which each entry goes on at with values of its own for the
  // variables it declares.
  auto EnteringAgain(
      Question question, hir::PropertyExprId id,
      const hir::PropertyInstance& instance, const SettingSite& site)
      -> LaidPropertyId {
    const hir::PropertyInstantiation& entered =
        body_->property_instantiations.Get(instance.instantiation);
    const std::set<hir::AssertionClockId> begins_at =
        hir::LeadingClocks(Trees(), entered.body, scope_.clock);
    if (!entered.locals.empty() && begins_at.size() > 1) {
      return EnteredByItsParts(question, id, instance, site);
    }
    std::vector<ValueUseId> actuals =
        ReadsOf(uses_.Of(instance.arguments).reads);
    const std::tuple as{question, instance.instantiation, scope_.clock};
    if (!recursion_.bodies.contains(as)) {
      const ContinuationId laid = Inside(entered, site, [&] {
        return ContinuationOf(
            false, [this, question, &entered](ContinuationId) {
              return Property(question, entered.body);
            });
      });
      recursion_.bodies.emplace(as, laid);
    }
    const ContinuationId body = recursion_.bodies.at(as);
    const Scope inside = continuations_[body.value].scope;
    const ContinuationId begins = InScope(inside, [&] {
      return GoingOnAt(body, [&](Arguments& arguments) {
        Entry entry = EntryOf(entered, instance.arguments, false);
        if (!entry.sets.empty()) {
          arguments.reads = std::move(actuals);
          Give(arguments, std::move(entry.run), {}, entry.sets);
        }
        if (!entered.initializers.empty()) {
          Give(arguments, Assignments(entered.initializers), site);
        }
      });
    });
    if (entered.locals.empty()) return BeginContinuation(begins, {});
    return FromTick(
        *begins_at.begin(), !HoldsWithNoTick(question, entered.body),
        [&] { return BeginContinuation(begins, {}); });
  }

  static auto Accepts(hir::AbortOutcome outcome) -> bool {
    switch (outcome) {
      case hir::AbortOutcome::kAccept:
        return true;
      case hir::AbortOutcome::kReject:
        return false;
    }
    throw InternalError("LayOutAttempts: unknown abort outcome");
  }

  auto Binary(const hir::PropertyBinary& binary) -> LaidPropertyId {
    const Part lhs = PartOf(Question::kHolds, binary.lhs);
    const Part rhs = PartOf(Question::kHolds, binary.rhs);
    switch (binary.connective) {
      case hir::PropertyConnective::kAnd:
        return Lay(And(lhs, rhs));
      case hir::PropertyConnective::kOr:
        return Lay(Or(lhs, rhs));
      case hir::PropertyConnective::kImplies:
        return Lay(Or(Not(lhs), rhs));
      case hir::PropertyConnective::kIff:
        return Lay(Iff(lhs, rhs));
    }
    throw InternalError("LayOutAttempts: unknown connective");
  }

  // Where the consequent of `s |-> p` begins, and of `s |=> p`, which is
  // `(s ##1 1) |-> p` where an empty match of `s` begins the consequent where
  // the implication begins (LRM 16.12.7).
  auto AntecedentOf(hir::SequenceExprId id, hir::ConsequentStart start)
      -> LaidSequenceId {
    const Matches antecedent = Sequence(id);
    switch (start) {
      case hir::ConsequentStart::kSameTick:
        return AtTicks(antecedent.at_ticks);
      case hir::ConsequentStart::kNextTick: {
        Concatenates moved{
            .head = antecedent.at_ticks,
            .to_tail = {},
            .tail = std::nullopt,
            .to_end = {}};
        if (antecedent.at_ticks.has_value()) {
          moved.to_end.push_back(WayOf(false, kNextTick));
        }
        if (antecedent.empty) moved.to_end.push_back(WayOf(true, kNoTicks));
        return Add(std::move(moved));
      }
    }
    throw InternalError("LayOutAttempts: unknown consequent start");
  }

  // `begins |-> consequent`, whose evaluations are in a table of their own
  // where an attempt can begin it at several ticks and wait for each past the
  // next.
  auto Implied(LaidSequenceId begins, bool strong, ContinuationId consequent)
      -> LaidPropertyId {
    const bool once = begins_once_ && MatchesAtOneTick(layout_, begins);
    const Continuation& begun = continuations_[consequent.value];
    if (!once && !begun.joins && !begun.enters_again) {
      return WithContinuationsApart(
          strong, [&] { return Leads(begins, consequent); });
    }
    const bool strong_around = std::exchange(strong_, strong);
    const LaidPropertyId implied = Leads(begins, consequent);
    strong_ = strong_around;
    return implied;
  }

  // Where an operand names a clock, the tick `|=>` and `#=#` move by is over at
  // the next step, as the delay between two clocks is (Annex F.3.4.3.3).
  [[nodiscard]] auto StartsAtNextStep(const auto& pair) const -> bool {
    return pair.start == hir::ConsequentStart::kNextTick &&
           (hir::NamesClock(Trees(), pair.antecedent) ||
            hir::NamesClock(Trees(), pair.consequent));
  }
  // The implication `pair` is, or is made of (LRM 16.12.7, 16.12.9), of the
  // consequent `consequent`.
  auto Implied(const auto& pair, ContinuationId consequent) -> LaidPropertyId {
    const hir::SequenceExprId antecedent = pair.antecedent;
    const bool can_be_empty = CanMatchEmpty(*body_, antecedent);
    const bool at_next_step = StartsAtNextStep(pair);
    if (!TakesApart(antecedent) && !(at_next_step && can_be_empty)) {
      return Under(*OnlyClockOf(antecedent), [&] {
        if (at_next_step) {
          return Implied(
              AntecedentOf(antecedent, hir::ConsequentStart::kSameTick), false,
              NextStep(consequent));
        }
        return Implied(AntecedentOf(antecedent, pair.start), false, consequent);
      });
    }
    const auto lay = [&] {
      switch (pair.start) {
        case hir::ConsequentStart::kSameTick:
          return Following(antecedent, consequent, std::nullopt);
        case hir::ConsequentStart::kNextTick: {
          const ContinuationId begun =
              can_be_empty ? Joined(consequent) : consequent;
          const ContinuationId moved =
              at_next_step ? NextStep(begun)
                           : ContinuationOf([this, begun](ContinuationId) {
                               return LeadsAfter(kNextTick, begun);
                             });
          return Following(antecedent, moved, begun);
        }
      }
      throw InternalError("LayOutAttempts: unknown consequent start");
    };
    if (!continuations_[consequent.value].enters_again) {
      return WithContinuationsApart(false, lay);
    }
    const bool strong_around = std::exchange(strong_, false);
    const LaidPropertyId implied = lay();
    strong_ = strong_around;
    return implied;
  }

  // `operand` from every tick of `range`.
  auto AtEachTick(
      const hir::TickRange& range, bool strong, ContinuationId operand)
      -> LaidPropertyId {
    if (!continuations_[operand.value].enters_again || range.max.has_value()) {
      return Implied(Ticks(range), strong, operand);
    }
    const ContinuationId from_here =
        ContinuationOf(false, [this, operand, strong](ContinuationId self) {
          const LaidPropertyId here = BeginContinuation(operand, {});
          const LaidPropertyId later = AfterOne(strong, Part{.rest = self});
          return Add(BothHold{.lhs = here, .rhs = later});
        });
    continuations_[from_here.value].enters_again = true;
    return Implied(
        Ticks(hir::TickRange{.min = range.min, .max = range.min}), strong,
        from_here);
  }

  // A sequence as a property (LRM 16.12.2), an empty match being none. One with
  // continuations evaluated apart is `not (s |-> 0)`.
  auto Matched(hir::SequenceExprId id, bool strong) -> LaidPropertyId {
    if (!TakesApart(id)) {
      return Under(*OnlyClockOf(id), [&] {
        const LaidSequenceId sequence = AtTicks(Sequence(id).at_ticks);
        return Add(
            SequenceMatches{
                .matches = Clocked(sequence, scope_.clock), .strong = strong});
      });
    }
    const ContinuationId never =
        ContinuationOf([this](ContinuationId) { return Never(); });
    const LaidPropertyId unmatched = WithContinuationsApart(
        !strong, [&] { return Following(id, never, std::nullopt); });
    return Add(Negates{.operand = unmatched});
  }
  auto Never() -> LaidPropertyId {
    return Add(Negates{.operand = AllOf({})});
  }

  // Whether `id` answers at the tick it begins at.
  [[nodiscard]] auto AnswersAtOnce(LaidPropertyId id) const -> bool {
    const LaidProperty& property = layout_.properties.Get(id);
    const auto operands_do = [&] {
      return std::ranges::all_of(
          OperandsOf(property),
          [this](LaidPropertyId operand) { return AnswersAtOnce(operand); });
    };
    const auto over_at_once = [this](const ClockedSequence& clocked) {
      return !clocked.before.has_value() &&
             EndsAtOnce(layout_, clocked.sequence);
    };
    return std::visit(
        Overloaded{
            [&](const SequenceMatches& matches) {
              return over_at_once(matches.matches);
            },
            [&](const Implies& implies) {
              return over_at_once(implies.antecedent) && operands_do();
            },
            [](const AtNextStep&) { return false; },
            [&](const Negates&) { return operands_do(); },
            [&](const BothHold&) { return operands_do(); },
            [&](const EitherHolds&) { return operands_do(); },
            [&](const BothAgree&) { return operands_do(); },
            [&](const Selects&) { return operands_do(); },
            [](const Until&) { return false; },
            [&](const Aborts&) { return operands_do(); },
            [&](const Begins& begins) {
              return !layout_.begins[begins.begins.value].needs.has_value();
            },
            [](const Evaluated&) { return false; },
            [](const EndsMatch&) { return false; },
            [](const PairsMatches&) { return false; },
            [](const TakesFirst&) { return false; }},
        property);
  }

  // Whether an evaluation of `id` can come, before the run ends, to where no
  // match of it can end any more and none has.
  [[nodiscard]] auto CanStop(LaidSequenceId id) const -> bool {
    return std::visit(
        Overloaded{
            [](const MatchesWhere&) { return true; },
            [&](const Concatenates& parts) {
              const auto reached = [&](const Way& way) {
                return way.from_start || !CanStop(*parts.head);
              };
              const auto never_over = [](const Way& way) {
                return way.wait.has_value() &&
                       (std::holds_alternative<WaitFromNext>(*way.wait) ||
                        std::holds_alternative<WaitFrom>(*way.wait));
              };
              return std::ranges::none_of(parts.to_end, reached) &&
                     std::ranges::none_of(parts.to_tail, [&](const Way& way) {
                       return reached(way) &&
                              (never_over(way) || !CanStop(*parts.tail));
                     });
            },
            [](const MatchesThroughout&) { return true; },
            // Without a wait it is over once the condition holds a first time.
            [](const MatchesAtCount& at_count) {
              return !at_count.counted.has_value();
            },
            [&](const MatchesEither& either) {
              return CanStop(either.lhs) && CanStop(either.rhs);
            },
            [](const MatchesTogether&) { return true; },
            [&](const MatchesBoth& both) {
              return CanStop(both.lhs.sequence) || CanStop(both.rhs.sequence);
            },
            [&](const MatchesFirst& first) { return CanStop(first.sequence); },
            [&](const MatchesRepeatedly& repeats) {
              return CanStop(repeats.body);
            },
            [&](const MatchesEvaluated& evaluated) {
              const LaidTableId table = layout_.TableOf(evaluated.begins);
              return CanStop(layout_.SequenceOf(table).root);
            },
            [&](const MatchesRunning& running) {
              return CanStop(running.sequence);
            }},
        layout_.sequences.Get(id));
  }

  // What an evaluation of `id` can come to.
  [[nodiscard]] auto OutcomesOf(LaidPropertyId id) const -> Outcomes {
    const auto either = [this](const auto& pair) {
      return AnyOf(OutcomesOf(pair.lhs), OutcomesOf(pair.rhs));
    };
    return std::visit(
        Overloaded{
            [&](const SequenceMatches& matches) {
              return Outcomes{
                  .holds = true,
                  .fails = matches.strong || CanStop(matches.matches.sequence)};
            },
            [&](const Implies& implies) {
              Outcomes outcomes = OutcomesOf(implies.consequent);
              outcomes.holds = true;
              outcomes.fails = outcomes.fails || implies.strong;
              return outcomes;
            },
            [&](const AtNextStep& next) {
              return AnyOf(OutcomesOf(next.operand), OfBegun(next.strong));
            },
            [&](const Negates& negates) {
              Outcomes outcomes = OutcomesOf(negates.operand);
              std::swap(outcomes.holds, outcomes.fails);
              return outcomes;
            },
            [&](const BothHold& pair) { return either(pair); },
            [&](const EitherHolds& pair) { return either(pair); },
            [&](const BothAgree& agree) {
              const Outcomes lhs = OutcomesOf(agree.lhs);
              const Outcomes rhs = OutcomesOf(agree.rhs);
              return Outcomes{
                  .holds = (lhs.holds && rhs.holds) || (lhs.fails && rhs.fails),
                  .fails =
                      (lhs.holds && rhs.fails) || (lhs.fails && rhs.holds)};
            },
            [&](const Selects& selects) {
              Outcomes any = selects.otherwise.has_value()
                                 ? OutcomesOf(*selects.otherwise)
                                 : Outcomes{.holds = true, .fails = false};
              for (const Selects::Arm& arm : selects.arms) {
                any = AnyOf(any, OutcomesOf(arm.property));
              }
              return any;
            },
            [&](const Until& until) {
              const Outcomes lhs = OutcomesOf(until.lhs);
              const Outcomes rhs = OutcomesOf(until.rhs);
              return Outcomes{
                  .holds = !until.strong || rhs.holds,
                  .fails = until.strong || lhs.fails};
            },
            [&](const Aborts& aborts) {
              Outcomes outcomes = OutcomesOf(aborts.operand);
              outcomes.holds = outcomes.holds || aborts.accept;
              outcomes.fails = outcomes.fails || !aborts.accept;
              return outcomes;
            },
            [](const Begins&) { return OfBegun(false); },
            // One that began none holds.
            [&](const Evaluated& evaluated) {
              Outcomes outcomes =
                  OutcomesOf(layout_.PropertyOf(evaluated.table));
              outcomes.holds = true;
              return outcomes;
            },
            [](const EndsMatch&) { return OfBegun(false); },
            [](const PairsMatches& pairs) { return OfBegun(pairs.strong); },
            [](const TakesFirst& first) { return OfBegun(first.strong); }},
        layout_.properties.Get(id));
  }

  [[nodiscard]] auto OutcomesOf(const EvaluatesProperty& evaluates) const
      -> Outcomes {
    // One that needs others comes to what they have it come to.
    if (evaluates.needs) return Outcomes{.holds = true, .fails = true};
    Outcomes any;
    for (const EvaluatedFrom& place : evaluates.places) {
      any = AnyOf(any, OutcomesOf(place.property));
    }
    return any;
  }

  void KeepWhatIsReported(std::uint64_t acting) {
    const Outcomes outcomes = OutcomesOf(layout_.PropertyOf(kAttemptsTable));
    std::uint64_t possible = 0;
    if (outcomes.fails) possible |= support::kAssertionFails;
    if (outcomes.holds) possible |= support::kAssertionPassesNonvacuously;
    if (layout_.vacuity.has_value()) {
      possible |= support::kAssertionPassesVacuously;
    }
    layout_.reports = possible & acting;
    std::vector<std::uint64_t> reported;
    for (const std::uint64_t outcome :
         {support::kAssertionFails, support::kAssertionPassesNonvacuously,
          support::kAssertionPassesVacuously}) {
      if ((layout_.reports & outcome) != 0) reported.push_back(outcome);
    }
    // An attempt whose matches call a subroutine is in flight for that whether
    // or not a statement is allowed it.
    if (reported.size() > 1 || layout_.calls) {
      for (const std::uint64_t outcome : reported) {
        layout_.allowed.push_back(
            AllowedAttempts{.outcome = outcome, .word = Word()});
      }
    }
    for (LaidTable& table : layout_.tables | std::views::drop(1)) {
      auto* property = std::get_if<EvaluatesProperty>(&table.evaluates);
      if (property == nullptr) continue;
      property->told = ToldWords{
          .holds = WordOf(table),
          .fails = WordOf(table),
          .waits = WordOf(table),
          .would_hold = WordOf(table),
          .would_fail = WordOf(table)};
    }
  }

  const hir::CompilationUnit* unit_;
  const hir::ProceduralBody* body_;
  std::set<SettingSite> apart_;
  AttemptsLayout layout_;
  PropertyLocals locals_;
  PropertyLocalUses uses_;
  const std::optional<ProceduralInstances>* instances_;
  // The binding of each value an instance saves.
  std::vector<BindingId> saved_;
  std::vector<Binding> bindings_;
  std::map<std::tuple<LaidTableId, LaidPlaceId, BindingId>, KeptValueId>
      value_in_;
  // The binding of each value laid out, and where each setting written in the
  // source stands there.
  std::vector<BindingId> binding_of_;
  std::map<ValueDefId, SettingSite> site_of_;
  std::set<BindingId> written_in_part_;
  std::vector<Continuation> continuations_;
  Recursion recursion_;
  // Where each evaluation another begins is begun from.
  std::vector<BegunFrom> begun_from_;
  std::vector<FromMatches> from_matches_;
  // The table that runs the list a site has, given the bindings it reads.
  std::map<std::pair<SettingSite, std::set<BindingId>>, LaidTableId> lists_;
  // The settings, the count of a repetition one, that give a value to what
  // follows only where that is evaluated apart, none of which was laid out so.
  std::set<SettingSite> only_apart_;
  std::uint32_t counts_ = 0;
  // How many are done of each repetition that counts them.
  std::map<LaidRepetitionId, BindingId> counted_by_;
  // Whether something waits for the next step, whichever clock ticks there.
  bool waits_for_steps_;
  // The clock known to tick wherever anything is come to, which the only one is
  // where nothing waits for the next step.
  std::optional<hir::AssertionClockId> always_ticks_;
  // The clock known to tick where what is being laid out is come to.
  std::optional<hir::AssertionClockId> ticks_here_;
  // What names mean where the property is being laid out.
  Scope scope_;
  // The table what is being laid out is evaluated in, the place its evaluations
  // began from, and whether it begins at one tick at most for each of them.
  LaidTableId table_ = kAttemptsTable;
  LaidPlaceId place_{0};
  bool begins_once_ = true;
  // The table continuations are evaluated in, and whether one that could still
  // be begun as the run ends has the whole fail.
  LaidTableId continuations_in_ = kAttemptsTable;
  bool strong_ = false;
  // Whether a match calls the subroutines attached to it. It does once for each
  // attempt it is of, however many times the property is laid out.
  bool matches_call_ = true;
};

}  // namespace

auto LayOutAttempts(
    const hir::CompilationUnit& unit, const hir::ProceduralBody& body,
    const hir::PropertySpec& spec, std::uint64_t acting,
    const std::optional<ProceduralInstances>& instances) -> AttemptsLayout {
  std::set<SettingSite> apart;
  // An instance can mature after its leading clock has ticked in the time step,
  // so it begins at a step that is not a tick (LRM 16.14.6).
  bool waits_for_steps = instances.has_value();
  while (true) {
    LayoutBuilder builder(unit, body, apart, waits_for_steps, instances);
    builder.Lay(spec, acting);
    if (builder.WaitsForSteps() != waits_for_steps) {
      waits_for_steps = true;
      continue;
    }
    const std::set<SettingSite> found = builder.SettingsToTakeApart();
    if (found.empty()) return builder.Finish(acting);
    const std::size_t taken = apart.size();
    apart.insert(found.begin(), found.end());
    if (apart.size() == taken) {
      throw InternalError(
          "LayOutAttempts: a value read past another setting of it is so with "
          "what follows the setting evaluated apart");
    }
  }
}

auto OperandsOf(const LaidProperty& property) -> std::vector<LaidPropertyId> {
  using Operands = std::vector<LaidPropertyId>;
  const auto both = [](const auto& pair) {
    return Operands{pair.lhs, pair.rhs};
  };
  return std::visit(
      Overloaded{
          [](const SequenceMatches&) { return Operands{}; },
          [](const Implies& implies) { return Operands{implies.consequent}; },
          [](const AtNextStep& next) { return Operands{next.operand}; },
          [](const Negates& negates) { return Operands{negates.operand}; },
          [&](const BothHold& pair) { return both(pair); },
          [&](const EitherHolds& pair) { return both(pair); },
          [&](const BothAgree& pair) { return both(pair); },
          [](const Selects& selects) {
            Operands operands;
            for (const Selects::Arm& arm : selects.arms) {
              operands.push_back(arm.property);
            }
            if (selects.otherwise.has_value()) {
              operands.push_back(*selects.otherwise);
            }
            return operands;
          },
          [&](const Until& until) { return both(until); },
          [](const Aborts& aborts) { return Operands{aborts.operand}; },
          [](const Begins&) { return Operands{}; },
          [](const Evaluated&) { return Operands{}; },
          [](const EndsMatch&) { return Operands{}; },
          [](const PairsMatches& pairs) {
            return Operands{pairs.lhs.leads, pairs.rhs.leads};
          },
          [](const TakesFirst& first) { return Operands{first.of.leads}; }},
      property);
}

auto PartsOf(const AttemptsLayout& layout, LaidSequenceId sequence)
    -> std::vector<LaidSequenceId> {
  using Parts = std::vector<LaidSequenceId>;
  return std::visit(
      Overloaded{
          [](const MatchesWhere&) { return Parts{}; },
          [](const Concatenates& concatenates) {
            Parts parts;
            if (concatenates.head.has_value()) {
              parts.push_back(*concatenates.head);
            }
            if (concatenates.tail.has_value()) {
              parts.push_back(*concatenates.tail);
            }
            return parts;
          },
          [](const MatchesThroughout& throughout) {
            return Parts{throughout.sequence};
          },
          [](const MatchesAtCount&) { return Parts{}; },
          [](const MatchesEither& either) {
            return Parts{either.lhs, either.rhs};
          },
          [](const MatchesTogether& together) {
            return Parts{together.lhs, together.rhs};
          },
          [](const MatchesBoth& both) {
            return Parts{both.lhs.sequence, both.rhs.sequence};
          },
          [](const MatchesFirst& first) { return Parts{first.sequence}; },
          [](const MatchesRepeatedly& repeats) { return Parts{repeats.body}; },
          [&](const MatchesEvaluated& evaluated) {
            const LaidTableId table = layout.TableOf(evaluated.begins);
            return Parts{layout.SequenceOf(table).root};
          },
          [](const MatchesRunning& running) {
            return Parts{running.sequence};
          }},
      layout.sequences.Get(sequence));
}

auto CallsSubroutine(const AttemptsLayout& layout, LaidSequenceId sequence)
    -> bool {
  const auto* running =
      std::get_if<MatchesRunning>(&layout.sequences.Get(sequence));
  if (running != nullptr) {
    const auto* list = std::get_if<RunsMatchItems>(&running->action.run);
    if (list != nullptr && list->caller.has_value()) return true;
  }
  return std::ranges::any_of(
      PartsOf(layout, sequence),
      [&](LaidSequenceId part) { return CallsSubroutine(layout, part); });
}

auto EndsAtOnce(const AttemptsLayout& layout, LaidSequenceId sequence) -> bool {
  const auto ends = [&layout](std::optional<LaidSequenceId> part) {
    return !part.has_value() || EndsAtOnce(layout, *part);
  };
  const auto waits = [](const Way& way) { return way.wait.has_value(); };
  return std::visit(
      Overloaded{
          [](const MatchesWhere&) { return true; },
          [&](const Concatenates& parts) {
            return ends(parts.head) && ends(parts.tail) &&
                   std::ranges::none_of(parts.to_tail, waits) &&
                   std::ranges::none_of(parts.to_end, waits);
          },
          [&](const MatchesThroughout& throughout) {
            return ends(throughout.sequence);
          },
          [](const MatchesAtCount&) { return false; },
          [&](const MatchesEither& either) {
            return ends(either.lhs) && ends(either.rhs);
          },
          [&](const MatchesTogether& together) {
            return ends(together.lhs) && ends(together.rhs);
          },
          [&](const MatchesBoth& both) {
            return ends(both.lhs.sequence) && ends(both.rhs.sequence);
          },
          [&](const MatchesFirst& first) { return ends(first.sequence); },
          [](const MatchesRepeatedly&) { return false; },
          [](const MatchesEvaluated&) { return false; },
          [&](const MatchesRunning& running) {
            return ends(running.sequence);
          }},
      layout.sequences.Get(sequence));
}

auto MatchesAtOneTick(const AttemptsLayout& layout, LaidSequenceId sequence)
    -> bool {
  const auto part = [&layout](std::optional<LaidSequenceId> id) {
    return !id.has_value() || MatchesAtOneTick(layout, *id);
  };
  return std::visit(
      Overloaded{
          [](const MatchesWhere&) { return true; },
          [&](const Concatenates& parts) {
            const auto one = [&](const Way& way) {
              return !way.wait.has_value() ||
                     (!way.at_once && SpanOf(*way.wait).step == 0);
            };
            return parts.to_tail.size() + parts.to_end.size() <= 1 &&
                   std::ranges::all_of(parts.to_tail, one) &&
                   std::ranges::all_of(parts.to_end, one) && part(parts.head) &&
                   part(parts.tail);
          },
          [&](const MatchesThroughout& throughout) {
            return part(throughout.sequence);
          },
          [](const MatchesAtCount& at_count) {
            return !at_count.between.has_value() &&
                   SpanOf(*at_count.counted).step == 0;
          },
          // Two that each match at one tick may do so at two.
          [&](const MatchesEither& either) {
            return EndsAtOnce(layout, either.lhs) &&
                   EndsAtOnce(layout, either.rhs);
          },
          [&](const MatchesTogether& together) {
            return part(together.lhs) || part(together.rhs);
          },
          [&](const MatchesBoth& both) {
            return !both.lhs.empty && !both.rhs.empty &&
                   part(both.lhs.sequence) && part(both.rhs.sequence);
          },
          [](const MatchesFirst&) { return true; },
          [](const MatchesRepeatedly&) { return false; },
          [](const MatchesEvaluated&) { return false; },
          [&](const MatchesRunning& running) {
            return part(running.sequence);
          }},
      layout.sequences.Get(sequence));
}

auto OutcomesAtTraceEnd(const AttemptsLayout& layout) -> std::uint64_t {
  constexpr std::uint64_t kHolds = support::kAssertionPasses;
  constexpr std::uint64_t kFails = support::kAssertionFails;
  const auto of = [&](const auto& self, LaidPropertyId id) -> std::uint64_t {
    const auto unfinished = [](bool strong) -> std::uint64_t {
      if (strong) return kFails;
      return kHolds;
    };
    const auto opposite = [](std::uint64_t outcomes) {
      return ((outcomes & kFails) != 0 ? kHolds : 0) |
             ((outcomes & kHolds) != 0 ? kFails : 0);
    };
    return std::visit(
        Overloaded{
            [&](const SequenceMatches& matches) {
              return unfinished(matches.strong);
            },
            [&](const Implies& implies) {
              return unfinished(implies.strong) |
                     self(self, implies.consequent);
            },
            [&](const AtNextStep& next) {
              return unfinished(next.strong) | self(self, next.operand);
            },
            [&](const Negates& negates) {
              return opposite(self(self, negates.operand));
            },
            // One operand's answer before then did not decide the whole, so
            // what the other comes to then does.
            [&](const BothHold& both) {
              return self(self, both.lhs) | self(self, both.rhs);
            },
            [&](const EitherHolds& either) {
              return self(self, either.lhs) | self(self, either.rhs);
            },
            [](const BothAgree&) { return kHolds | kFails; },
            [&](const Selects& selects) {
              std::uint64_t outcomes = 0;
              for (const Selects::Arm& arm : selects.arms) {
                outcomes |= self(self, arm.property);
              }
              if (selects.otherwise.has_value()) {
                outcomes |= self(self, *selects.otherwise);
              }
              return outcomes;
            },
            [&](const Until& until) { return unfinished(until.strong); },
            [&](const Aborts& aborts) { return self(self, aborts.operand); },
            [](const Begins&) { return std::uint64_t{0}; },
            [&](const Evaluated& evaluated) {
              const EvaluatesProperty& evaluates =
                  layout.PropertyOf(evaluated.table);
              if (evaluates.needs) return kHolds | kFails;
              std::uint64_t outcomes = 0;
              for (const EvaluatedFrom& place : evaluates.places) {
                outcomes |= self(self, place.property);
              }
              return outcomes;
            },
            [](const EndsMatch&) { return std::uint64_t{0}; },
            [&](const PairsMatches& pairs) { return unfinished(pairs.strong); },
            [&](const TakesFirst& first) { return unfinished(first.strong); }},
        layout.properties.Get(id));
  };
  return of(of, layout.PropertyOf(kAttemptsTable).places.front().property) &
         layout.reports;
}

}  // namespace lyra::lowering::hir_to_mir
