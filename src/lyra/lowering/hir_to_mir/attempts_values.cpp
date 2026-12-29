#include "lyra/lowering/hir_to_mir/attempts_values.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <initializer_list>
#include <map>
#include <numeric>
#include <optional>
#include <set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/id_range.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

constexpr TickSpan kNone{.first = 0, .last = 0, .step = 0};
constexpr TickSpan kNext{.first = 1, .last = 1, .step = 0};
constexpr TickSpan kAny{.first = 0, .last = std::nullopt, .step = 1};

auto Between(std::uint64_t first, std::optional<std::uint64_t> last)
    -> TickSpan {
  return TickSpan{
      .first = first,
      .last = last,
      .step = last == first ? std::uint64_t{0} : std::uint64_t{1}};
}

// The least and the most of two bounds, no bound being past every one.
auto Lesser(std::optional<std::uint64_t> lhs, std::optional<std::uint64_t> rhs)
    -> std::optional<std::uint64_t> {
  if (!lhs.has_value()) return rhs;
  if (!rhs.has_value()) return lhs;
  return std::min(*lhs, *rhs);
}
auto Greater(std::optional<std::uint64_t> lhs, std::optional<std::uint64_t> rhs)
    -> std::optional<std::uint64_t> {
  if (!lhs.has_value() || !rhs.has_value()) return std::nullopt;
  return std::max(*lhs, *rhs);
}

auto Distance(std::uint64_t lhs, std::uint64_t rhs) -> std::uint64_t {
  return lhs > rhs ? lhs - rhs : rhs - lhs;
}

auto After(const TickSpan& lhs, const TickSpan& rhs) -> TickSpan {
  return TickSpan{
      .first = lhs.first + rhs.first,
      .last = lhs.last.has_value() && rhs.last.has_value()
                  ? std::optional(*lhs.last + *rhs.last)
                  : std::nullopt,
      .step = std::gcd(lhs.step, rhs.step)};
}

auto EitherOf(const TickSpan& lhs, const TickSpan& rhs) -> TickSpan {
  return TickSpan{
      .first = std::min(lhs.first, rhs.first),
      .last = Greater(lhs.last, rhs.last),
      .step = std::gcd(
          std::gcd(lhs.step, rhs.step), Distance(lhs.first, rhs.first))};
}

auto LaterOf(const TickSpan& lhs, const TickSpan& rhs) -> TickSpan {
  if (lhs == rhs) return lhs;
  TickSpan later = EitherOf(lhs, rhs);
  later.first = std::max(lhs.first, rhs.first);
  if (later.last == later.first) later.step = 0;
  return later;
}

// The counts in both, as far as the sparser of the two tells them.
auto InBoth(const TickSpan& lhs, const TickSpan& rhs)
    -> std::optional<TickSpan> {
  const bool by_lhs = lhs.step == 0 || (rhs.step != 0 && lhs.step >= rhs.step);
  const TickSpan& sparser = by_lhs ? lhs : rhs;
  const std::uint64_t least = std::max(lhs.first, rhs.first);
  const std::optional<std::uint64_t> last = Lesser(lhs.last, rhs.last);
  std::uint64_t first = sparser.first;
  if (first < least) {
    if (sparser.step == 0) return std::nullopt;
    const std::uint64_t steps =
        (least - first + sparser.step - 1) / sparser.step;
    first += steps * sparser.step;
  }
  if (last.has_value() && first > *last) return std::nullopt;
  return TickSpan{
      .first = first,
      .last = last,
      .step = last == first ? std::uint64_t{0} : sparser.step};
}

// The ticks from a side ending at `side` to the later of two, the other ending
// at `other`.
auto UntilLater(const TickSpan& side, const TickSpan& other) -> TickSpan {
  const std::uint64_t least = side.last.has_value() && other.first > *side.last
                                  ? other.first - *side.last
                                  : 0;
  if (!other.last.has_value()) return Between(least, std::nullopt);
  return Between(
      least, *other.last > side.first ? *other.last - side.first : 0);
}

auto SpanOf(const Way& way) -> TickSpan {
  if (!way.wait.has_value()) return kNone;
  const TickSpan waited = SpanOf(*way.wait);
  return way.at_once ? EitherOf(kNone, waited) : waited;
}

auto SpanOf(const MatchesAtCount& at_count) -> TickSpan {
  const bool counts = at_count.counted.has_value() && !at_count.none_is_enough;
  return Between(
      counts ? SpanOf(*at_count.counted).first - 1 : 0, std::nullopt);
}

// How long before a place in a sequence a value was set, and whether every
// thread coming there has passed its setting.
struct SetBefore {
  TickSpan ago;
  bool always = true;

  auto operator==(const SetBefore&) const -> bool = default;
};

// A thread of an evaluation as it comes to a place in a sequence: how long
// after the tick the evaluation began at, and what set its values.
struct Thread {
  TickSpan time;
  // Whether an evaluation has one there once at most.
  bool once = true;
  // Every setting passed on the way, those set anew since included.
  std::map<ValueDefId, SetBefore> passed;
  // The settings a value it has can be of, and how long ago each was where the
  // value is still of it.
  std::map<KeptValueId, std::map<ValueDefId, TickSpan>> set_by;

  auto operator==(const Thread&) const -> bool = default;
};

auto Later(Thread thread, const TickSpan& ticks, bool once) -> Thread {
  thread.time = After(thread.time, ticks);
  thread.once = thread.once && once;
  for (auto& [set, before] : thread.passed) {
    before.ago = After(before.ago, ticks);
  }
  for (auto& [value, sets] : thread.set_by) {
    for (auto& [set, ago] : sets) ago = After(ago, ticks);
  }
  return thread;
}

auto EitherOf(const Thread& lhs, const Thread& rhs) -> Thread {
  Thread either{
      .time = EitherOf(lhs.time, rhs.time),
      .once = false,
      .passed = lhs.passed,
      .set_by = lhs.set_by};
  for (auto& [set, before] : either.passed) {
    before.always = before.always && rhs.passed.contains(set);
  }
  for (const auto& [set, before] : rhs.passed) {
    const auto [there, added] = either.passed.emplace(set, before);
    if (added) {
      there->second.always = false;
      continue;
    }
    there->second.ago = EitherOf(there->second.ago, before.ago);
    there->second.always = there->second.always && before.always;
  }
  for (const auto& [value, sets] : rhs.set_by) {
    auto& of = either.set_by[value];
    for (const auto& [set, ago] : sets) {
      const auto [there, added] = of.emplace(set, ago);
      if (!added) there->second = EitherOf(there->second, ago);
    }
  }
  return either;
}
auto EitherOf(
    const std::optional<Thread>& lhs, const std::optional<Thread>& rhs)
    -> std::optional<Thread> {
  if (!lhs.has_value()) return rhs;
  if (!rhs.has_value()) return lhs;
  return EitherOf(*lhs, *rhs);
}

using KeptValues = std::set<KeptValueId>;

// The values something in `id` sets.
auto SetIn(const AttemptsLayout& layout, LaidSequenceId id) -> KeptValues {
  KeptValues values;
  const auto* running = std::get_if<MatchesRunning>(&layout.sequences.Get(id));
  if (running != nullptr) {
    for (const ValueDefId set : running->action.sets) {
      values.insert(layout.sets[set.value].value);
    }
  }
  for (const LaidSequenceId part : PartsOf(layout, id)) {
    values.merge(SetIn(layout, part));
  }
  return values;
}

// The thread going on from one of each of two sequences begun together, which
// has the values either set, `set_by_rhs` being those the second does (LRM
// 16.10). `joined` says how long ago a setting passed by both was.
template <typename JoinsSpans>
auto Join(
    const Thread& lhs, const Thread& rhs, const KeptValues& set_by_rhs,
    TickSpan time, const JoinsSpans& joined) -> Thread {
  Thread both{
      .time = time, .once = false, .passed = lhs.passed, .set_by = lhs.set_by};
  for (const auto& [set, before] : rhs.passed) {
    const auto [there, added] = both.passed.emplace(set, before);
    if (added) continue;
    there->second.ago = joined(there->second.ago, before.ago);
    there->second.always = there->second.always || before.always;
  }
  for (const auto& [value, sets] : rhs.set_by) {
    if (set_by_rhs.contains(value)) both.set_by[value] = sets;
  }
  return both;
}

// One reading of a value: every setting it can be of, and how long ago.
struct Reading {
  std::map<ValueDefId, TickSpan> of;
  // The action reading it, where one does.
  std::optional<LaidSequenceId> by;
};
struct Setting {
  std::optional<Thread> thread;
  // The action doing it, absent of what an evaluation is given as it begins.
  std::optional<LaidSequenceId> by;
  bool at_entry = false;
};

// Follows the threads of the evaluations of a layout, from where each begins,
// through every sequence and property.
class ThreadFollower {
 public:
  explicit ThreadFollower(const AttemptsLayout& layout) : layout_(&layout) {
  }

  auto FollowAll() -> void {
    const auto count = static_cast<std::uint32_t>(layout_->tables.size());
    UntilSettled([&] {
      for (const LaidTableId id : base::IdRange<LaidTableId>{count}) {
        std::visit(
            Overloaded{
                [&](const EvaluatesProperty& property) {
                  for (const LaidPlaceId place : property.PlaceIds()) {
                    for (const LaidPropertyId answered :
                         layout_->AnsweredFrom(id, place)) {
                      Follow(
                          answered, Begun(property.places[place.value].place));
                    }
                  }
                },
                [&](const EvaluatesSequence& sequence) {
                  Follow(sequence.root, Begun(sequence.place));
                },
                [&](const RunsList& list) {
                  Read(list.reads, Begun(list.place), kNone, std::nullopt);
                }},
            layout_->tables[id.value].evaluates);
      }
    });
  }

  [[nodiscard]] auto Settings() const -> const std::map<ValueDefId, Setting>& {
    return settings_;
  }
  [[nodiscard]] auto Readings() const -> const std::map<ValueUseId, Reading>& {
    return readings_;
  }

 private:
  // The thread an evaluation beginning from `place` starts as.
  auto Begun(const LaidPlace& place) -> Thread {
    Thread begun;
    for (const ValueDefId set : place.parameters) {
      settings_[set] =
          Setting{.thread = Thread{}, .by = std::nullopt, .at_entry = true};
      begun.passed[set] = SetBefore{.ago = kNone, .always = true};
      begun.set_by[layout_->sets[set.value].value] = {{set, kNone}};
    }
    return begun;
  }

  // A repetition begins again from where it ends, so what it begins from is
  // known only once following it adds nothing. A count that still rises after
  // a few rounds rises without end.
  template <typename Follows>
  void UntilSettled(const Follows& follow) {
    round_ = 0;
    changed_ = true;
    while (changed_) {
      changed_ = false;
      ++round_;
      follow();
    }
  }

  void Read(
      const std::vector<ValueUseId>& reads, const Thread& thread,
      const TickSpan& later, std::optional<LaidSequenceId> by) {
    for (const ValueUseId id : reads) {
      Reading& reading = readings_[id];
      reading.by = by;
      const auto sets = thread.set_by.find(layout_->reads[id.value].value);
      if (sets == thread.set_by.end()) continue;
      for (const auto& [set, before] : sets->second) {
        const TickSpan ago = After(before, later);
        const auto [there, added] = reading.of.emplace(set, ago);
        if (!added) there->second = EitherOf(there->second, ago);
      }
    }
  }

  auto Follow(std::optional<LaidSequenceId> id, const std::optional<Thread>& at)
      -> std::optional<Thread> {
    if (!id.has_value() || !at.has_value()) return std::nullopt;
    return Follow(*id, *at);
  }

  auto Follow(LaidSequenceId id, const Thread& begin) -> std::optional<Thread> {
    std::optional<Thread> matched = std::visit(
        Overloaded{
            [&](const MatchesWhere& where) -> std::optional<Thread> {
              Read(where.condition.reads, begin, kNone, std::nullopt);
              return begin;
            },
            [&](const Concatenates& parts) {
              return Concatenated(parts, begin);
            },
            [&](const MatchesThroughout& throughout) {
              const std::optional<TickSpan> span =
                  SpanOf(*layout_, throughout.sequence);
              if (span.has_value()) {
                Read(
                    throughout.condition.reads, begin, Between(0, span->last),
                    std::nullopt);
              }
              return Follow(throughout.sequence, begin);
            },
            [&](const MatchesAtCount& at_count) -> std::optional<Thread> {
              Read(at_count.condition.reads, begin, kAny, std::nullopt);
              return Later(begin, SpanOf(at_count), true);
            },
            [&](const MatchesEither& either) {
              return EitherOf(
                  Follow(either.lhs, begin), Follow(either.rhs, begin));
            },
            [&](const MatchesTogether& together) {
              return Together(together, begin);
            },
            [&](const MatchesBoth& both) { return Both(both, begin); },
            [&](const MatchesFirst& first) {
              return Follow(first.sequence, begin);
            },
            [&](const MatchesRepeatedly& repeats) {
              return Repeated(id, repeats, begin);
            },
            [&](const MatchesEvaluated& evaluated) -> std::optional<Thread> {
              const BeginsEvaluation& begins =
                  layout_->begins[evaluated.begins.value];
              Read(begins.reads, begin, kNone, std::nullopt);
              const std::optional<TickSpan> span =
                  SpanOf(*layout_, layout_->SequenceOf(begins.table).root);
              if (!span.has_value()) return std::nullopt;
              return Later(begin, *span, true);
            },
            [&](const MatchesRunning& running) {
              return Running(id, running, begin);
            }},
        layout_->sequences.Get(id));
    if (matched.has_value()) {
      matched->once = begin.once && MatchesAtOneTick(*layout_, id);
    }
    return matched;
  }

  auto Concatenated(const Concatenates& parts, const Thread& begin)
      -> std::optional<Thread> {
    const std::optional<Thread> head = Follow(parts.head, begin);
    const auto by = [&](const std::vector<Way>& ways) {
      std::optional<Thread> come;
      for (const Way& way : ways) {
        const std::optional<Thread> from =
            way.from_start ? std::optional(begin) : head;
        if (!from.has_value()) continue;
        const TickSpan span = SpanOf(way);
        const std::optional<Thread> to = Later(*from, span, span.step == 0);
        come = EitherOf(come, to);
      }
      return come;
    };
    return EitherOf(Follow(parts.tail, by(parts.to_tail)), by(parts.to_end));
  }

  auto Together(const MatchesTogether& together, const Thread& begin)
      -> std::optional<Thread> {
    const std::optional<Thread> lhs = Follow(together.lhs, begin);
    const std::optional<Thread> rhs = Follow(together.rhs, begin);
    if (!lhs.has_value() || !rhs.has_value()) return std::nullopt;
    const std::optional<TickSpan> time = InBoth(lhs->time, rhs->time);
    if (!time.has_value()) return std::nullopt;
    return Join(
        *lhs, *rhs, SetIn(*layout_, together.rhs), *time,
        [](const TickSpan& one, const TickSpan& other) {
          return InBoth(one, other).value_or(one);
        });
  }

  auto Both(const MatchesBoth& both, const Thread& begin)
      -> std::optional<Thread> {
    const auto side = [&](const MatchesBoth::Side& of) {
      const std::optional<Thread> matched = Follow(of.sequence, begin);
      return of.empty ? EitherOf(matched, std::optional(begin)) : matched;
    };
    const std::optional<Thread> lhs = side(both.lhs);
    const std::optional<Thread> rhs = side(both.rhs);
    if (!lhs.has_value() || !rhs.has_value()) return std::nullopt;
    return Join(
        Later(*lhs, UntilLater(lhs->time, rhs->time), true),
        Later(*rhs, UntilLater(rhs->time, lhs->time), true),
        SetIn(*layout_, both.rhs.sequence), LaterOf(lhs->time, rhs->time),
        LaterOf);
  }

  auto Repeated(
      LaidSequenceId id, const MatchesRepeatedly& repeats, const Thread& begin)
      -> std::optional<Thread> {
    const auto before = again_.find(id);
    std::optional<Thread> begins = begin;
    if (before != again_.end()) begins = EitherOf(begin, before->second);
    begins->once = false;
    const std::optional<Thread> matched = Follow(repeats.body, *begins);
    if (!matched.has_value()) return matched;
    Thread again = Later(*matched, kNext, false);
    if (before == again_.end()) {
      again_.emplace(id, std::move(again));
      changed_ = true;
      return matched;
    }
    again = EitherOf(before->second, again);
    if (round_ > 3) {
      const auto rises = [](TickSpan& now, const TickSpan& then) {
        if (now.last != then.last) now.last = std::nullopt;
      };
      rises(again.time, before->second.time);
      for (auto& [set, passed] : again.passed) {
        const auto then = before->second.passed.find(set);
        if (then != before->second.passed.end()) {
          rises(passed.ago, then->second.ago);
        }
      }
      for (auto& [value, sets] : again.set_by) {
        const auto of = before->second.set_by.find(value);
        if (of == before->second.set_by.end()) continue;
        for (auto& [set, ago] : sets) {
          const auto then = of->second.find(set);
          if (then != of->second.end()) rises(ago, then->second);
        }
      }
    }
    if (again != before->second) {
      before->second = std::move(again);
      changed_ = true;
    }
    return matched;
  }

  auto Running(
      LaidSequenceId id, const MatchesRunning& running, const Thread& begin)
      -> std::optional<Thread> {
    std::optional<Thread> matched = Follow(running.sequence, begin);
    if (!matched.has_value()) return matched;
    Read(running.action.reads, *matched, kNone, id);
    for (const ValueDefId set : running.action.sets) {
      Setting& setting = settings_[set];
      setting.by = id;
      setting.at_entry = running.action.at_entry;
      const bool once = matched->once &&
                        (!setting.thread.has_value() || setting.thread->once);
      setting.thread = EitherOf(setting.thread, matched);
      setting.thread->once = once;
    }
    for (const ValueDefId set : running.action.sets) {
      matched->passed[set] = SetBefore{.ago = kNone, .always = true};
      matched->set_by[layout_->sets[set.value].value] = {{set, kNone}};
    }
    return matched;
  }

  // How long one waits for the first tick is told by no tick of another clock.
  auto Follow(const ClockedSequence& clocked, const Thread& begin)
      -> std::optional<Thread> {
    return Follow(
        clocked.sequence,
        clocked.before.has_value() ? Later(begin, kAny, true) : begin);
  }

  void Follow(LaidPropertyId id, const Thread& begin) {
    const auto any_later = [&] { return Later(begin, kAny, false); };
    const auto both = [&](const auto& pair) {
      Follow(pair.lhs, begin);
      Follow(pair.rhs, begin);
    };
    std::visit(
        Overloaded{
            [&](const SequenceMatches& matches) {
              Follow(matches.matches, begin);
            },
            [&](const Implies& implies) {
              const std::optional<Thread> matched =
                  Follow(implies.antecedent, begin);
              if (matched.has_value()) Follow(implies.consequent, *matched);
            },
            [&](const AtNextStep& next) {
              Follow(next.operand, Later(begin, kAny, true));
            },
            [&](const Negates& negates) { Follow(negates.operand, begin); },
            [&](const BothHold& pair) { both(pair); },
            [&](const EitherHolds& pair) { both(pair); },
            [&](const BothAgree& pair) { both(pair); },
            [&](const Selects& selects) {
              for (const Selects::Arm& arm : selects.arms) {
                Read(arm.condition.reads, begin, kNone, std::nullopt);
                Follow(arm.property, begin);
              }
              if (selects.otherwise.has_value()) {
                Follow(*selects.otherwise, begin);
              }
            },
            [&](const Until& until) {
              Follow(until.lhs, any_later());
              Follow(until.rhs, any_later());
            },
            [&](const Aborts& aborts) {
              Read(aborts.condition.reads, begin, kAny, std::nullopt);
              Follow(aborts.operand, begin);
            },
            // What it begins is followed from the place that begins at.
            [&](const Begins& begins) {
              Read(
                  layout_->begins[begins.begins.value].reads, begin, kNone,
                  std::nullopt);
            },
            [](const Evaluated&) {},
            [&](const EndsMatch& ends) {
              const MatchEnd& end = layout_->ends[ends.end.value];
              Read(
                  end.reads, begin, end.kept.has_value() ? kAny : kNone,
                  std::nullopt);
            },
            [&](const PairsMatches& pairs) {
              Follow(pairs.lhs.leads, begin);
              Follow(pairs.rhs.leads, begin);
              ReadAtMatches(pairs.begins, begin);
            },
            [&](const TakesFirst& first) {
              Follow(first.of.leads, begin);
              ReadAtMatches(first.begins, begin);
            }},
        layout_->properties.Get(id));
  }

  // What `begins` takes from the evaluation whose matches begin it.
  void ReadAtMatches(BeginsId begins, const Thread& begin) {
    Read(layout_->begins[begins.value].reads, begin, kAny, std::nullopt);
  }

  const AttemptsLayout* layout_;
  std::map<ValueDefId, Setting> settings_;
  std::map<ValueUseId, Reading> readings_;
  // What each repetition begins again from.
  std::map<LaidSequenceId, Thread> again_;
  int round_ = 0;
  bool changed_ = false;
};

// The fewest ticks from a setting `from` to a later one `to` of the same value,
// for one evaluation. Absent where none follows.
auto UntilSetAnew(
    ValueDefId from, const Setting& from_setting, ValueDefId to,
    const Setting& to_setting) -> std::optional<std::uint64_t> {
  const Thread& before = *from_setting.thread;
  const Thread& after = *to_setting.thread;
  if (to_setting.at_entry && after.once) return std::nullopt;
  if (from == to) {
    if (before.once) return std::nullopt;
    return before.time.step;
  }
  const auto distance = [](ValueDefId first,
                           const Thread& then) -> std::optional<std::uint64_t> {
    const auto passed = then.passed.find(first);
    if (passed == then.passed.end() || !passed->second.always) {
      return std::nullopt;
    }
    return passed->second.ago.first;
  };
  if (before.once) {
    if (const auto ticks = distance(from, after)) return ticks;
  }
  if (after.once && distance(to, before).has_value()) return std::nullopt;
  const TickSpan& first = before.time;
  const TickSpan& second = after.time;
  if (first.last.has_value() && second.first > *first.last) {
    return second.first - *first.last;
  }
  if (second.last.has_value() && *second.last < first.first) {
    return std::nullopt;
  }
  const std::uint64_t step = std::gcd(first.step, second.step);
  if (step == 0) return 0;
  const std::uint64_t past = Distance(first.first, second.first) % step;
  if (past == 0 || second.first > first.first) return past;
  return step - past;
}

}  // namespace

auto SpanOf(const Wait& wait) -> TickSpan {
  return std::visit(
      Overloaded{
          [](const WaitForNext&) { return kNext; },
          [](const WaitFromNext&) { return Between(1, std::nullopt); },
          [](const WaitFrom& from) {
            return Between(from.least, std::nullopt);
          },
          [](const WaitWindow& window) {
            return Between(window.least, window.most);
          }},
      wait);
}

auto SpanOf(const AttemptsLayout& layout, LaidSequenceId sequence)
    -> std::optional<TickSpan> {
  using Span = std::optional<TickSpan>;
  const auto of = [&](std::optional<LaidSequenceId> part) -> Span {
    return part.has_value() ? SpanOf(layout, *part) : std::nullopt;
  };
  const auto either = [](const Span& lhs, const Span& rhs) -> Span {
    if (!lhs.has_value()) return rhs;
    if (!rhs.has_value()) return lhs;
    return EitherOf(*lhs, *rhs);
  };
  return std::visit(
      Overloaded{
          [](const MatchesWhere&) -> Span { return kNone; },
          [&](const Concatenates& parts) -> Span {
            const Span head = of(parts.head);
            const auto by = [&](const std::vector<Way>& ways) {
              Span come;
              for (const Way& way : ways) {
                const Span from = way.from_start ? Span(kNone) : head;
                if (!from.has_value()) continue;
                come = either(come, After(*from, SpanOf(way)));
              }
              return come;
            };
            const Span to_tail = by(parts.to_tail);
            const Span tail = to_tail.has_value() ? of(parts.tail) : Span{};
            return either(
                tail.has_value() ? Span(After(*to_tail, *tail)) : Span{},
                by(parts.to_end));
          },
          [&](const MatchesThroughout& throughout) {
            return of(throughout.sequence);
          },
          [](const MatchesAtCount& at_count) -> Span {
            return SpanOf(at_count);
          },
          [&](const MatchesEither& pair) {
            return either(of(pair.lhs), of(pair.rhs));
          },
          [&](const MatchesTogether& together) -> Span {
            const Span lhs = of(together.lhs);
            const Span rhs = of(together.rhs);
            if (!lhs.has_value() || !rhs.has_value()) return std::nullopt;
            return InBoth(*lhs, *rhs);
          },
          [&](const MatchesBoth& both) -> Span {
            const auto side = [&](const MatchesBoth::Side& matched) {
              return either(
                  of(matched.sequence), matched.empty ? Span(kNone) : Span{});
            };
            const Span lhs = side(both.lhs);
            const Span rhs = side(both.rhs);
            if (!lhs.has_value() || !rhs.has_value()) return std::nullopt;
            return LaterOf(*lhs, *rhs);
          },
          [&](const MatchesFirst& first) { return of(first.sequence); },
          [&](const MatchesRepeatedly& repeats) -> Span {
            const Span body = of(repeats.body);
            if (!body.has_value()) return std::nullopt;
            return TickSpan{
                .first = body->first,
                .last = std::nullopt,
                .step = std::gcd(body->first + 1, body->step)};
          },
          [&](const MatchesEvaluated& evaluated) {
            const LaidTableId table = layout.TableOf(evaluated.begins);
            return of(layout.SequenceOf(table).root);
          },
          [&](const MatchesRunning& running) { return of(running.sequence); }},
      layout.sequences.Get(sequence));
}

auto ResolveUses(AttemptsLayout& layout) -> std::set<ValueDefId> {
  std::set<ValueDefId> too_soon;
  if (layout.values.empty()) return too_soon;
  ThreadFollower follower(layout);
  follower.FollowAll();
  std::vector<std::vector<ValueDefId>> sets_of(layout.values.size());
  for (const auto& [id, setting] : follower.Settings()) {
    ValueDef& set = layout.sets[id.value];
    set.first = setting.at_entry && setting.thread->once;
    sets_of[set.value.value].push_back(id);
  }
  for (const auto& [id, reading] : follower.Readings()) {
    ValueUse& read = layout.reads[id.value];
    std::set<ValueDefId> at_its_tick;
    for (const auto& [from, ago] : reading.of) {
      for (const ValueDefId to : sets_of[read.value.value]) {
        const Setting& setting = follower.Settings().at(to);
        const std::optional<std::uint64_t> ticks =
            UntilSetAnew(from, follower.Settings().at(from), to, setting);
        if (!ticks.has_value()) continue;
        if (!ago.last.has_value() || *ago.last > *ticks) {
          too_soon.insert(to);
          continue;
        }
        // An action reads what it is about to set as it still stands.
        const bool by_itself =
            reading.by.has_value() && setting.by == reading.by;
        if (*ago.last < *ticks || by_itself) continue;
        if (*ticks == 0 && !layout.sets[from.value].first) {
          too_soon.insert(to);
          continue;
        }
        at_its_tick.insert(to);
      }
    }
    if (at_its_tick.empty()) continue;
    const bool takes_new = std::ranges::any_of(reading.of, [&](const auto& of) {
      return of.second.first == 0 && !layout.sets[of.first.value].first;
    });
    if (takes_new) {
      too_soon.merge(at_its_tick);
      continue;
    }
    read.as_before = true;
    layout.values[read.value.value].kept_as_before = true;
  }
  for (const auto& [given, setting] : follower.Settings()) {
    if (setting.by.has_value()) continue;
    KeptValue& value = layout.values[layout.sets[given.value].value.value];
    for (const ValueDefId to : sets_of[layout.sets[given.value].value.value]) {
      if (to == given) continue;
      const std::optional<std::uint64_t> ticks =
          UntilSetAnew(given, setting, to, follower.Settings().at(to));
      if (ticks.has_value() && *ticks == 0) value.kept_as_before = true;
    }
  }
  return too_soon;
}

namespace {

auto Union(KeptValues lhs, const KeptValues& rhs) -> KeptValues {
  lhs.insert(rhs.begin(), rhs.end());
  return lhs;
}
auto Without(KeptValues values, const KeptValues& others) -> KeptValues {
  for (const KeptValueId other : others) values.erase(other);
  return values;
}

// Follows every sequence and property of a layout back from its end, marking at
// each wait the values read past it.
class LivenessMarker {
 public:
  explicit LivenessMarker(AttemptsLayout& layout) : layout_(&layout) {
  }

  // What is live where a repetition goes round is known only once following it
  // adds nothing.
  auto MarkAll() -> std::map<std::pair<LaidTableId, LaidPlaceId>, KeptValues> {
    std::map<std::pair<LaidTableId, LaidPlaceId>, KeptValues> at_begin;
    changed_ = true;
    while (changed_) {
      changed_ = false;
      at_begin = MarkOnce();
    }
    return at_begin;
  }

 private:
  auto MarkOnce() -> std::map<std::pair<LaidTableId, LaidPlaceId>, KeptValues> {
    std::map<std::pair<LaidTableId, LaidPlaceId>, KeptValues> at_begin;
    const auto tables = static_cast<std::uint32_t>(layout_->tables.size());
    for (const LaidTableId id : base::IdRange<LaidTableId>{tables}) {
      throughout_ = ReadBy(layout_->tables[id.value].read_throughout);
      const auto begins_with = [&](LaidPlaceId place, KeptValues live) {
        at_begin.emplace(
            std::pair{id, place}, Union(std::move(live), throughout_));
      };
      std::visit(
          Overloaded{
              [&](const EvaluatesProperty& property) {
                for (const LaidPlaceId place : property.PlaceIds()) {
                  KeptValues live;
                  for (const LaidPropertyId answered :
                       layout_->AnsweredFrom(id, place)) {
                    live = Union(std::move(live), Before(answered));
                  }
                  begins_with(place, std::move(live));
                }
              },
              [&](const EvaluatesSequence& sequence) {
                begins_with(LaidPlaceId{0}, Before(sequence.root, {}));
              },
              [&](const RunsList& list) {
                begins_with(LaidPlaceId{0}, ReadBy(list.reads));
              }},
          layout_->tables[id.value].evaluates);
    }
    throughout_.clear();
    if (layout_->matured.has_value()) {
      Mark(
          layout_->matured->waiting,
          at_begin.at({kAttemptsTable, LaidPlaceId{0}}));
    }
    return at_begin;
  }

  void Mark(KeptWordId word, const KeptValues& live) {
    for (const KeptValueId value : Union(live, throughout_)) {
      layout_->values[value.value].live_in.insert(word);
    }
  }
  void Mark(WaitQueueId queue, const KeptValues& live) {
    for (const KeptValueId value : Union(live, throughout_)) {
      layout_->values[value.value].live_in_queues.insert(queue);
    }
  }
  void Mark(const Wait& wait, const KeptValues& live) {
    std::visit(
        Overloaded{
            [&](const WaitForNext& next) { Mark(next.word, live); },
            [&](const WaitFromNext& next) { Mark(next.word, live); },
            [&](const WaitFrom& from) {
              Mark(from.queue, live);
              Mark(from.released, live);
            },
            [&](const WaitWindow& window) { Mark(window.queue, live); }},
        wait);
  }

  [[nodiscard]] auto ReadBy(const std::vector<ValueUseId>& reads) const
      -> KeptValues {
    KeptValues values;
    for (const ValueUseId read : reads) {
      values.insert(layout_->reads[read.value].value);
    }
    return values;
  }
  [[nodiscard]] auto SetBy(const LaidAction& action) const -> KeptValues {
    KeptValues values;
    for (const ValueDefId set : action.sets) {
      values.insert(layout_->sets[set.value].value);
    }
    return values;
  }

  // What `before` answers where `condition` is read at every tick of what it
  // follows.
  template <typename Follows>
  auto Reading(const LaidCondition& condition, const Follows& before)
      -> KeptValues {
    const KeptValues reads = ReadBy(condition.reads);
    const KeptValues around =
        std::exchange(throughout_, Union(throughout_, reads));
    KeptValues live = before();
    throughout_ = around;
    return Union(std::move(live), reads);
  }

  // The values read from where a part begins on, `after` being those read past
  // its end.
  auto Before(LaidSequenceId id, const KeptValues& after) -> KeptValues {
    return std::visit(
        Overloaded{
            [&](const MatchesWhere& where) {
              return Union(ReadBy(where.condition.reads), after);
            },
            [&](const Concatenates& parts) { return Before(parts, after); },
            [&](const MatchesThroughout& throughout) {
              return Reading(throughout.condition, [&] {
                return Before(throughout.sequence, after);
              });
            },
            [&](const MatchesAtCount& at_count) {
              return Reading(at_count.condition, [&] {
                if (at_count.counted.has_value()) {
                  Mark(*at_count.counted, after);
                }
                if (at_count.between.has_value()) {
                  Mark(*at_count.between, after);
                }
                return after;
              });
            },
            [&](const MatchesEither& either) {
              return Union(
                  Before(either.lhs, after), Before(either.rhs, after));
            },
            // A value one side sets is the other's to wait for no more than
            // for its match.
            [&](const MatchesTogether& together) {
              return Union(
                  Before(
                      together.lhs,
                      Without(after, SetIn(*layout_, together.rhs))),
                  Before(
                      together.rhs,
                      Without(after, SetIn(*layout_, together.lhs))));
            },
            [&](const MatchesBoth& both) {
              const auto side = [&](const MatchesBoth::Side& of,
                                    const MatchesBoth::Side& other) {
                const KeptValues live =
                    Without(after, SetIn(*layout_, other.sequence));
                Mark(of.matched, live);
                return Before(of.sequence, live);
              };
              return Union(side(both.lhs, both.rhs), side(both.rhs, both.lhs));
            },
            [&](const MatchesFirst& first) {
              return Before(first.sequence, after);
            },
            [&](const MatchesRepeatedly& repeats) {
              const KeptValues live =
                  Before(repeats.body, Union(after, again_[id]));
              KeptValues& again = again_[id];
              const std::size_t known = again.size();
              again.insert(live.begin(), live.end());
              changed_ = changed_ || again.size() != known;
              Mark(repeats.again, live);
              return live;
            },
            [&](const MatchesEvaluated& evaluated) {
              const BeginsEvaluation& begins =
                  layout_->begins[evaluated.begins.value];
              Mark(*layout_->tables[begins.table.value].waiting, after);
              return Union(ReadBy(begins.reads), after);
            },
            [&](const MatchesRunning& running) {
              return Before(
                  running.sequence, Union(
                                        Without(after, SetBy(running.action)),
                                        ReadBy(running.action.reads)));
            }},
        layout_->sequences.Get(id));
  }

  auto Before(const Concatenates& parts, const KeptValues& after)
      -> KeptValues {
    KeptValues past_head;
    KeptValues at_start;
    const auto follow = [&](const std::vector<Way>& ways,
                            const KeptValues& live) {
      for (const Way& way : ways) {
        if (way.wait.has_value()) Mark(*way.wait, live);
        KeptValues& from = way.from_start ? at_start : past_head;
        from = Union(std::move(from), live);
      }
    };
    if (parts.tail.has_value()) {
      follow(parts.to_tail, Before(*parts.tail, after));
    }
    follow(parts.to_end, after);
    if (!parts.head.has_value()) return at_start;
    return Union(std::move(at_start), Before(*parts.head, past_head));
  }

  auto Before(const ClockedSequence& clocked, const KeptValues& after)
      -> KeptValues {
    KeptValues live = Before(clocked.sequence, after);
    if (clocked.before.has_value()) Mark(*clocked.before, live);
    return live;
  }

  auto Before(LaidPropertyId id) -> KeptValues {
    const auto both = [&](const auto& pair) {
      return Union(Before(pair.lhs), Before(pair.rhs));
    };
    return std::visit(
        Overloaded{
            [&](const SequenceMatches& matches) {
              return Before(matches.matches, {});
            },
            [&](const Implies& implies) {
              return Before(implies.antecedent, Before(implies.consequent));
            },
            [&](const AtNextStep& next) {
              const KeptValues live = Before(next.operand);
              Mark(next.due, live);
              return live;
            },
            [&](const Negates& negates) { return Before(negates.operand); },
            [&](const BothHold& pair) { return both(pair); },
            [&](const EitherHolds& pair) { return both(pair); },
            [&](const BothAgree& pair) { return both(pair); },
            [&](const Selects& selects) {
              KeptValues live;
              for (const Selects::Arm& arm : selects.arms) {
                live = Union(std::move(live), ReadBy(arm.condition.reads));
                live = Union(std::move(live), Before(arm.property));
              }
              if (selects.otherwise.has_value()) {
                live = Union(std::move(live), Before(*selects.otherwise));
              }
              return live;
            },
            [&](const Until& until) {
              KeptValues live = both(until);
              Mark(until.again, live);
              return live;
            },
            [&](const Aborts& aborts) {
              return Reading(
                  aborts.condition, [&] { return Before(aborts.operand); });
            },
            // What it begins reads values of its own from there on.
            [&](const Begins& begins) {
              return ReadBy(layout_->begins[begins.begins.value].reads);
            },
            [&](const Evaluated& evaluated) {
              Mark(*layout_->tables[evaluated.table.value].waiting, {});
              return KeptValues{};
            },
            [&](const EndsMatch& ends) {
              const MatchEnd& end = layout_->ends[ends.end.value];
              const KeptValues live = ReadBy(end.reads);
              if (end.kept.has_value()) Mark(*end.kept, live);
              return live;
            },
            [&](const PairsMatches& pairs) {
              return FromMatches(pairs.begins, {pairs.lhs, pairs.rhs});
            },
            [&](const TakesFirst& first) {
              return FromMatches(first.begins, {first.of});
            }},
        layout_->properties.Get(id));
  }

  // What is begun for matches of `sides` reads its values at any tick more of
  // them can end at, so they are kept wherever one is waited for.
  auto FromMatches(BeginsId begins, std::initializer_list<MatchesApart> sides)
      -> KeptValues {
    const KeptValues reads = ReadBy(layout_->begins[begins.value].reads);
    const KeptValues around =
        std::exchange(throughout_, Union(throughout_, reads));
    KeptValues live = reads;
    for (const MatchesApart& side : sides) {
      live = Union(std::move(live), Before(side.leads));
      Mark(*layout_->tables[side.table.value].waiting, {});
    }
    throughout_ = around;
    return live;
  }

  AttemptsLayout* layout_;
  // The values a condition around reads at every tick.
  KeptValues throughout_;
  // What beginning each repetition again reads.
  std::map<LaidSequenceId, KeptValues> again_;
  bool changed_ = false;
};

}  // namespace

auto ComputeLiveness(AttemptsLayout& layout)
    -> std::map<std::pair<LaidTableId, LaidPlaceId>, std::set<KeptValueId>> {
  if (layout.values.empty()) return {};
  return LivenessMarker(layout).MarkAll();
}

}  // namespace lyra::lowering::hir_to_mir
