#include "lyra/runtime/randomize_descriptions.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_answers.hpp"
#include "lyra/runtime/constraint_problem.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/randomize_work.hpp"

namespace lyra::runtime {

namespace {

auto BytesOf(std::span<const Told> text) -> std::size_t {
  std::size_t bytes = 0;
  for (const Told& told : text) {
    bytes += BytesOf(told);
  }
  return bytes;
}

auto BytesOf(const TextPart& part) -> std::size_t {
  return (part.places.size() * sizeof(Place)) +
         (part.input_at.size() * sizeof(std::uint32_t)) + BytesOf(part.text);
}

// What a table holds an entry found by `inputs` in, beside what it finds.
auto BytesOf(const InputWords& inputs) -> std::size_t {
  return sizeof(InputWords) + (inputs.words.size() * sizeof(std::uint64_t));
}

auto BytesOf(const PreparedPart& prepared) -> std::size_t {
  return sizeof(PreparedPart) +
         std::visit(
             Overloaded{
                 [](const StatementOutcome& outcome) {
                   const auto* grows = std::get_if<GrowArrays>(&outcome);
                   return grows == nullptr ? 0
                                           : grows->counts.size() *
                                                 sizeof(grows->counts.front());
                 },
                 [](const IndependentDraws& draws) {
                   std::size_t bytes = 0;
                   for (const ChosenBits& settled : draws.settled) {
                     bytes += sizeof(ChosenBits) +
                              (settled.value.size() * sizeof(std::uint64_t));
                   }
                   for (const BitsDrawnTogether& one : draws.draws) {
                     bytes += sizeof(BitsDrawnTogether) +
                              one.values.HeldBytes() +
                              (one.bits.size() * sizeof(one.bits.front()));
                   }
                   return bytes;
                 },
                 [](const StatedDraws& stated) {
                   return stated.problem.HeldBytes() +
                          (stated.cycle_signatures.size() *
                           sizeof(stated.cycle_signatures.front()));
                 }},
             prepared.comes_to);
}

auto IsArray(const Told& told) -> bool {
  return std::holds_alternative<TellSizedArray>(told);
}

auto IsChosenVariable(const Told& told) -> bool {
  const auto* variable = std::get_if<TellVariable>(&told);
  return variable != nullptr && variable->chosen;
}

auto IsSoft(const Told& told) -> bool {
  return std::holds_alternative<TellPrefer>(told) ||
         std::holds_alternative<TellDistributionPrefer>(told);
}

// Whether `told` is a constraint, or bears on which constraints there are or
// on the order values are chosen in, rather than only a value of one.
auto IsConstraint(const Told& told) -> bool {
  if (const auto* ask = std::get_if<TellAsk>(&told)) {
    return ask->question == Question::kAdmits;
  }
  return IsSoft(told) || std::holds_alternative<TellRequire>(told) ||
         std::holds_alternative<TellDisableSoft>(told) ||
         std::holds_alternative<TellSolveBefore>(told) ||
         std::holds_alternative<TellDistributionRequire>(told) ||
         std::holds_alternative<TellUniqueRequire>(told);
}

// Whether a text telling `told` may end in a step, or in a part of it that is
// not told yet, which could tie any of it to any other.
auto MayTakeSteps(const Told& told) -> bool {
  if (const auto* array = std::get_if<TellSizedArray>(&told)) {
    return array->joins_later;
  }
  return std::holds_alternative<TellSizeOf>(told) ||
         std::holds_alternative<TellComputation>(told);
}

}  // namespace

// How the places of a text hang together, taken in as the text grows, so that
// each question of a text costs what its answer follows from and not all that
// was told before it.
class TextLinks {
 public:
  // How many places it has taken in.
  [[nodiscard]] auto Size() const -> std::size_t {
    return text_.size();
  }
  // Takes in `told`, the next of the text.
  void Take(const Told& told) {
    const Place place{static_cast<std::uint32_t>(text_.size())};
    text_.push_back(&told);
    reads_.push_back(ReadsOf(told));
    extends_.push_back(ExtendsOf(told));
    extended_by_.emplace_back();
    reached_.push_back(Reach::kNone);
    for (const Place extended : extends_.back()) {
      extended_by_[extended.at].push_back(place);
    }
  }

  [[nodiscard]] auto Text() const -> std::span<const Told* const> {
    return text_;
  }
  [[nodiscard]] auto operator[](Place place) const -> const Told& {
    return *text_[place.at];
  }

  // The places that what `roots` tell follows from, in increasing order. What
  // tells more of something read is among them; of an array, its elements are
  // only where a primary names each of them.
  [[nodiscard]] auto FollowedFrom(std::span<const Place> roots)
      -> std::vector<Place> {
    using enum Reach;
    std::vector<Place> places;
    std::vector<std::pair<Place, Reach>> pending;
    for (const Place root : roots) {
      pending.emplace_back(root, kWhole);
    }
    while (!pending.empty()) {
      const auto [place, reach] = pending.back();
      pending.pop_back();
      const Reach before = reached_[place.at];
      if (before >= reach) {
        continue;
      }
      reached_[place.at] = reach;
      if (before == kNone) {
        places.push_back(place);
        const bool names_elements =
            std::holds_alternative<TellPrimaryElements>((*this)[place]);
        for (const Place read : reads_[place.at]) {
          pending.emplace_back(
              read,
              names_elements && IsArray((*this)[read]) ? kElements : kWhole);
        }
        for (const Place extended : extends_[place.at]) {
          pending.emplace_back(extended, kAlone);
        }
      }
      if (reach == kAlone) {
        continue;
      }
      for (const Place more : extended_by_[place.at]) {
        if (!IsArray((*this)[place])) {
          pending.emplace_back(more, kWhole);
        } else if (std::holds_alternative<TellSizeOf>((*this)[more])) {
          pending.emplace_back(more, kAlone);
        } else if (reach == kElements) {
          pending.emplace_back(more, kElements);
        }
      }
    }
    for (const Place place : places) {
      reached_[place.at] = kNone;
    }
    std::ranges::sort(places, {}, &Place::at);
    return places;
  }

  // The places of each group of the text.
  [[nodiscard]] auto Groups() -> std::vector<std::vector<Place>> {
    std::vector<Place> constraints;
    std::vector<Place> roots;
    for (std::uint32_t at = 0; at < text_.size(); ++at) {
      const Place place{at};
      if (IsConstraint((*this)[place])) {
        constraints.push_back(place);
      }
      if (IsConstraint((*this)[place]) || IsChosenVariable((*this)[place])) {
        roots.push_back(place);
      }
    }
    if (std::ranges::any_of(
            text_, [](const Told* told) { return MayTakeSteps(*told); })) {
      std::vector<Place> every;
      every.reserve(text_.size());
      for (std::uint32_t at = 0; at < text_.size(); ++at) {
        every.push_back(Place{at});
      }
      return {std::move(every)};
    }

    EquivalenceClasses classes(static_cast<std::uint32_t>(text_.size()));
    std::vector<bool> chooses(text_.size(), false);
    for (const Place place : FollowedFrom(roots)) {
      TieToRead(place, classes, chooses);
    }
    // Whether a soft constraint is asked for follows from every disable stated
    // after it (LRM 18.5.13.2).
    const auto disables = [&](Place place) {
      return std::holds_alternative<TellDisableSoft>((*this)[place]);
    };
    const auto last_disable = std::ranges::find_last_if(constraints, disables);
    if (!last_disable.empty()) {
      const Place disable = last_disable.front();
      chooses[disable.at] = true;
      for (const Place place : constraints) {
        if (place.at < disable.at &&
            (disables(place) || IsSoft((*this)[place]))) {
          chooses[place.at] = true;
          classes.Join(place.at, disable.at);
        }
      }
    }
    // Those reading nothing the call chooses check the values held (LRM
    // 18.11.1), all of them together.
    std::optional<Place> check;
    for (const Place place : constraints) {
      if (!chooses[place.at]) {
        classes.Join(place.at, check.value_or(place).at);
        check = place;
      }
    }

    std::map<std::uint32_t, std::vector<Place>> roots_of;
    for (const Place root : roots) {
      roots_of[classes.LeaderOf(root.at)].push_back(root);
    }
    std::vector<std::vector<Place>> groups;
    groups.reserve(roots_of.size());
    for (const auto& [leader, of] : roots_of) {
      groups.push_back(FollowedFrom(of));
    }
    return groups;
  }

 private:
  // How much of a place is reached: it alone, with what tells more of it, and,
  // of an array, with its elements. Each reaches all the one before it does, so
  // they are compared by position; not a dispatch set.
  enum class Reach : std::uint8_t { kNone, kAlone, kWhole, kElements };

  // Ties `place` to each place it reads or tells more of that follows from what
  // the call chooses, those before it having been tied.
  void TieToRead(
      Place place, EquivalenceClasses& classes,
      std::vector<bool>& chooses) const {
    const Told& told = (*this)[place];
    if (IsChosenVariable(told) ||
        std::holds_alternative<TellUnconstrained>(told)) {
      chooses[place.at] = true;
    }
    for (const Place read : reads_[place.at]) {
      if (std::holds_alternative<TellPrimaryElements>(told) &&
          IsArray((*this)[read])) {
        TieElements(read, classes, chooses);
      }
      if (chooses[read.at]) {
        chooses[place.at] = true;
        classes.Join(place.at, read.at);
      }
    }
    // An element says nothing of its array.
    for (const Place extended : extends_[place.at]) {
      if (IsArray((*this)[extended])) {
        continue;
      }
      if (chooses[place.at] || chooses[extended.at]) {
        chooses[place.at] = true;
        chooses[extended.at] = true;
        classes.Join(place.at, extended.at);
      }
    }
  }

  // Ties the elements `array` holds to it, at any depth.
  void TieElements(
      Place array, EquivalenceClasses& classes,
      std::vector<bool>& chooses) const {
    for (const Place held : extended_by_[array.at]) {
      if (IsArray((*this)[held])) {
        TieElements(held, classes, chooses);
      }
      if (chooses[held.at]) {
        chooses[array.at] = true;
        classes.Join(array.at, held.at);
      }
    }
  }

  std::vector<const Told*> text_;
  std::vector<std::vector<Place>> reads_;
  std::vector<std::vector<Place>> extends_;
  std::vector<std::vector<Place>> extended_by_;
  // How much of each place the walk under way has reached, none between walks.
  std::vector<Reach> reached_;
};

namespace {

// Names what `values` chooses by the places of the whole text, `whole` being
// where each place of the part is in it.
void RenameToWhole(ChosenValues& values, std::span<const Place> whole) {
  for (ChosenBits& chosen : values.bits) {
    chosen.variable = whole[chosen.variable.at];
  }
  for (CycleTaken& taken : values.cycles) {
    taken.variable = whole[taken.variable.at];
  }
}

void RenameToWhole(StatementOutcome& outcome, std::span<const Place> whole) {
  std::visit(
      Overloaded{
          [&](StatementFails& fails) {
            fails.constraint = whole[fails.constraint.at];
          },
          [](PartIsUnplaced&) {}, [](OrderedInACircle&) {}, [](NoAnswer&) {},
          [](HoldJoiningSizes&) {},
          [&](GrowArrays& grows) {
            for (auto& [array, count] : grows.counts) {
              array = whole[array.at];
            }
          },
          [&](HoldValues& holds) {
            RenameToWhole(holds.values, whole);
            for (Place& ahead : holds.drawn_ahead) {
              ahead = whole[ahead.at];
            }
          },
          [&](Answered& answered) { RenameToWhole(answered.values, whole); }},
      outcome);
}

auto PreparedFrom(
    std::span<const Told> text, std::span<const std::uint64_t> inputs,
    const RandomizeWork& work) -> PreparedPart {
  ConstraintProblem problem(text, inputs, work);
  SettledStatement settled = problem.Settle();
  const std::size_t spent = problem.Spent();
  return std::visit(
      Overloaded{
          [&](StatementOutcome& outcome) {
            return PreparedPart{.comes_to = std::move(outcome), .spent = spent};
          },
          [&](IndependentDraws& draws) {
            return PreparedPart{.comes_to = std::move(draws), .spent = spent};
          },
          [&](DependentDraws& draws) {
            return PreparedPart{
                .comes_to =
                    StatedDraws{
                        .problem = std::move(problem),
                        .cycle_signatures = std::move(draws.cycle_signatures)},
                .spent = spent};
          }},
      settled);
}

// What a statement comes to of whose parts one comes to `a` and another to `b`:
// of two evaluation errors the one met first, and every array that grows.
auto Together(StatementOutcome a, const StatementOutcome& b)
    -> StatementOutcome {
  if (a.index() != b.index()) {
    return a.index() < b.index() ? std::move(a) : b;
  }
  if (const auto* fails = std::get_if<StatementFails>(&b)) {
    return std::get<StatementFails>(a).constraint.at < fails->constraint.at
               ? std::move(a)
               : b;
  }
  if (const auto* grows = std::get_if<GrowArrays>(&b)) {
    std::ranges::copy(
        grows->counts, std::back_inserter(std::get<GrowArrays>(a).counts));
  }
  return a;
}

}  // namespace

auto InputWords::Hash::operator()(const InputWords& inputs) const
    -> std::size_t {
  std::size_t seed = inputs.words.size();
  for (const std::uint64_t word : inputs.words) {
    base::HashField(seed, word);
  }
  return seed;
}

auto StatedTexts::Follow(After& after, Told told) -> Node& {
  const auto make = [&] -> Node& {
    const std::uint32_t input_words = InputWordCountOf(told);
    held_bytes_ += sizeof(Node) - sizeof(Told) + BytesOf(told);
    return nodes_.emplace_back(
        Node{
            .told = std::move(told),
            .input_words = input_words,
            .asked = nullptr,
            .after = {}});
  };
  if (after.first == nullptr) {
    after.first = &make();
    return *after.first;
  }
  if (after.others == nullptr) {
    after.others = std::make_unique<
        std::unordered_multimap<std::size_t, StatedTexts::Node*>>();
  }
  const std::size_t hash = HashOf(told);
  const auto [first, last] = after.others->equal_range(hash);
  for (auto it = first; it != last; ++it) {
    if (it->second->told == told) {
      return *it->second;
    }
  }
  Node& made = make();
  after.others->emplace(hash, &made);
  held_bytes_ += sizeof(decltype(after.others)::element_type::value_type);
  return made;
}

RandomizeStatement::RandomizeStatement(std::shared_ptr<StatedTexts> texts)
    : texts_(std::move(texts)), at_(&texts_->Start()) {
  // Room for what a small class tells, so that its calls do not grow these.
  constexpr std::size_t kRoom = 64;
  told_.reserve(kRoom);
  input_at_.reserve(kRoom);
  inputs_.reserve(kRoom);
}

RandomizeStatement::~RandomizeStatement() = default;
RandomizeStatement::RandomizeStatement(RandomizeStatement&&) noexcept = default;
auto RandomizeStatement::operator=(RandomizeStatement&&) noexcept
    -> RandomizeStatement& = default;

auto RandomizeStatement::Enter(
    StatedTexts::Node& node, std::span<const std::uint64_t> inputs) -> Place {
  if (inputs.size() != node.input_words) {
    throw InternalError(
        "randomize: something told takes other inputs than it is given -- "
        "please report this as a bug");
  }
  const Place place{static_cast<std::uint32_t>(told_.size())};
  told_.push_back(&node);
  input_at_.push_back(static_cast<std::uint32_t>(inputs_.size()));
  for (const std::uint64_t word : inputs) {
    inputs_.push_back(word);
  }
  at_ = &node.after;
  return place;
}

auto RandomizeStatement::Links() -> TextLinks& {
  if (links_ == nullptr) {
    links_ = std::make_unique<TextLinks>();
  }
  while (links_->Size() < told_.size()) {
    links_->Take(told_[links_->Size()]->told);
  }
  return *links_;
}

void RandomizeStatement::KeyOf(std::span<const std::uint32_t> input_at) {
  key_.words.clear();
  // A group's key adds what it says or the two numbers of a budget.
  key_.words.reserve(input_at.size() + 2);
  for (const std::uint32_t input : input_at) {
    key_.words.push_back(inputs_[input]);
  }
}

auto RandomizeStatement::Ask(
    Question question, Place of, const RandomizeWork& work) -> std::int64_t {
  Tell(TellAsk{.question = question, .of = of});
  std::unique_ptr<KnownAnswers>& asked = told_.back()->asked;
  if (asked == nullptr) {
    TextLinks& links = Links();
    asked = std::make_unique<KnownAnswers>(KnownAnswers{
        .part = PartOf(
            links.Text(), input_at_, links.FollowedFrom(std::span(&of, 1))),
        .answers = {}});
    texts_->Count(sizeof(KnownAnswers) + BytesOf(asked->part));
  }
  KeyOf(asked->part.input_at);
  if (const auto it = asked->answers.find(key_); it != asked->answers.end()) {
    return it->second;
  }
  const auto at = std::ranges::find(asked->part.places, of);
  const Place in_part{
      static_cast<std::uint32_t>(at - asked->part.places.begin())};
  const std::int64_t answer =
      ConstraintProblem(asked->part.text, key_.words, work)
          .Answer(question, in_part);
  asked->answers.emplace(key_, answer);
  texts_->Count(BytesOf(key_) + sizeof(answer));
  return answer;
}

auto RandomizeStatement::Ended() -> EndedText& {
  if (at_->ended != nullptr) {
    return *at_->ended;
  }
  auto ended = std::make_unique<EndedText>();
  TextLinks& links = Links();
  std::unordered_multimap<std::size_t, std::size_t> said;
  for (std::vector<Place>& places : links.Groups()) {
    const auto first = std::ranges::find_if(
        places, [&](Place place) { return IsChosenVariable(links[place]); });
    const Place drawn_at = first == places.end() ? Place{} : *first;
    TextPart part = PartOf(links.Text(), input_at_, std::move(places));
    std::size_t hash = part.text.size();
    for (const Told& told : part.text) {
      base::HashCombine(hash, HashOf(told));
    }
    const auto [begin, end] = said.equal_range(hash);
    const auto same = std::find_if(begin, end, [&](const auto& one) {
      return ended->texts[one.second].text == part.text;
    });
    std::size_t says = ended->texts.size();
    if (same != end) {
      says = same->second;
    } else {
      said.emplace(hash, says);
      texts_->Count(sizeof(GroupText) + BytesOf(part.text));
      ended->texts.push_back({.text = std::move(part.text), .prepared = {}});
    }
    texts_->Count(
        sizeof(TextGroup) + (part.places.size() * sizeof(Place)) +
        (part.input_at.size() * sizeof(std::uint32_t)));
    ended->groups.push_back(
        {.says = says,
         .places = std::move(part.places),
         .input_at = std::move(part.input_at),
         .first = drawn_at});
  }
  for (const Told* told : links.Text()) {
    if (const auto* variable = std::get_if<TellVariable>(told)) {
      ended->open_bits += variable->chosen ? variable->width : 0;
    } else if (const auto* listed = std::get_if<TellChosenBits>(told)) {
      ended->open_bits -= listed->width;
      for (const BitRun& run : listed->chosen) {
        ended->open_bits += run.width;
      }
    } else if (std::holds_alternative<TellSizeOf>(*told)) {
      ended->open_bits += kSizeWidth;
    }
  }
  at_->ended = std::move(ended);
  return *at_->ended;
}

auto RandomizeStatement::OpenBits() -> std::uint64_t {
  return Ended().open_bits;
}

auto RandomizeStatement::Prepare(RandomizeWork& work) -> PreparedStatement {
  PreparedStatement statement;
  EndedText& ended = Ended();
  statement.groups_.reserve(ended.groups.size());
  // What this call has worked out, by what was asked. Groups that say the same
  // of the same numbers ask one thing, which is worked out and paid for once.
  std::unordered_map<InputWords, const PreparedPart*, InputWords::Hash> known;
  for (const TextGroup& group : ended.groups) {
    KeyOf(group.input_at);
    key_.words.push_back(group.says);
    const auto [entry, added] = known.try_emplace(key_);
    if (added) {
      key_.words.pop_back();
      GroupText& says = ended.texts[group.says];
      entry->second = &Prepared(says, work);
      work.Spend(entry->second->spent);
    }
    const PreparedPart& prepared = *entry->second;
    statement.groups_.push_back({.of = &group, .prepared = &prepared});
    if (const auto* comes_to =
            std::get_if<StatementOutcome>(&prepared.comes_to)) {
      StatementOutcome outcome = *comes_to;
      RenameToWhole(outcome, group.places);
      statement.settled_ =
          statement.settled_.has_value()
              ? Together(*std::move(statement.settled_), outcome)
              : std::move(outcome);
    }
  }
  return statement;
}

auto RandomizeStatement::Prepared(GroupText& says, const RandomizeWork& work)
    -> const PreparedPart& {
  const std::size_t inputs = key_.words.size();
  const QuestionBudget planned = work.NextQuestion();
  key_.words.push_back(planned.nodes);
  key_.words.push_back(planned.work);
  auto it = says.prepared.find(key_);
  if (it == says.prepared.end()) {
    it = says.prepared
             .emplace(
                 key_, PreparedFrom(
                           says.text, std::span(key_.words).first(inputs),
                           work.EachPlanning(planned)))
             .first;
    texts_->Count(BytesOf(key_) + BytesOf(it->second));
  }
  return it->second;
}

auto PreparedStatement::CycleSignatures() const
    -> std::vector<std::pair<Place, std::size_t>> {
  std::vector<std::pair<Place, std::size_t>> signatures;
  for (const Group& group : groups_) {
    if (const auto* stated =
            std::get_if<StatedDraws>(&group.prepared->comes_to)) {
      for (const auto& [variable, signature] : stated->cycle_signatures) {
        signatures.emplace_back(group.of->places[variable.at], signature);
      }
    }
  }
  return signatures;
}

auto PreparedStatement::Draw(
    CallDraws& draws, const CyclesByPlace& cycles) const -> StatementOutcome {
  // One draw, by the first variable it is of: of a whole group, or of bits that
  // are drawn apart from the rest of theirs.
  struct OneDraw {
    Place first;
    const Group* group;
    const BitsDrawnTogether* together;
  };
  std::vector<OneDraw> in_order;
  in_order.reserve(groups_.size());
  Answered answer;
  std::size_t drawn_apart = 0;
  for (const Group& group : groups_) {
    if (const auto* apart =
            std::get_if<IndependentDraws>(&group.prepared->comes_to)) {
      const std::span<const Place> whole = group.of->places;
      for (const BitsDrawnTogether& together : apart->draws) {
        in_order.push_back(
            {.first = whole[together.first.at],
             .group = &group,
             .together = &together});
        drawn_apart += together.bits.size();
      }
      for (const ChosenBits& settled : apart->settled) {
        answer.values.bits.push_back(settled);
        answer.values.bits.back().variable = whole[settled.variable.at];
      }
    } else {
      in_order.push_back(
          {.first = group.of->first, .group = &group, .together = nullptr});
    }
  }
  std::ranges::stable_sort(
      in_order, {}, [](const OneDraw& draw) { return draw.first.at; });
  answer.values.bits.reserve(answer.values.bits.size() + drawn_apart);

  for (const OneDraw& draw : in_order) {
    const std::span<const Place> whole = draw.group->of->places;
    if (draw.together != nullptr) {
      std::optional<DrawnValues> drawn =
          draw.together->values.Draw(draws.Generator(), draws.Work());
      if (!drawn.has_value()) {
        return NoAnswer{};
      }
      if (!drawn->uniform) {
        draws.ReportUnequalChances();
      }
      for (std::size_t i = 0; i < drawn->values.size(); ++i) {
        const auto& [variable, bits] = draw.together->bits[i];
        answer.values.bits.push_back(
            {.variable = whole[variable.at],
             .bits = bits,
             .value = std::move(drawn->values[i])});
      }
      continue;
    }
    const auto& stated = std::get<StatedDraws>(draw.group->prepared->comes_to);
    CyclesByPlace own;
    for (const auto& [variable, signature] : stated.cycle_signatures) {
      const auto cycle = std::ranges::find(
          cycles, whole[variable.at], &CyclesByPlace::value_type::first);
      if (cycle == cycles.end()) {
        throw InternalError(
            "randomize: a cyclic variable is drawn without its cycle -- please "
            "report this as a bug");
      }
      own.emplace_back(variable, cycle->second);
    }
    ConstraintProblem problem = stated.problem;
    StatementOutcome outcome = problem.Draw(draws, std::move(own));
    RenameToWhole(outcome, whole);
    auto* answered = std::get_if<Answered>(&outcome);
    if (answered == nullptr) {
      return outcome;
    }
    std::ranges::move(
        answered->values.bits, std::back_inserter(answer.values.bits));
    std::ranges::move(
        answered->values.cycles, std::back_inserter(answer.values.cycles));
  }
  return answer;
}

auto RandomizeDescriptions::Begin() -> RandomizeStatement {
  if (texts_->HeldBytes() > kMostBytes) {
    texts_ = std::make_shared<StatedTexts>();
  }
  return RandomizeStatement(texts_);
}

}  // namespace lyra::runtime
