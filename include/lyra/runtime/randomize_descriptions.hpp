#pragma once

#include <cstddef>
#include <cstdint>
#include <deque>
#include <memory>
#include <optional>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_problem.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/randomize_work.hpp"

namespace lyra::runtime {

// What the `randomize()` calls of a run have stated, and what each statement
// was found to ask, so that a call stating what an earlier one did is answered
// from it (LRM 18.6.1, 18.12). What is found follows from a text, the values of
// its inputs and how much work its questions plan on, so which calls came
// before changes how long a call takes and never what it draws (LRM 18.14).
//
// The texts form a tree, each thing told after those told before it, so two
// calls share what is found as far as they tell the same, and a call follows
// the text it states by comparing each thing with what was told there last.

// The words some inputs hold, by which what was found for them is found again.
struct InputWords {
  std::vector<std::uint64_t> words;

  auto operator==(const InputWords&) const -> bool = default;

  struct Hash {
    auto operator()(const InputWords& inputs) const -> std::size_t;
  };
};

// A question the program's code asked at a place of a text: what of the text
// its answer follows from, and the answer for each value of that part's inputs.
struct KnownAnswers {
  TextPart part;
  std::unordered_map<InputWords, std::int64_t, InputWords::Hash> answers;
};

// Part of a statement some draw of which follows from one before it, held as
// stated, which each draw works on a copy of; and what tells the constraints on
// each `randc` variable it chooses from others (LRM 18.4.2).
struct StatedDraws {
  ConstraintProblem problem;
  std::vector<std::pair<Place, std::size_t>> cycle_signatures;
};
// What a part of a statement comes to before anything is drawn, its variables
// and arrays named by their places in the part, and the work it took. Every
// call answered by it spends that, so that whether a call stops for want of
// work does not depend on what was stated before it.
struct PreparedPart {
  std::variant<StatementOutcome, IndependentDraws, StatedDraws> comes_to;
  std::size_t spent = 0;
};

// What some groups of a text all say, and what it comes to for each value of
// its inputs and each plan its questions may be worked out by.
struct GroupText {
  std::vector<Told> text;
  std::unordered_map<InputWords, PreparedPart, InputWords::Hash> prepared;
};
// Constraints and variables of a text that the text ties together, worked out
// apart from the rest of it. The values of its inputs may leave less tied,
// never more.
struct TextGroup {
  // Which of the texts of the groups it says.
  std::size_t says = 0;
  // Where in the whole each place of that is, and which words of the whole's
  // inputs are its own.
  std::vector<Place> places;
  std::vector<std::uint32_t> input_at;
  // The first variable it chooses, which its draws are ordered by.
  Place first;
};
// A text where a statement ended: its groups, each different thing they say,
// and how many bits it leaves the call to choose.
struct EndedText {
  std::vector<GroupText> texts;
  std::vector<TextGroup> groups;
  std::uint64_t open_bits = 0;
};

// The texts stated so far.
class StatedTexts {
 public:
  struct Node;
  // What was told after some text: the first thing told there, every other one
  // by its hash, and what was found where a statement ended there.
  struct After {
    Node* first = nullptr;
    std::unique_ptr<std::unordered_multimap<std::size_t, Node*>> others;
    std::unique_ptr<EndedText> ended;
  };
  struct Node {
    Told told;
    std::uint32_t input_words = 0;
    std::unique_ptr<KnownAnswers> asked;
    After after;
  };

  [[nodiscard]] auto Start() -> After& {
    return start_;
  }
  // The node where `told` follows `after`, made where nothing told it there.
  [[nodiscard]] auto Follow(After& after, Told told) -> Node&;

  // Counts `bytes` more held beside the nodes.
  void Count(std::size_t bytes) {
    held_bytes_ += bytes;
  }
  [[nodiscard]] auto HeldBytes() const -> std::size_t {
    return held_bytes_;
  }

 private:
  After start_;
  // A node stays where it is made, and a long text is not a deep object to
  // destroy.
  std::deque<Node> nodes_;
  std::size_t held_bytes_ = 0;
};

// What a statement comes to for one call, its variables and arrays named by
// their places in the text. It is read before the call states anything more.
class PreparedStatement {
 public:
  // Where it comes to something nothing is drawn for.
  [[nodiscard]] auto Settled() const -> const std::optional<StatementOutcome>& {
    return settled_;
  }
  [[nodiscard]] auto CycleSignatures() const
      -> std::vector<std::pair<Place, std::size_t>>;
  // Draws an answer or a step, where it is not settled. `cycles` holds the
  // cycle of every `randc` variable the statement chooses.
  [[nodiscard]] auto Draw(CallDraws& draws, const CyclesByPlace& cycles) const
      -> StatementOutcome;

 private:
  friend class RandomizeStatement;

  struct Group {
    const TextGroup* of;
    const PreparedPart* prepared;
  };
  std::optional<StatementOutcome> settled_;
  std::vector<Group> groups_;
};

class TextLinks;

// One statement as a call makes it: each thing the program's code tells, the
// words of its inputs beside it.
class RandomizeStatement {
 public:
  explicit RandomizeStatement(std::shared_ptr<StatedTexts> texts);
  ~RandomizeStatement();
  RandomizeStatement(const RandomizeStatement&) = delete;
  auto operator=(const RandomizeStatement&) -> RandomizeStatement& = delete;
  RandomizeStatement(RandomizeStatement&&) noexcept;
  auto operator=(RandomizeStatement&&) noexcept -> RandomizeStatement&;

  // Tells `told`, whose inputs hold `inputs`, and answers its place.
  template <class T>
  auto Tell(const T& told, std::span<const std::uint64_t> inputs = {})
      -> Place {
    StatedTexts::Node* node = at_->first;
    const T* before = node == nullptr ? nullptr : std::get_if<T>(&node->told);
    if (before == nullptr || !(*before == told)) {
      node = &texts_->Follow(*at_, Told(told));
    }
    return Enter(*node, inputs);
  }
  // Asks `question` of the value told at `of`. `work` bounds what the answer
  // may take.
  [[nodiscard]] auto Ask(Question question, Place of, const RandomizeWork& work)
      -> std::int64_t;

  // What the statement comes to, `work` being the call's.
  [[nodiscard]] auto Prepare(RandomizeWork& work) -> PreparedStatement;
  // How many bits it leaves the call to choose.
  [[nodiscard]] auto OpenBits() -> std::uint64_t;

 private:
  auto Enter(StatedTexts::Node& node, std::span<const std::uint64_t> inputs)
      -> Place;
  [[nodiscard]] auto Ended() -> EndedText&;
  // How the text stated so far hangs together, asked only where something is
  // not found.
  [[nodiscard]] auto Links() -> TextLinks&;
  // Makes `key_` the words of the inputs at `input_at`.
  void KeyOf(std::span<const std::uint32_t> input_at);
  // What `says` comes to where its inputs hold the words of `key_`, as `work`
  // plans its next question, which is not spent of it.
  [[nodiscard]] auto Prepared(GroupText& says, const RandomizeWork& work)
      -> const PreparedPart&;

  std::shared_ptr<StatedTexts> texts_;
  StatedTexts::After* at_;
  // What was told at each place, and where its inputs start among the words.
  std::vector<StatedTexts::Node*> told_;
  std::vector<std::uint32_t> input_at_;
  std::vector<std::uint64_t> inputs_;
  std::unique_ptr<TextLinks> links_;
  // Storage kept between lookups.
  InputWords key_;
};

// The run's own.
class RandomizeDescriptions {
 public:
  // A statement at its start. Once what is kept passes a bound it is let go
  // whole and gathered again (as RE2 resets the state cache of a DFA), which a
  // statement under way does not see, since it holds the texts it began on.
  [[nodiscard]] auto Begin() -> RandomizeStatement;

 private:
  // Room for what a generator of whole programs states over a run, since what
  // is let go is worked out again.
  static constexpr std::size_t kMostBytes = std::size_t{64} << 20U;

  std::shared_ptr<StatedTexts> texts_ = std::make_shared<StatedTexts>();
};

}  // namespace lyra::runtime
