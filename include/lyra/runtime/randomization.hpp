#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/randomize_work.hpp"

namespace lyra::runtime {

// How a random array's size is read and changed: `max_size` is the most
// elements its declaration lets it hold (LRM 7.10.5), `count` answers how many
// it holds now, `resize` makes it `count` elements big, and `snapshot` answers
// how to make it what it holds now again, its elements at any depth included.
struct ArrayResizer {
  std::int64_t max_size;
  std::function<std::size_t()> count;
  std::function<void(std::size_t count)> resize;
  std::function<std::function<void()>()> snapshot;
};

// What a run's command line says of how `randomize()` draws.
class RandomizeSettings {
 public:
  // How many nodes each decision diagram of a constraint's solutions may make
  // before a call leaves the constraints that do not fit out of it and checks
  // them on each draw instead, unless the command line says otherwise. A call
  // that comes to need another way has first spent what this allows, and few
  // problems are counted within some times as much that are not within this.
  static constexpr std::size_t kDefaultNodeBudget = std::size_t{1} << 18U;
  // The option of a run's command line, `+lyra+randomize+nodes=<count>`, that
  // says otherwise.
  static constexpr std::string_view kNodeBudgetOption = "lyra+randomize+nodes=";

  // The option that makes a call stop where it cannot give every solution an
  // equal chance.
  static constexpr std::string_view kUniformOnlyOption =
      "lyra+randomize+uniform";

  explicit RandomizeSettings(std::span<const std::string> plusargs);

  // Whether a call may only draw where every solution is as likely as any
  // other (LRM 18.5.9), stopping as a limit of the tool where it cannot.
  // Otherwise it gives a solution all the same, and says so.
  [[nodiscard]] auto UniformOnly() const -> bool {
    return uniform_only_;
  }

  // The work one call may do: some times what making the budget's nodes takes.
  // A budget below the default lowers none of it, since the less a call counts,
  // the more it has left to check.
  [[nodiscard]] auto WorkOfACall() const -> RandomizeWork;
  // What the command line gave as the budget where it is no count, which
  // leaves the budget as it was.
  [[nodiscard]] auto UnreadNodeBudget() const
      -> const std::optional<std::string>& {
    return unread_node_budget_;
  }

 private:
  bool uniform_only_ = false;
  std::size_t node_budget_ = kDefaultNodeBudget;
  std::optional<std::string> unread_node_budget_;
};

// A part of a random variable as its owner names it: the variable the source
// declares, then the steps that reach the part from it, none for the variable
// itself. A random variable is a tree of parts (LRM 18.4): a structure's
// members, an array's elements, an associative array's entries. An owner names
// a property by its offset within its object, where every property lies at a
// place its class fixes, so a copy of the object (LRM 8.12) names its own
// alike, and any other variable by its address. A part is named by its steps
// rather than its own storage, which moves when an array holding it is resized
// and is then free for another part (LRM 18.8). An entry is named by its index
// (LRM 7.8), as the words that order it, since it has no position.
struct RandomVariablePath {
  struct Member {
    std::uint32_t member;
    auto operator==(const Member&) const -> bool = default;
  };
  struct Element {
    std::size_t position;
    auto operator==(const Element&) const -> bool = default;
  };
  struct Entry {
    std::vector<std::uint64_t> index;
    auto operator==(const Entry&) const -> bool = default;
  };
  using Step = std::variant<Member, Element, Entry>;

  std::uintptr_t declared;
  std::vector<Step> steps;

  auto operator==(const RandomVariablePath&) const -> bool = default;

  // The same path one step deeper.
  [[nodiscard]] auto Into(Step step) const -> RandomVariablePath {
    RandomVariablePath deeper = *this;
    deeper.steps.push_back(std::move(step));
    return deeper;
  }

  // Whether this path is `other` or reaches a part within it.
  [[nodiscard]] auto Within(const RandomVariablePath& other) const -> bool {
    return declared == other.declared && steps.size() >= other.steps.size() &&
           std::ranges::equal(
               std::span(steps).first(other.steps.size()), other.steps);
  }

  struct Hash {
    auto operator()(const RandomVariablePath& path) const -> std::size_t;
  };
};

class RandomizationModes;

// A part of a random variable as a call names it, across every owner it
// reaches: whose part it is, and the path that owner names it by.
struct RandomPart {
  RandomizationModes* owner = nullptr;
  RandomVariablePath path;

  auto operator==(const RandomPart&) const -> bool = default;

  struct Hash {
    auto operator()(const RandomPart& part) const -> std::size_t;
  };
};

// What one owner keeps of its randomization between calls: which parts of its
// random variables and which constraint blocks are switched off (LRM 18.8,
// 18.9), and where each of its `randc` parts is in its cycle (LRM 18.4.2). An
// object keeps one for its own properties and blocks; the run keeps one for
// every static property and static block, whose state every object of the
// class shares (LRM 18.4.2, 18.5.10).
//
// A part of a variable is named by a `RandomVariablePath`, and a block by its
// name, which is one block's across a class and every class extending it (LRM
// 18.5.2). Switching a part switches every part within it, and switching the
// owner switches every part it has (LRM 18.8), so a part's mode is what the
// latest call reaching it set: the setting kept for the nearest part around it,
// itself included, and the owner's otherwise. A setting is kept only for a
// part a call named, and one call replaces every setting within the part it
// names, so what is kept grows with the calls a program makes and never with
// how many parts a call reaches. A block's mode is the setting kept for it,
// and the owner's otherwise (LRM 18.9).
class RandomizationModes {
 public:
  [[nodiscard]] auto RandEnabled(const RandomVariablePath& part) const -> bool;
  void SetRand(const RandomVariablePath& part, bool on);
  void SetAllRand(bool on);
  // The array at `array` holds only its first `count` elements now, so the
  // mode and the cycle of every part within a later element are forgotten: an
  // element it gains later is new, and starts on (LRM 18.4).
  void ForgetFrom(const RandomVariablePath& array, std::size_t count);

  [[nodiscard]] auto ConstraintEnabled(const std::string& block) const -> bool;
  void SetConstraint(const std::string& block, bool on);
  void SetAllConstraints(bool on);

  // The cycle of the `randc` part `part`, over the positions `width` bits
  // hold or the first `count` of them.
  [[nodiscard]] auto CycleOf(
      const RandomVariablePath& part, std::uint64_t width,
      std::optional<std::uint64_t> count) -> ConstraintCycle&;

 private:
  bool rand_default_ = true;
  std::unordered_map<RandomVariablePath, bool, RandomVariablePath::Hash>
      rand_settings_;
  bool constraint_default_ = true;
  std::unordered_map<std::string, bool> constraint_settings_;
  std::unordered_map<
      RandomVariablePath, ConstraintCycle, RandomVariablePath::Hash>
      cycles_;
};

// The run's own, for static properties and static blocks.
[[nodiscard]] auto StaticRandomizationModes() -> RandomizationModes&;

}  // namespace lyra::runtime
