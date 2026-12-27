#pragma once

#include <array>
#include <cstdint>
#include <optional>
#include <span>

#include "lyra/support/part_step.hpp"

namespace lyra::runtime {

// The path from a variable to one part of it: one step for each member or
// element selected on the way (LRM 7.2, 7.4), each step being the member's
// index or the element's ordinal. The empty path is the whole variable. A wait
// holds the path of the part it watches and a write the path of the part it
// lands in, and the two are about the same storage exactly where one path is a
// prefix of the other.
//
// A path holds a bounded number of steps, each of bounded size. Where the way
// to a part cannot be followed any further -- past either bound, or by a
// select no step stands for, as into an entry of an associative array (LRM
// 7.8) -- the path stops there and is inexact: the part meant is the one the
// path reaches or something inside it. So an inexact path only ever stands for
// more storage than the source wrote, never for less.
//
// Every member function is defined in the library: a unit writing a part of a
// variable builds and extends these, and a definition written here would be
// compiled again by each such unit. The path of the whole variable is all zero
// and copying one is copying its bytes, so a path is built by
// value-initializing it and has no constructor, copy or destructor of its own
// to define anywhere.
class PartPath {
 public:
  // The path of `steps`, in order.
  [[nodiscard]] static auto FromSteps(std::span<const std::int64_t> steps)
      -> PartPath;

  // The path of one step, to the child `step` stands for.
  [[nodiscard]] static auto Child(std::uint64_t step) -> PartPath;

  // The path to the element at `ordinal`, inexact where the position names no
  // element.
  [[nodiscard]] static auto Element(std::optional<std::int64_t> ordinal)
      -> PartPath;

  // The path of a select no step stands for.
  [[nodiscard]] static auto Inexact() -> PartPath;

  // The path a write reports it changed when it steps to the part of the kind
  // `step`, numbered `number`: the step, where a written path follows that
  // kind, and otherwise the stop there, inexact, as it is where the number
  // names no part.
  [[nodiscard]] static auto Written(
      support::PartStep step, std::optional<std::int64_t> number) -> PartPath;

  // The path to the value the part this path reaches is an element or a member
  // of: this one without its last step. Asked only of an exact path of at least
  // one step.
  [[nodiscard]] auto Parent() const -> PartPath;

  // This path followed by `further`.
  [[nodiscard]] auto Join(const PartPath& further) const -> PartPath;

  // Makes this path go on by `further`.
  void Extend(const PartPath& further);

  [[nodiscard]] auto Steps() const -> std::span<const std::uint32_t>;

  [[nodiscard]] auto IsInexact() const -> bool;

  // Whether this is the path of the whole variable and nothing less.
  [[nodiscard]] auto IsWhole() const -> bool;

  // Whether the part this path reaches is the one `other` reaches or one that
  // part lies in.
  [[nodiscard]] auto IsPrefixOf(const PartPath& other) const -> bool;

  // This path with `prefix` taken off its front: the same part, reached from
  // the part `prefix` reaches.
  [[nodiscard]] auto StripPrefix(const PartPath& prefix) const -> PartPath;

  [[nodiscard]] auto operator==(const PartPath& other) const -> bool;

 private:
  void Append(std::uint64_t step);

  std::array<std::uint32_t, support::kMaxPathSteps> steps_;
  std::uint8_t depth_;
  bool inexact_;
};

// Adjacent positions of a value in its own numbering -- bits of a packed value
// from its least significant one, elements of an array from its first --
// counted from `first`, which a select's position may put partly or wholly
// outside what they are taken within (LRM 7.4.5, 11.5.1).
struct PositionRun {
  std::int64_t first = 0;
  std::int64_t count = 0;

  auto operator<=>(const PositionRun&) const = default;
};

// The position one past the last of `run`, or the last position there is where
// the run reaches past it.
[[nodiscard]] auto EndOf(PositionRun run) -> std::int64_t;

// The part of `run` that lies within `within` (LRM 7.4.5, 11.5.1): none where
// the two do not meet, which is then at the edge of `within` nearest `run`.
[[nodiscard]] auto Within(PositionRun run, PositionRun within) -> PositionRun;

// A part of a variable as the library names it: the path to the storage the
// part's value is laid out in, and the run of positions within that value it
// is, none where it is the whole of it. A wait watches one and an implicit
// list leaves one out; a reference names the first half alone, since only a
// part with storage identity is lent (LRM 13.5.2).
struct VariablePart {
  PartPath path{};
  std::optional<PositionRun> run;
};

}  // namespace lyra::runtime
