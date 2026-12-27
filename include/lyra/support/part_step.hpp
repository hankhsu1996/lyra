#pragma once

#include <cstddef>
#include <cstdint>
#include <utility>

namespace lyra::support {

// What one step of the way into a part of a variable selects: an element of
// an array by its position (LRM 7.4), a member of a structure (LRM 7.2), a
// member of a tagged union (LRM 7.3.2), a character of a string (LRM 6.16), or
// an entry of an associative array (LRM 7.8). A member of an untagged union is
// no step of the way, being a view of the union's one storage (LRM 7.3).
enum class PartStep : std::uint8_t {
  kElement,
  kComponent,
  kTaggedMember,
  kCharacter,
  kAssocElement,
};

// Whether the path naming a part goes on through a step of one kind, a step
// being its number -- an element's position, a member's index -- or stops
// there and stands for the whole of what the step selects from: once for the
// part a wait watches, or a procedure reports it reads or writes, and once for
// the part a write reports it changed.
//
// The two differ only where a write of the part changes more than the part.
// Every member of a tagged union lies in one storage (LRM 7.3.2), so a write of
// a member changes the union, while a wait on a member watches that member; a
// write of
// a character is a write of the string. An entry of an associative array has
// no position (LRM 7.8), so neither path names it. A part's written path is so
// a prefix of its own watched path, and a write, which wakes the waits on what
// it reports, on what that lies in and on what lies in it, reaches every wait
// on a part it can change: a write of `u.a` the wait on `u.b`.
//
// The wait's lowering and the write's steps both read this, so the two cannot
// name one part by different paths.
struct StepFollowing {
  bool watched;
  bool written;
};

// How many steps a path names a part by. A part further in is named by the
// larger one those steps reach, so a write there does not say which part inside
// it changed, and a wait on the part has to compare its value. Every wait and
// every write holds a path of this size by value, so the bound trades what each
// of them costs against how deep a part is told exactly.
inline constexpr std::size_t kMaxPathSteps = 6;

// A part is handed to the library as the steps that reach it and a run of
// positions within the value they reach: its first position and how many there
// are. A run of none names nothing, as a select lying wholly outside what it
// selects from does (LRM 7.4.5, 11.5.1); this count names no run at all, the
// whole of what the steps reach.
inline constexpr std::int64_t kWholePartCount = -1;

[[nodiscard]] constexpr auto FollowingOf(PartStep step) -> StepFollowing {
  switch (step) {
    case PartStep::kElement:
    case PartStep::kComponent:
      return {.watched = true, .written = true};
    case PartStep::kTaggedMember:
    case PartStep::kCharacter:
      return {.watched = true, .written = false};
    case PartStep::kAssocElement:
      return {.watched = false, .written = false};
  }
  std::unreachable();
}

}  // namespace lyra::support
