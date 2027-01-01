#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/base/id.hpp"

namespace lyra::mir_transform {

// A part of a variable, and a variable, among those the processes asked about
// name: equal ids are one.
using PartId = base::Id<struct PartIdTag>;
using VariableId = base::Id<struct VariableIdTag>;

// Positions `[first, end)` of a value: bits of a packed value, elements of an
// array.
struct PositionRange {
  std::int64_t first = 0;
  std::int64_t end = 0;
};

// A part of a variable: the variable, the elements or members stepped through
// to a value inside it, and which positions of that value, all of them where
// `run` is absent. Where `known` is false an object's own indices say which
// part it is, and two of them can be told to be one part by their ids alone.
// `extent` is how many positions the value stepped to has, where its type says.
struct VariablePart {
  PartId id;
  VariableId variable;
  std::vector<std::int64_t> steps;
  std::optional<PositionRange> run;
  std::optional<std::int64_t> extent;
  bool known = true;
};

// A part a process writes, and whether it writes all of it or only somewhere
// inside.
struct PartWritten {
  VariablePart part;
  bool whole = false;
};

// What a process that may run with others as one reads and writes. One whose
// inputs are an implicit list does not wait for what it writes itself (LRM
// 9.2.2.2.1), as `ignores_its_writes` says.
struct ProcessAccesses {
  std::vector<VariablePart> reads;
  std::vector<PartWritten> writes;
  bool ignores_its_writes = false;
  bool is_idempotent = false;
};

// Processes to run as one, by their positions among those asked about, each
// after those writing what it reads; and the parts they read that none of them
// writes, each once.
struct ProcessGroup {
  std::vector<std::size_t> members;
  std::vector<PartId> waits_for;
};

// The groups of two or more among `processes` that rest on exactly the same
// values from outside, by the rule `MergeProcesses` states. Every other process
// of the object is outside, so a value of theirs one of `processes` reads is a
// value from outside.
[[nodiscard]] auto GroupsRestingOnTheSame(
    std::span<const ProcessAccesses> processes) -> std::vector<ProcessGroup>;

}  // namespace lyra::mir_transform
