#pragma once

// Building and running one design written elsewhere, and judging what it did
// by everything its authors wrote to judge it: how the run ended, what it
// reported, and the check the design came with.

#include <filesystem>
#include <string>
#include <variant>
#include <vector>

#include "tests/framework/external_design.hpp"

namespace lyra::test {

// A case that built, ran, and passed every check of itself.
struct GotAllTheWay {};

// A step still going when its time was up, and what it had said by then.
struct OutOfTime {
  DesignStep at;
  std::string said;
};

using CaseEnd = std::variant<GotAllTheWay, DesignStop, OutOfTime>;

// The build of a case, as a shell command run from the directory its
// declaration is written to.
auto BuildCommand(const std::filesystem::path& lyra, const DesignCase& design)
    -> std::string;

// Builds the case in `work` and runs it there, ending at the first step that
// fails. A run that ended well is held to what it reported, since a failed
// assertion and `$error` (LRM 16.3, 20.10) say the design found itself wrong
// and leave the run to finish; then to the design's own check, which reads
// what the run printed from `_execute/stdout.log`; and then to the cycles it is
// said to take.
auto Carry(
    const std::filesystem::path& lyra, const DesignCase& design,
    const std::filesystem::path& work) -> CaseEnd;

// Of the front end's options the case in `work` was built with, each the front
// end reads it without all the same. Whether an option is needed is a question
// for the front end alone, so asking costs no lowering.
auto OptionsNotNeeded(
    const std::filesystem::path& lyra, const DesignCase& design,
    const std::filesystem::path& work) -> std::vector<std::string>;

}  // namespace lyra::test
