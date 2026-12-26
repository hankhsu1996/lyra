#pragma once

#include <cstdint>
#include <filesystem>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace lyra::test {

// Each line of SystemVerilog the program at `path` states some code at, as the
// file's name alone and the line: a row of its line tables, which a debugger
// looks up to stop at `file:line` and a profiler or a sanitizer's report reads
// to name the line of an address; or the call a function's code was copied
// into its caller at, which is the line such a report names for the caller's
// frame once the call itself has no code left. Lines of any other language are
// left out, so a runtime carrying line tables of its own adds nothing.
auto SourceLinesWithCode(const std::filesystem::path& path)
    -> std::set<std::pair<std::string, std::uint32_t>>;

// Each file there is under `dir`, in whichever language, that the program at
// `path` states some code at, by the path a debugger opens it at: a name that
// is not whole starts at the directory its unit states it was compiled in. A
// path the program states that leads to no file is left out.
auto SourcePathsWithCode(
    const std::filesystem::path& path, const std::filesystem::path& dir)
    -> std::set<std::filesystem::path>;

// Each index of names the program at `path` carries that covers fewer than
// all its compile units, as the count of units it covers. A debugger takes an
// index as the one of the whole program, so where several were linked side by
// side gdb drops them all, warning that the length is not the section's.
auto NameIndexesCoveringPart(const std::filesystem::path& path)
    -> std::vector<std::uint32_t>;

}  // namespace lyra::test
