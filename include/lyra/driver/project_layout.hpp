#pragma once

#include <algorithm>
#include <array>
#include <cstdint>
#include <filesystem>
#include <iterator>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/source/source_manager.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::driver {

// How hard the design's own code is optimized, whichever backend compiles it:
// the levels clang's `-O` names, each the pipeline LLVM runs at that level. A
// lower level pays less compile on every edit and a higher one less run time.
// Without link-time optimization the runtime is the prebuilt, optimized library
// at every level; with it, the runtime is optimized at this level too. Above
// the lowest, a parameter every object of a unit holds alike is also compiled
// as its value, as an optimizer propagates an argument every caller passes
// alike, so a body then depends on what every instance of its unit is handed.
enum class OptimizationLevel : std::uint8_t { kO0, kO1, kO2, kO3 };

// Whether the design is optimized together with the runtime it calls, at the
// link, as clang names its kinds of link-time optimization. It is a choice of
// its own, apart from the level: what it buys depends on the design, and what
// it costs is a whole optimization again at the link.
enum class LinkTimeOptimization : std::uint8_t { kNone, kThin };

// What a build states of the code it compiles for a debugger, a profiler and a
// sanitizer's report, as rustc's `-C debuginfo` names its levels: nothing, or
// the source file and line of every address, and the function holding it. A
// build stating lines reads where every piece of the code it compiles lies, so
// text moved within a body changes what that body compiles to.
enum class DebugInfo : std::uint8_t { kNone, kLineTablesOnly };

// What a lowering of the pieces of source `positions` places states for a
// debugger under `debug_info`, a file named other than whole starting at
// `compilation_directory`.
[[nodiscard]] inline auto LineTablesFor(
    DebugInfo debug_info, const source::PresumedLocs& positions,
    const std::filesystem::path& compilation_directory)
    -> std::optional<source::LineTables> {
  switch (debug_info) {
    case DebugInfo::kNone:
      return std::nullopt;
    case DebugInfo::kLineTablesOnly:
      return source::LineTables{
          .positions = &positions,
          .compilation_directory = compilation_directory};
  }
  std::unreachable();
}

// What a compile of the design's code, or of code built beside it, is told
// that changes what it produces: how hard it optimizes and what it states for
// a debugger, which clang keeps among its `CodeGenOptions`, and what it checks
// the code for, which clang keeps beside them as its sanitizers.
struct CodeGenOptions {
  OptimizationLevel optimization = OptimizationLevel::kO0;
  DebugInfo debug_info = DebugInfo::kNone;
  support::Sanitizer sanitizer = support::Sanitizer::kNone;
};

// A precompiled header and the translation unit including it must be compiled
// alike, so every level names a flag: a compiler's default is not something
// two command lines can be checked against.
[[nodiscard]] constexpr auto OptimizationFlag(OptimizationLevel optimization)
    -> std::string_view {
  switch (optimization) {
    case OptimizationLevel::kO0:
      return "-O0";
    case OptimizationLevel::kO1:
      return "-O1";
    case OptimizationLevel::kO2:
      return "-O2";
    case OptimizationLevel::kO3:
      return "-O3";
  }
  std::unreachable();
}

// Whether to run the emitted C++ through a formatter before writing it. Named
// rather than a bare bool so a call site says which it means.
enum class SourceFormatting : std::uint8_t { kOff, kOn };

// Relative layout and build recipe of a self-contained emitted C++ project.
// Shared by the `build.sh` the project ships and the build `build` and `run`
// drive themselves, so the two never drift.
inline constexpr std::string_view kRuntimeIncludeDir = "runtime/include";
inline constexpr std::string_view kRuntimeLibDir = "runtime/lib";
inline constexpr std::string_view kRuntimeLibFile = "libcpp_runtime.a";
inline constexpr std::string_view kRuntimeCacheDir = "runtime/cache";
// The notices of what the project holds -- the runtime and its design's
// libraries -- the text the program it builds prints.
inline constexpr std::string_view kNoticesFile = "NOTICES";
// Where a project keeps the runtime's own sources, which its compiler builds
// beside the design where it optimizes the two as one program or checks the
// program's memory, with a list of those a build compiles, each with the macros
// its own library defines for it, and the include directories and macros every
// such compile is told.
inline constexpr std::string_view kRuntimeSourceDir = "runtime/src";
inline constexpr std::string_view kRuntimeSourceList = "sources.txt";
inline constexpr std::string_view kRuntimeIncludeDirList = "include_dirs.txt";
inline constexpr std::string_view kRuntimeDefineList = "defines.txt";
// Where among those sources Lyra's own lie. They are written against the
// headers a design's files include, so each is compiled as one of those is; the
// rest are other libraries', which read none of them.
inline constexpr std::string_view kRuntimeOwnSourceDir = "src/lyra";
// Where a compiled object lands. Every source is compiled on its own so that a
// build may work on several at once, which needs somewhere for a finished one
// to wait until the link reads them all. A foreign source's object sits under
// this directory too, in a subdirectory of its own, because the design's own
// names and the user's are two name spaces and nothing forbids a collision
// between them.
inline constexpr std::string_view kObjectDir = "obj";
inline constexpr std::string_view kProgramName = "program";
inline constexpr std::string_view kCxxStandardFlag = "-std=c++23";
// The design's code is read without type-based aliasing. A member of an
// untagged union is written through one type and read through another (LRM
// 7.3.2), which C++ gives a meaning only where the access names the union, and
// a member is reached through a reference to it; the execution backend states
// no aliasing by type either, so both read the program alike.
inline constexpr std::string_view kNoTypeBasedAliasingFlag =
    "-fno-strict-aliasing";
// A real's arithmetic is the IEEE 754 one of its width (LRM 6.12), so a product
// and the sum reading it are rounded each on its own. A compiler allowed to
// contract them into one fused multiply-add rounds once, which is a different
// answer; GCC contracts by default wherever the target has the instruction.
inline constexpr std::string_view kNoFloatContractionFlag = "-ffp-contract=off";
// What a scope of the design hierarchy describes of its storage -- a data
// object, the target a disable of one of its blocks ends -- is found by how far
// into the scope's object it lies, which the design's code states as `offsetof`
// of the class declaring it. That class is no standard-layout class, so the
// standard leaves the macro to the implementation ([support.types.layout]/1);
// GCC and clang both answer it for a member the class declares itself, the only
// kind it is asked of, and warn that they do, as protobuf's generated code
// tells them not to. The flag is told every compile rather than the warning
// silenced around each use, because GCC takes no diagnostic pragma inside an
// expression (GCC bug 60875).
inline constexpr std::string_view kOffsetOfAnyClassFlag =
    "-Wno-invalid-offsetof";
// Whose layout a directory a host link keeps its per-module compiles in has:
// LLVM's ThinLTO cache, which a host clang's linker writes under keys carrying
// the LLVM release, or GCC's incremental one.
enum class LinkTimeCache : std::uint8_t { kLlvm, kGcc };

// What a link is told, followed directly by a directory, to keep what it
// compiled per module there, so that a link after an edit compiles only the
// modules whose code or imports changed.
struct LinkTimeCacheFlag {
  std::string_view spelling;
  LinkTimeCache layout;
};

// One way a host compiler and the linker it drives can be told to optimize a
// program whole at the link: what every compile is told, which the link is
// told as well; what the link is told, followed directly by a count, to
// optimize that many partitions at once; and how the link keeps its cache
// where it can.
struct LinkTimeForm {
  std::string_view compile;
  std::string_view width;
  std::optional<LinkTimeCacheFlag> cache;
};

// Every such way, in the order a build tries them; the first a compiler and
// its linker accept is the one taken. The compiler's driver names no cache, so
// each linker's own spelling is a form of its own: the gold plugin's, which
// bfd and mold read too, then lld's, which refuses the plugin's. GCC refuses
// ThinLTO's spelling, so one list serves either compiler without asking which
// it is. A link left to itself optimizes on every processor, so each is told
// the build's width in its compiler's driver's own spelling, which clang hands
// whichever linker it drives in that linker's.
inline constexpr std::array<LinkTimeForm, 5> kLinkTimeForms{{
    {.compile = "-flto=thin",
     .width = "-flto-jobs=",
     .cache =
         LinkTimeCacheFlag{
             .spelling = "-Wl,-plugin-opt,cache-dir=",
             .layout = LinkTimeCache::kLlvm}},
    {.compile = "-flto=thin",
     .width = "-flto-jobs=",
     .cache =
         LinkTimeCacheFlag{
             .spelling = "-Wl,--thinlto-cache-dir=",
             .layout = LinkTimeCache::kLlvm}},
    {.compile = "-flto=thin", .width = "-flto-jobs=", .cache = std::nullopt},
    {.compile = "-flto=auto",
     .width = "-flto=",
     .cache =
         LinkTimeCacheFlag{
             .spelling = "-flto-incremental=", .layout = LinkTimeCache::kGcc}},
    {.compile = "-flto=auto", .width = "-flto=", .cache = std::nullopt},
}};

// The program a build compiles and links with each form to learn whether the
// compiler and its linker accept it. Its object is bitcode alone, so a link
// that cannot optimize at the link cannot link it at all. It holds no single
// quote, since the project's recipe writes it out quoted so.
inline constexpr std::string_view kLinkTimeProbe = "int main() { return 0; }\n";
// How every compile of the design's own code reads it.
inline constexpr std::array<std::string_view, 4> kDesignCompileFlags{
    kCxxStandardFlag, kNoTypeBasedAliasingFlag, kNoFloatContractionFlag,
    kOffsetOfAnyClassFlag};

// What a host compile and a host link are told to check a program with
// `sanitizer`: the compiler's own sanitizer, which its driver links its own
// runtime for, and every frame kept so a report can name where each read was
// made.
[[nodiscard]] inline auto SanitizerCompileFlags(support::Sanitizer sanitizer)
    -> std::vector<std::string> {
  switch (sanitizer) {
    case support::Sanitizer::kNone:
      return {};
    case support::Sanitizer::kAddress:
      return {"-fsanitize=address", "-fno-omit-frame-pointer"};
  }
  std::unreachable();
}
[[nodiscard]] inline auto SanitizerLinkFlags(support::Sanitizer sanitizer)
    -> std::vector<std::string> {
  switch (sanitizer) {
    case support::Sanitizer::kNone:
      return {};
    case support::Sanitizer::kAddress:
      return {"-fsanitize=address"};
  }
  std::unreachable();
}

// What a host compile is told to state `debug_info`. `-g1` is the one
// spelling clang and GCC both read as line tables with no local variable:
// clang states the lines alone, GCC beside them the functions and external
// variables.
[[nodiscard]] inline auto DebugInfoCompileFlags(DebugInfo debug_info)
    -> std::vector<std::string> {
  switch (debug_info) {
    case DebugInfo::kNone:
      return {};
    case DebugInfo::kLineTablesOnly:
      return {"-g1"};
  }
  std::unreachable();
}

// What a host compile is told by `options`, after whatever says how its
// language is read.
[[nodiscard]] inline auto CodeGenCompileFlags(const CodeGenOptions& options)
    -> std::vector<std::string> {
  std::vector<std::string> flags{
      std::string(OptimizationFlag(options.optimization))};
  std::ranges::move(
      DebugInfoCompileFlags(options.debug_info), std::back_inserter(flags));
  std::ranges::move(
      SanitizerCompileFlags(options.sanitizer), std::back_inserter(flags));
  return flags;
}

// What every compile of the design's own code is told under `options`.
[[nodiscard]] inline auto DesignCompileFlags(const CodeGenOptions& options)
    -> std::vector<std::string> {
  std::vector<std::string> flags(
      kDesignCompileFlags.begin(), kDesignCompileFlags.end());
  std::ranges::move(CodeGenCompileFlags(options), std::back_inserter(flags));
  return flags;
}

// What every compile of a C source the runtime carries is told under
// `options`. The host compiler is a C++ driver, which reads a `.c` file as C++
// unless told its language, and nothing of how the design's own code is read
// applies to it: it is compiled in the C standard the compiler defaults to, as
// the runtime's own build compiles it.
[[nodiscard]] inline auto RuntimeCCompileFlags(const CodeGenOptions& options)
    -> std::vector<std::string> {
  std::vector<std::string> flags{"-x", "c"};
  std::ranges::move(CodeGenCompileFlags(options), std::back_inserter(flags));
  return flags;
}

// Where a compile is offered the prepared prelude: a header holding one include
// of the prelude, which every compile is told to include first, and the
// prepared header beside it under its name and `kPreparedHeaderSuffix`. That is
// the one spelling GCC reads and clang reads too, so a compile is offered a
// prepared header the same way whichever compiler it runs.
inline constexpr std::string_view kPreludeOfferHeader = "pch/prelude.hpp";
inline constexpr std::string_view kPreparedHeaderSuffix = ".gch";
// The foreign boundary surface a user's foreign sources compile against: the
// generated DPI-C prototypes (LRM 35), and the standard's headers they and VPI
// (LRM 36 to 38) are spelled in. All sit at the project root so one include
// path reaches them.
inline constexpr std::string_view kDpiAbiHeader = "dpi.h";
inline constexpr std::array<std::string_view, 4> kStandardHeaders = {
    "svdpi.h", "vpi_user.h", "sv_vpi_user.h", "vpi_compatibility.h"};
// The header of the TF routines, which IEEE 1364-2005 deprecated and IEEE 1800
// does not include (LRM 36.1, C.2.1). Foreign code written for older tools
// includes it and calls nothing from it, so it is written beside the others
// declaring nothing, and a call of a TF routine fails to compile or to link
// with an error naming the routine.
inline constexpr std::string_view kTfRoutinesHeader = "veriuser.h";
// Where a portable project keeps its copies of the user's DPI-C link inputs,
// so the directory builds on another machine without reaching back to their
// originals, and where its program finds a shared library among them when it
// runs.
inline constexpr std::string_view kDpiInputDir = "dpi";

}  // namespace lyra::driver
