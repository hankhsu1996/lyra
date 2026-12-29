#include "lyra/driver/cpp_build.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdlib>
#include <expected>
#include <filesystem>
#include <format>
#include <fstream>
#include <functional>
#include <iterator>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <sstream>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/backend/cpp/api.hpp"
#include "lyra/backend/cpp/artifact.hpp"
#include "lyra/backend/cpp/type_operation_bodies.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/parallel.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/compiler/unit_pipeline.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/dpi/abi_header.hpp"
#include "lyra/driver/action_cache.hpp"
#include "lyra/driver/dpi_boundary.hpp"
#include "lyra/driver/file_output.hpp"
#include "lyra/driver/pch.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/driver/subprocess.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/observed/inputs.hpp"
#include "lyra/paths/within.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/statistics/statistics.hpp"
#include "lyra/status/status.hpp"
#include "lyra/support/runtime_prelude.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::driver {

namespace {

// Replace every `@KEY@` occurrence in `tpl` with its mapped substitution.
// Tokens left unbound are passed through unchanged (build.sh shell syntax
// uses `${VAR}` and `$VAR`, never the `@...@` form, so unbound tokens here
// are author bugs rather than legal shell).
auto SubstituteTokens(
    std::string_view tpl,
    std::span<const std::pair<std::string_view, std::string_view>> bindings)
    -> std::string {
  std::string out;
  out.reserve(tpl.size());
  std::size_t i = 0;
  while (i < tpl.size()) {
    if (tpl[i] != '@') {
      out.push_back(tpl[i]);
      ++i;
      continue;
    }
    const auto end = tpl.find('@', i + 1);
    if (end == std::string_view::npos) {
      out.append(tpl.substr(i));
      break;
    }
    // The key carries its own delimiters, so a binding is written and matched
    // in the one spelling the template uses.
    const auto key = tpl.substr(i, end - i + 1);
    bool replaced = false;
    for (const auto& [k, v] : bindings) {
      if (key == k) {
        out.append(v);
        replaced = true;
        break;
      }
    }
    if (!replaced) out.append(key);
    i = end + 1;
  }
  return out;
}

// build.sh as a raw-string template. `@TOKEN@` placeholders bind to the
// `project_layout` constants below. Shell `${VAR}` and `$VAR` pass through
// unchanged. The PCH section gates on three runtime checks: the caller not
// having asked to skip it, `sha1sum` being available (used to name a prepared
// header by every file it reads, so an edit to any of them produces a
// different cache file rather than reusing one built against what is no longer
// on disk), and the compiler preparing an empty header at all.
// Any failing check falls back to plain compilation; correctness is
// unaffected.
//
// The compile loop waits for a batch rather than replacing each finished job,
// because `wait -n` is not POSIX and this recipe may not assume a shell richer
// than /bin/sh. At one job the batch is one and the loop is sequential, which
// is why there is no second path for that case.
constexpr std::string_view kBuildScriptTemplate = R"sh(#!/bin/sh
# Build this self-contained Lyra C++ project.
#
#   usage: build.sh [--cxx <compiler>] [--no-pch] [-j <jobs>]
#
# The compiler that produced this project is baked in below and is the default.
# Nothing here reads the environment: what this script does is determined by the
# file plus its arguments, so a rebuild is reproducible and a stray $CXX in some
# shell cannot silently change which toolchain builds the design.
#
# Moving the project to a machine where that path means nothing? Pass --cxx. If
# the compiler is not a conforming C++23 implementation the build fails inside
# the runtime headers -- point --cxx at a wrapper script adding whatever it
# needs (--gcc-install-dir=, -stdlib=libc++, --sysroot=).
#
# Each unit is compiled on its own and the objects are linked. -j says how many
# of those compiles may run at once, and how many parts of the program a link
# optimizing it whole optimizes at once; -j 0 asks for one per processor. One at
# a time is the default, because a script that was told nothing cannot know
# what else is running on the machine.
#
# A precompiled header carrying the runtime surface is built on first run and
# reused on later rebuilds; --no-pch skips it. It lands inside the
# project and serves that project alone: what it holds is bound to the paths of
# the headers it was prepared from, and every project carries its own copy of
# those, which is what lets a directory be moved to another machine.
set -e
CXX="@CXX@"
NO_PCH=0
JOBS=1
while [ $# -gt 0 ]; do
  case "$1" in
    --cxx)
      if [ $# -lt 2 ]; then echo "build.sh: --cxx needs a value" >&2; exit 2; fi
      CXX="$2"; shift 2 ;;
    --no-pch) NO_PCH=1; shift ;;
    -j)
      if [ $# -lt 2 ]; then echo "build.sh: -j needs a value" >&2; exit 2; fi
      JOBS="$2"; shift 2 ;;
    *)
      echo "usage: build.sh [--cxx <compiler>] [--no-pch] [-j <jobs>]" >&2
      exit 2 ;;
  esac
done
case "$JOBS" in
  ''|*[!0-9]*) echo "build.sh: -j needs a count" >&2; exit 2 ;;
esac
if [ "$JOBS" = "0" ]; then
  JOBS=$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 1)
fi
USE_PCH=0
if [ "$NO_PCH" = "0" ] && command -v sha1sum >/dev/null 2>&1; then
  # Whether this compiler prepares a header, and which of the flags a prepared
  # header is better for it takes, each asked alone of an empty header: what a
  # command printed counts against it, so a flag warned of and ignored is not
  # taken. A flag goes on the command preparing the header, on every compile
  # against it, or on both, as its line says.
  P=@OBJDIR@/probe
  mkdir -p "$P"
  : > "$P/probe.hpp"
  takes() {
    OUT=$("$CXX" @STD@ $1 -xc++-header "$P/probe.hpp" -o "$P/probe.hpp@GCH@" \
      </dev/null 2>&1) &&
      [ -z "$OUT" ]
  }
  if takes ""; then
    USE_PCH=1
    PREPARE=""
    COMPILE=""
    while IFS='|' read -r flag reach; do
      if takes "$flag"; then
        case "$reach" in prepare|both) PREPARE="$PREPARE $flag" ;; esac
        case "$reach" in compile|both) COMPILE="$COMPILE $flag" ;; esac
      fi
    done <<FLAGS
@PCHFLAGS@
FLAGS
  fi
fi
PCH_FLAG=""
if [ "$USE_PCH" = "1" ]; then
  PRELUDE="@INCLUDE@/@PRELUDE@"
  PREP="@DESIGN_FLAGS@ $PREPARE"
  # A prepared header is named by everything that decided its contents, and by
  # nothing else: every file the prelude reads as this compiler reads it -- the
  # C++ library's and the system's as much as the runtime's, since a compiler
  # need not check those for itself -- and the command line below that says
  # what goes into it. A list that cannot be read whole prepares nothing.
  if DEPS=$("$CXX" @DESIGN_FLAGS@ -I @INCLUDE@ -M -MT prelude -xc++-header "$PRELUDE" 2>/dev/null) &&
    SUMS=$(printf '%s\n' "$DEPS" | sed -e 's/\\$//' -e 's/^prelude://' | tr ' ' '\n' |
      sed '/^$/d' | sort -u | xargs sha1sum 2>/dev/null); then
    FP=$( { printf '%s\n' "$SUMS"; echo "$PREP"; } | sha1sum | cut -c1-16)
    PCH="@CACHE@/prelude-${FP}"
    if [ ! -f "$PCH" ]; then
      mkdir -p "$(dirname "$PCH")"
      # Preparing one is an attempt like using one: a build that cannot have
      # the fast path takes the plain one instead of stopping, and a
      # half-written file goes so that the next build does not find it and
      # believe it.
      if ! "$CXX" $PREP -I @INCLUDE@ -xc++-header "$PRELUDE" -o "$PCH" 2>/dev/null; then
        rm -f "$PCH"
        USE_PCH=0
      fi
    fi
  else
    USE_PCH=0
  fi
  # Every compile is told to include a header holding one include of the
  # prelude, and finds the prepared header beside it under the name a compiler
  # looks for there; one that cannot use it refuses it, and the build compiles
  # again without it. Laying this out is an attempt too.
  if [ "$USE_PCH" = "1" ]; then
    if mkdir -p "$(dirname @OFFER@)" 2>/dev/null &&
      printf '#include "%s"\n' "@PRELUDE@" > @OFFER@ 2>/dev/null &&
      ln -sf "$(pwd)/$PCH" @OFFER@@GCH@ 2>/dev/null; then
      PCH_FLAG="-include @OFFER@ $COMPILE"
    fi
  fi
fi
mkdir -p @OBJDIR@
LOG=@OBJDIR@/compile.log
# Runs $1, which compiles a set of files, each offered the precompiled header.
# That header is an attempt and never a requirement, so it does not get to
# decide whether this build succeeds: where a compile failed, the set is compiled
# again the way that needs nothing prepared, and so is whatever comes after. If
# that works, the header was refused rather than the sources, and it goes so the
# next build prepares it afresh. Everything is compiled again rather than only
# what failed, because tracking that costs more shell than the rare path is
# worth. The log holds the last attempt alone.
compile() {
  STATUS=0
  : > "$LOG"
  "$1"
  if [ "$STATUS" -ne 0 ] && [ -n "$PCH_FLAG" ]; then
    PCH_FLAG=""
    STATUS=0
    : > "$LOG"
    "$1"
    if [ "$STATUS" -eq 0 ]; then rm -f "$PCH"; fi
  fi
}
reap() {
  for p in $PIDS; do
    wait "$p" || STATUS=1
  done
  PIDS=""
  LIVE=0
}
# Compiles the design's files; OBJS names the objects.
design() {
  OBJS=""
  PIDS=""
  LIVE=0
  for src in @SOURCES@; do
    OBJS="$OBJS @OBJDIR@/$src.o"
    "$CXX" @DESIGN_FLAGS@ -I @INCLUDE@ $PCH_FLAG $LTO -c "$src" \
      -o "@OBJDIR@/$src.o" >>"$LOG" 2>&1 &
    PIDS="$PIDS $!"
    LIVE=$((LIVE + 1))
    if [ "$LIVE" -ge "$JOBS" ]; then reap; fi
  done
  reap
}
# Compiles the runtime's own sources, which the project carries where it is
# optimized with them at the link or checked for a sanitizer, each told what the
# runtime's build states for it; RT_OBJS names the objects. Lyra's own read the
# headers a design's file does, so each is compiled as one of those is.
runtime() {
  RT=@RTSRC@
  RT_FLAGS=""
  while read -r flag dir; do RT_FLAGS="$RT_FLAGS $flag $RT/$dir"; done < "$RT/@RTINCS@"
  while read -r name; do RT_FLAGS="$RT_FLAGS -D$name"; done < "$RT/@RTDEFS@"
  mkdir -p @OBJDIR@/runtime
  RT_OBJS=""
  PIDS=""
  LIVE=0
  n=0
  # Each line is a source and the macros its own library defines for it.
  while read -r src defs; do
    n=$((n + 1))
    RT_OBJS="$RT_OBJS @OBJDIR@/runtime/$n.o"
    case "$src" in
      *.c) SRC_FLAGS="@C_FLAGS@" ;;
      @RTOWN@/*.cpp) SRC_FLAGS="@DESIGN_FLAGS@ -I @INCLUDE@ $PCH_FLAG" ;;
      *) SRC_FLAGS="@DESIGN_FLAGS@" ;;
    esac
    for name in $defs; do SRC_FLAGS="$SRC_FLAGS -D$name"; done
    "$CXX" $SRC_FLAGS $RT_FLAGS $LTO -c "$RT/$src" -o "@OBJDIR@/runtime/$n.o" \
      </dev/null >>"$LOG" 2>&1 &
    PIDS="$PIDS $!"
    LIVE=$((LIVE + 1))
    if [ "$LIVE" -ge "$JOBS" ]; then reap; fi
  done < "$RT/@RTLIST@"
  reap
}
# A project built to optimize at the link optimizes the design together with
# the runtime, whose sources it carries, in the first way this compiler and the
# linker it drives accept; a small program built each way in turn says which.
# Where none is, the program is built the plain way, with the prebuilt runtime.
# Once one is, the program is built that way, and a compile or link that then
# fails is the build's failure.
LTO=""
if [ "@LTO@" = "1" ]; then
  P=@OBJDIR@/probe
  mkdir -p "$P"
  printf '%s' '@PROBE@' > "$P/probe.cpp"
  while IFS='|' read -r compile width cache; do
    if "$CXX" $compile -O2 -c "$P/probe.cpp" -o "$P/probe.o" 2>/dev/null &&
      "$CXX" $compile ${width}1 ${cache:+${cache}$P/cache} "$P/probe.o" \
        -o "$P/probe" 2>/dev/null; then
      LTO="$compile"
      LTO_LINK="$compile ${width}$JOBS${cache:+ ${cache}@OBJDIR@/lto}"
      break
    fi
  done <<FORMS
@LTOFORMS@
FORMS
fi
compile design
# The program links the runtime compiled from its sources where it is optimized
# with it at the link, or checked for a sanitizer, since the library beside the
# project was compiled by another compiler.
RUNTIME=@LIBDIR@/@LIB@
if [ "$STATUS" -eq 0 ] && { [ -n "$LTO" ] || [ "@SANITIZE@" = "1" ]; }; then
  compile runtime
  RUNTIME="$RT_OBJS"
fi
# What the compiler said is kept back until the build is known to have failed,
# so that an attempt which was retried and succeeded says nothing at all. What
# gets shown is the last attempt, which needed nothing prepared and so describes
# the sources rather than the header.
if [ "$STATUS" -ne 0 ]; then cat "$LOG" >&2; exit 1; fi
@DPICOMPILE@if [ -n "$LTO" ]; then
  "$CXX" @OPT@ @SANLINK@ $LTO_LINK$OBJS $RUNTIME@DPIOBJS@ -o @PROG@
else
  "$CXX" @SANLINK@$OBJS@DPIOBJS@ $RUNTIME -o @PROG@
fi
)sh";

// Words as one shell list, space separated. A list with nothing in it renders
// as nothing, which is what lets the recipe hold no branch for a design that
// contributes none.
auto JoinWords(std::span<const std::string> words) -> std::string {
  std::string out;
  for (const std::string& word : words) {
    if (!out.empty()) out += " ";
    out += word;
  }
  return out;
}

// `word` as one shell word whatever it holds -- a macro's value with quotes or
// parentheses in it, a path with a blank -- single-quoted, with each quote it
// holds closed, escaped and reopened.
auto ShellWord(std::string_view word) -> std::string {
  std::string out = "'";
  for (const char c : word) {
    if (c == '\'') {
      out += "'\\''";
    } else {
      out += c;
    }
  }
  out += "'";
  return out;
}

// Where a DPI-C link input is copied into the project, relative to it: the
// copy of a file the link takes as it is, or the directory a source's files
// are laid out under.
auto DpiCopyRelPath(const DpiLinkInput& input) -> std::string {
  return std::format("{}/{}", kDpiInputDir, GatheredNameOf(input));
}

// Where a foreign source's object lands, relative to the project.
auto DpiObjectRelPath(const DpiLinkInput& input) -> std::string {
  return std::format(
      "{}/{}/{}.o", kObjectDir, kDpiInputDir, GatheredNameOf(input));
}

// The build recipe's DPI-C contribution (LRM 35), rendered from the link
// inputs as the project holds them, so the script carries no detection of its
// own. Both halves are empty for a design with no foreign inputs, which is why
// the recipe needs no branch for that case. A foreign source compiles against
// the boundary the project publishes, which from the recipe's own directory is
// `.`. A shared library is linked from the project's copy by the name the
// loader will look for, and the program looks for it beside that copy,
// wherever the project is moved to. Every word the user's inputs supply is
// written as one shell word, so the recipe compiles a source as the build in
// place does.
struct DpiRecipe {
  std::string compile_steps;
  std::string link_inputs;
};

auto RenderDpiRecipe(
    std::span<const DpiLinkInput> carried, const HostBuild& host) -> DpiRecipe {
  DpiRecipe recipe;
  for (const DpiLinkInput& input : carried) {
    std::visit(
        Overloaded{
            [&](const DpiSource& source) {
              const std::string object = DpiObjectRelPath(input);
              std::vector<std::string> words =
                  ForeignCompileFlags(source, ".", host.code_gen);
              words.insert(
                  words.end(), {"-c", source.path.string(), "-o", object});
              std::string compile;
              for (const std::string& word : words) {
                compile += " " + ShellWord(word);
              }
              recipe.compile_steps += std::format(
                  "mkdir -p {}/{}\n\"$CXX\"{}\n", kObjectDir, kDpiInputDir,
                  compile);
              recipe.link_inputs += " " + ShellWord(object);
            },
            [&](const DpiCompiledCode& code) {
              recipe.link_inputs += " " + ShellWord(code.path.string());
            },
            [&](const DpiSharedLibrary& library) {
              const std::string held_in = library.path.parent_path().string();
              recipe.link_inputs += std::format(
                  " -L{} -Wl,--push-state,--no-as-needed {} -Wl,--pop-state {}",
                  ShellWord(held_in),
                  ShellWord("-l:" + library.path.filename().string()),
                  ShellWord("-Wl,-rpath,$ORIGIN/" + held_in));
            }},
        input);
  }
  return recipe;
}

// Each way of optimizing at the link as a line the recipe reads in order: what
// a compile is told, then what the link is told before its cache directory,
// which is nothing where the form names no cache.
auto RenderLinkTimeForms() -> std::string {
  std::string lines;
  for (const LinkTimeForm& form : kLinkTimeForms) {
    if (!lines.empty()) lines += "\n";
    lines += std::format(
        "{}|{}|{}", form.compile, form.width,
        form.cache ? form.cache->spelling : "");
  }
  return lines;
}

// Each flag a prepared header is better for as a line the recipe reads: the
// flag, then which command lines it goes on.
auto RenderOptionalFlags() -> std::string {
  std::string lines;
  for (const pch::OptionalFlag& optional : pch::kOptionalFlags) {
    if (!lines.empty()) lines += "\n";
    const std::string_view reach = [&] {
      switch (optional.reach) {
        case pch::FlagReach::kPreparing:
          return "prepare";
        case pch::FlagReach::kCompiling:
          return "compile";
        case pch::FlagReach::kPreparingAndCompiling:
          return "both";
      }
      std::unreachable();
    }();
    lines += std::format("{}|{}", optional.flag, reach);
  }
  return lines;
}

auto RenderBuildScript(
    const HostBuild& host, std::span<const DpiLinkInput> carried,
    std::span<const TranslationUnit> translation_units) -> std::string {
  const std::string_view optimization_flag =
      OptimizationFlag(host.code_gen.optimization);
  const DpiRecipe dpi = RenderDpiRecipe(carried, host);
  std::vector<std::string> relpaths;
  relpaths.reserve(translation_units.size());
  for (const TranslationUnit& unit : translation_units) {
    relpaths.push_back(unit.relpath);
  }
  const std::string sources = JoinWords(relpaths);
  // Named locals, because the bindings below hold `string_view`s and are read
  // after this statement: a temporary would already have died.
  const std::string cxx_exe = host.cxx.string();
  const std::string design_flags = JoinWords(DesignCompileFlags(host.code_gen));
  const std::string c_flags = JoinWords(RuntimeCCompileFlags(host.code_gen));
  const std::string sanitizer_link =
      JoinWords(SanitizerLinkFlags(host.code_gen.sanitizer));
  // Whether the project checks the program for a sanitizer.
  const std::string_view sanitize = [&] {
    switch (host.code_gen.sanitizer) {
      case support::Sanitizer::kNone:
        return "0";
      case support::Sanitizer::kAddress:
        return "1";
    }
    std::unreachable();
  }();
  // Whether the project optimizes the design together with the runtime.
  const std::string_view lto = [&] {
    switch (host.link_time) {
      case LinkTimeOptimization::kNone:
        return "0";
      case LinkTimeOptimization::kThin:
        return "1";
    }
    std::unreachable();
  }();
  const std::string link_time_forms = RenderLinkTimeForms();
  const std::string optional_flags = RenderOptionalFlags();
  const std::array<std::pair<std::string_view, std::string_view>, 28> bindings =
      {{
          {"@INCLUDE@", kRuntimeIncludeDir},
          {"@PRELUDE@", support::kRuntimePreludeHeader},
          {"@CACHE@", kRuntimeCacheDir},
          {"@OBJDIR@", kObjectDir},
          {"@DESIGN_FLAGS@", design_flags},
          {"@C_FLAGS@", c_flags},
          {"@STD@", kCxxStandardFlag},
          {"@PCHFLAGS@", optional_flags},
          {"@OFFER@", kPreludeOfferHeader},
          {"@GCH@", kPreparedHeaderSuffix},
          {"@OPT@", optimization_flag},
          {"@CXX@", cxx_exe},
          {"@SOURCES@", sources},
          {"@LIBDIR@", kRuntimeLibDir},
          {"@LIB@", kRuntimeLibFile},
          {"@PROG@", kProgramName},
          {"@DPICOMPILE@", dpi.compile_steps},
          {"@DPIOBJS@", dpi.link_inputs},
          {"@LTO@", lto},
          {"@RTSRC@", kRuntimeSourceDir},
          {"@RTOWN@", kRuntimeOwnSourceDir},
          {"@RTLIST@", kRuntimeSourceList},
          {"@RTINCS@", kRuntimeIncludeDirList},
          {"@RTDEFS@", kRuntimeDefineList},
          {"@SANITIZE@", sanitize},
          {"@SANLINK@", sanitizer_link},
          {"@LTOFORMS@", link_time_forms},
          {"@PROBE@", kLinkTimeProbe},
      }};
  return SubstituteTokens(kBuildScriptTemplate, bindings);
}

// Reformats the emitted C++ files in place with clang-format. Reached only
// when the caller asked for formatting, which makes clang-format a tool this
// command needs rather than a nicety, so a missing one is reported the same way
// a missing host compiler is. A non-zero exit says clang-format could not read
// or write files Lyra has just written, which is about the emission and not
// about style, so it is not swallowed either.
auto FormatSources(
    std::span<const std::string> relpaths, const std::filesystem::path& dir)
    -> diag::Result<void> {
  auto clang_format = observed::FindProgramByName("clang-format");
  if (!clang_format) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, std::move(clang_format.error()));
  }
  std::vector<std::string> args = {"-i", "-style=Google"};
  for (const std::string& relpath : relpaths) {
    args.push_back((dir / relpath).string());
  }
  const status::Phase phase("Formatting");
  auto run = RunProcessCaptured(*clang_format, args);
  if (!run) {
    return diag::Fail(diag::DiagCode::kHostIoError, std::move(run.error()));
  }
  if (run->exit_code != 0) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostIoError,
            "'clang-format' failed on the emitted sources")
            .WithNote("{}", run->stderr_text));
  }
  return {};
}

// A program finds each shared library among the project's copies by the name
// the library declares, so one whose soname holds a '/' -- which the dynamic
// loader takes as a path from wherever the program runs -- cannot be carried.
auto RefuseSonamesNamingAPath(std::span<const DpiLinkInput> inputs)
    -> diag::Result<void> {
  for (const DpiLinkInput& input : inputs) {
    auto carried = std::visit(
        Overloaded{
            [](const DpiSource&) -> diag::Result<void> { return {}; },
            [](const DpiCompiledCode&) -> diag::Result<void> { return {}; },
            [](const DpiSharedLibrary& library) -> diag::Result<void> {
              if (!library.soname || !library.soname->contains('/')) {
                return {};
              }
              return diag::Fail(
                  diag::DiagCode::kHostInvalidCliArgs,
                  "shared library '{}' declares the soname '{}', which a "
                  "program looks for as a path and not among the project's "
                  "copies",
                  library.path.string(), *library.soname);
            }},
        input);
    if (!carried) {
      return carried;
    }
  }
  return {};
}

// Everything the compiler is told when a translation unit is compiled, short
// of the prepared header it may be offered and the file names. One list, so the
// command that compiles a file and the action it is kept under cannot describe
// different things.
auto CompileFlags(
    const std::filesystem::path& include_root, const CodeGenOptions& options)
    -> std::vector<std::string> {
  std::vector<std::string> flags = DesignCompileFlags(options);
  flags.emplace_back("-I");
  flags.push_back(include_root.string());
  return flags;
}

// What a compile written against the runtime's headers reads of them and of the
// system: the digest of every file the prelude reads, and the prepared header
// the compile is offered, where there is one.
struct RuntimeHeaders {
  stable_hash::Fingerprint prelude_inputs;
  std::optional<pch::Offer> prepared;
};

// Names `headers` among what `action`, a compile, reads. The prepared one is
// named by its own bytes, as ccache names it: the program is the same with or
// without it, and the object is not, since GCC orders what an object holds by
// the header it loaded.
void InputHeaders(Action& action, const RuntimeHeaders& headers) {
  action.InputDigest("prelude inputs", headers.prelude_inputs);
  if (headers.prepared) {
    action.InputDigest("prepared header", headers.prepared->prepared.digest);
  }
}

// The action compiling `unit`: the file, every file of the project it
// includes, each under its path, and what else the compiler reads or is told.
auto CompileFile(
    const std::filesystem::path& dir, const TranslationUnit& unit,
    const RuntimeHeaders& headers, const std::filesystem::path& cxx,
    std::span<const std::string> flags) -> Action {
  Action action("compile C++ file");
  action.InputFile("source", dir / unit.relpath);
  for (const std::string& included : unit.includes) {
    action.Input("included", included);
    action.InputFile("content", dir / included);
  }
  InputHeaders(action, headers);
  action.InputHostTool("compiler", cxx);
  for (const std::string& flag : flags) {
    action.Input("flag", flag);
  }
  return action;
}

// What makes the names a compiler invents for what a file leaves unnamed the
// same each time it compiles the file: GCC draws them from this rather than at
// random, and asks that no two files share it. Clang invents none, and takes
// the flag for GCC's sake.
auto RandomSeedFlag(std::string_view source) -> std::string {
  return std::format("-frandom-seed={}", source);
}

// Compiles `source` to `object` in `dir`, where the build keeps its files; the
// header offered, and a `source` named relatively, are found from there. That
// is another directory in each build, and an object states where it was
// compiled and what its source was called there, so the compiler runs in `dir`,
// is told what lies there by its name from it, and is told the directory by a
// name it has in every build, as Bazel runs one.
//
// A source may also state when it was compiled, so the compiler is given one
// date for every build where the user gave none. The object is then the same
// whichever build makes it.
//
// A header compiled in advance may not decide whether a build succeeds, so a
// compile that failed with one is run again without it before its output counts
// as a failure; one that then succeeds was refused the header rather than the
// source, and the header is dropped so the next build prepares a fresh one.
auto CompileOne(
    const std::filesystem::path& dir, const std::filesystem::path& source,
    const std::filesystem::path& object, const std::filesystem::path& cxx,
    std::span<const std::string> flags,
    const std::optional<pch::Offer>& prelude, const ActionCache& actions)
    -> diag::Result<void> {
  constexpr const char* kDateVariable = "SOURCE_DATE_EPOCH";
  const std::vector<EnvironmentVariable> environment{
      {.name = "PWD", .value = "/proc/self/cwd"},
      {.name = kDateVariable,
       .value = observed::ReadVariable(kDateVariable).value_or("0")}};
  const auto run = [&](const pch::Offer* offer) {
    std::vector<std::string> args(flags.begin(), flags.end());
    if (offer != nullptr) {
      args.insert(args.end(), offer->flags.begin(), offer->flags.end());
    }
    args.emplace_back("-c");
    args.push_back(source.string());
    args.emplace_back("-o");
    args.push_back(object.string());
    return RunProcessCaptured(
        ProcessRequest{
            .exe = cxx,
            .args = std::move(args),
            .environment = environment,
            .working_directory = dir});
  };
  if (prelude.has_value()) {
    auto fast = run(&*prelude);
    if (!fast) {
      return diag::Fail(diag::DiagCode::kHostIoError, std::move(fast.error()));
    }
    if (fast->exit_code == 0) {
      return {};
    }
  }
  auto plain = run(nullptr);
  if (!plain) {
    return diag::Fail(diag::DiagCode::kHostIoError, std::move(plain.error()));
  }
  if (plain->exit_code != 0) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostBuildFailed, "compiling '{}' failed",
            source.filename().string())
            .WithNote("{}", plain->stderr_text));
  }
  if (prelude.has_value()) {
    actions.Evict(prelude->prepared);
  }
  return {};
}

// Runs `count` compiles, `width` at once, answering each one's output in
// order. Seeing every file that does not compile at once saves the run it would
// otherwise take to find the next, so the first failure carries every later one
// as notes of its own.
template <typename Compile>
auto CompileEach(std::size_t count, std::size_t width, Compile compile)
    -> diag::Result<std::vector<ActionResult>> {
  std::vector<ActionResult> compiled;
  compiled.reserve(count);
  std::optional<diag::Diagnostic> failures;
  base::ProduceInOrder(
      count, width, compile, [&](diag::Result<ActionResult> result) {
        if (!result) {
          if (!failures) {
            failures = std::move(result.error());
            return;
          }
          failures->notes.push_back(
              diag::Diagnostic::Note{
                  .span = result.error().span,
                  .message = std::move(result.error().message)});
          std::ranges::move(
              result.error().notes, std::back_inserter(failures->notes));
          return;
        }
        compiled.push_back(*std::move(result));
      });
  if (failures) {
    return std::unexpected(*std::move(failures));
  }
  return compiled;
}

// The headers of `runtime` as every compile `host` makes against them reads
// them, the prepared one laid out in `dir`. It is prepared before anything
// reads it, so several compiles cannot each find it missing and race to build
// the same file.
auto HeadersOf(
    const RuntimeLocation& runtime, const HostBuild& host, ActionCache& actions,
    const std::filesystem::path& dir) -> diag::Result<RuntimeHeaders> {
  const auto inputs =
      DigestOfPreludeInputs(host.cxx, runtime.include_root, host.code_gen);
  if (!inputs) {
    return std::unexpected(inputs.error());
  }
  return RuntimeHeaders{
      .prelude_inputs = *inputs,
      .prepared = pch::OfferPrelude(
          host.cxx, runtime.include_root, *inputs, host.pch, actions,
          host.code_gen, dir)};
}

// One source the runtime carries, and what its own library's build adds to
// every compile of it.
struct RuntimeSource {
  std::filesystem::path path;
  std::vector<std::string> flags;
};

// The runtime's own sources and what the runtime's build states each compile
// is told, read from the lists staged beside them, each path made absolute.
struct RuntimeSources {
  std::vector<RuntimeSource> translation_units;
  std::vector<std::string> flags;
};

auto ReadLines(const std::filesystem::path& file)
    -> diag::Result<std::vector<std::string>> {
  std::ifstream in(file);
  if (!in) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot read '{}'", file.string());
  }
  std::vector<std::string> lines;
  for (std::string line; std::getline(in, line);) {
    if (!line.empty()) {
      lines.push_back(std::move(line));
    }
  }
  return lines;
}

auto ReadRuntimeSources(const std::filesystem::path& root)
    -> diag::Result<RuntimeSources> {
  auto sources = ReadLines(root / kRuntimeSourceList);
  if (!sources) {
    return std::unexpected(std::move(sources.error()));
  }
  auto include_dirs = ReadLines(root / kRuntimeIncludeDirList);
  if (!include_dirs) {
    return std::unexpected(std::move(include_dirs.error()));
  }
  auto defines = ReadLines(root / kRuntimeDefineList);
  if (!defines) {
    return std::unexpected(std::move(defines.error()));
  }
  RuntimeSources read;
  for (const std::string& line : *sources) {
    // Each line is a path and the macros its library defines for it alone.
    std::istringstream words(line);
    std::string path;
    words >> path;
    RuntimeSource source{.path = root / path, .flags = {}};
    for (std::string define; words >> define;) {
      source.flags.push_back("-D" + define);
    }
    read.translation_units.push_back(std::move(source));
  }
  for (const std::string& line : *include_dirs) {
    // Each line is a flag and the directory it names.
    const std::size_t space = line.find(' ');
    if (space == std::string::npos) {
      throw InternalError(
          std::format("the runtime's include list holds '{}'", line));
    }
    read.flags.push_back(line.substr(0, space));
    read.flags.push_back((root / line.substr(space + 1)).string());
  }
  for (const std::string& define : *defines) {
    read.flags.push_back("-D" + define);
  }
  return read;
}

// The files a make rule names after its target's colon, as a compiler asked
// for its dependencies writes one: separated by blanks, continued over lines
// by a backslash ending one, with a blank inside a name escaped by a backslash
// and a dollar sign doubled.
auto PrerequisitesOf(std::string_view rule)
    -> std::vector<std::filesystem::path> {
  const std::size_t colon = rule.find(':');
  std::vector<std::filesystem::path> files;
  if (colon == std::string_view::npos) {
    return files;
  }
  std::string name;
  const auto close = [&] {
    if (!name.empty()) {
      files.emplace_back(std::move(name));
      name.clear();
    }
  };
  for (std::size_t i = colon + 1; i < rule.size(); ++i) {
    const char c = rule[i];
    const char next = i + 1 < rule.size() ? rule[i + 1] : '\0';
    if (c == '\\' && (next == '\n' || next == '\r')) {
      close();
      ++i;
    } else if (c == '\\' && next == ' ') {
      name += ' ';
      ++i;
    } else if (c == '$' && next == '$') {
      name += '$';
      ++i;
    } else if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
      close();
    } else {
      name += c;
    }
  }
  close();
  return files;
}

// The files a compile told `args` reads, as `cxx` lists them asked for a make
// rule of them. One the compiler cannot list is `refused`, with what the
// compiler said beside it.
auto FilesReadBy(
    const std::filesystem::path& cxx, std::span<const std::string> args,
    base::DiagMessage refused)
    -> diag::Result<std::vector<std::filesystem::path>> {
  auto listed = RunProcessCaptured(cxx, args);
  if (!listed) {
    return diag::Fail(diag::DiagCode::kHostIoError, std::move(listed.error()));
  }
  if (listed->exit_code != 0) {
    return std::unexpected(
        diag::Make(diag::DiagCode::kHostBuildFailed, std::move(refused))
            .WithNote("{}", listed->stderr_text));
  }
  return PrerequisitesOf(listed->stdout_text);
}

// `p` from the root, as it is spelled: a compiler finds a file an include
// names through the directory the including file was opened from, so a link
// on the way is kept rather than resolved.
auto Spelled(const std::filesystem::path& p) -> std::filesystem::path {
  std::error_code unknown;
  const std::filesystem::path absolute = std::filesystem::absolute(p, unknown);
  return (unknown ? p : absolute).lexically_normal();
}

// The innermost directory every one of `paths` lies within.
auto CommonDirectory(std::span<const std::filesystem::path> paths)
    -> std::filesystem::path {
  std::filesystem::path common = paths.front();
  for (const std::filesystem::path& p : paths) {
    while (!paths::IsWithin(common, p)) {
      common = common.parent_path();
    }
  }
  return common;
}

// A foreign source as the project holds it: every file its compile reads --
// itself and each header it includes, found beside it or under its include
// directories, as the compiler lists them -- copied under `home` laid out as
// they lie, so each include finds what it found before. The boundary surface
// it compiles against, `surface`, is the project's own, and is not copied.
auto CarrySource(
    const DpiSource& source, const HostBuild& host,
    const std::filesystem::path& dir,
    std::span<const std::filesystem::path> surface,
    const std::filesystem::path& home) -> diag::Result<DpiSource> {
  std::vector<std::string> args =
      ForeignCompileFlags(source, dir, host.code_gen);
  args.insert(args.end(), {"-MM", "-MT", "source", source.path.string()});
  auto listed = FilesReadBy(
      host.cxx, args,
      base::DiagMessage(
          "the foreign source '{}' does not compile with '{}'",
          source.path.string(), host.cxx.string()));
  if (!listed) {
    return std::unexpected(std::move(listed.error()));
  }
  std::vector<std::filesystem::path> published;
  for (const std::filesystem::path& file : surface) {
    published.push_back(Spelled(file));
  }
  std::vector<std::filesystem::path> read;
  for (const std::filesystem::path& file : *listed) {
    std::filesystem::path found = Spelled(file);
    if (std::ranges::find(published, found) == published.end()) {
      read.push_back(std::move(found));
    }
  }
  const std::filesystem::path source_file = Spelled(source.path);
  std::vector<std::filesystem::path> laid_out = {source_file.parent_path()};
  for (const std::filesystem::path& file : read) {
    laid_out.push_back(file.parent_path());
  }
  std::vector<std::filesystem::path> incdir;
  for (const std::filesystem::path& searched : source.preprocessing.incdir) {
    incdir.push_back(Spelled(searched));
    laid_out.push_back(incdir.back());
  }
  const std::filesystem::path root = CommonDirectory(laid_out);
  for (const std::filesystem::path& file : read) {
    if (auto r = CopyFile(file, dir / home / file.lexically_relative(root));
        !r) {
      return std::unexpected(std::move(r.error()));
    }
  }
  // Each include directory is in the project even where nothing under it was
  // read, so an include naming a path through it still resolves.
  std::vector<std::filesystem::path> held_incdir;
  for (const std::filesystem::path& searched : incdir) {
    const std::filesystem::path held = home / searched.lexically_relative(root);
    std::error_code created;
    std::filesystem::create_directories(dir / held, created);
    if (created) {
      return diag::Fail(
          diag::DiagCode::kHostIoError, "cannot create '{}' ({})",
          (dir / held).string(), created.message());
    }
    held_incdir.push_back(held);
  }
  return DpiSource{
      .path = home / source_file.lexically_relative(root),
      .compile_as_c = source.compile_as_c,
      .preprocessing = {
          .defines = source.preprocessing.defines,
          .incdir = std::move(held_incdir)}};
}

// The user's DPI-C link inputs as the project holds them (LRM 35): each copied
// in, so the directory builds on another machine, and reached by a
// project-relative path, which an absolute path back to the originals could
// not survive. `surface` is the boundary the project already publishes.
auto CarryDpiInputs(
    std::span<const DpiLinkInput> inputs, const HostBuild& host,
    const std::filesystem::path& dir,
    std::span<const std::filesystem::path> surface)
    -> diag::Result<std::vector<DpiLinkInput>> {
  std::vector<DpiLinkInput> carried;
  carried.reserve(inputs.size());
  for (const DpiLinkInput& input : inputs) {
    const std::filesystem::path copy = DpiCopyRelPath(input);
    auto held = std::visit(
        Overloaded{
            [&](const DpiSource& source) -> diag::Result<DpiLinkInput> {
              return CarrySource(source, host, dir, surface, copy);
            },
            [&](const DpiCompiledCode& code) -> diag::Result<DpiLinkInput> {
              if (auto r = CopyFile(code.path, dir / copy); !r) {
                return std::unexpected(std::move(r.error()));
              }
              return DpiCompiledCode{.path = copy};
            },
            [&](const DpiSharedLibrary& library) -> diag::Result<DpiLinkInput> {
              if (auto r = CopyFile(library.path, dir / copy); !r) {
                return std::unexpected(std::move(r.error()));
              }
              return DpiSharedLibrary{.path = copy, .soname = library.soname};
            }},
        input);
    if (!held) {
      return std::unexpected(std::move(held.error()));
    }
    carried.push_back(*std::move(held));
  }
  return carried;
}

// A name a linker's report says nothing it links defines, with the version it
// is needed at and the shared library needing it, where the line says them, and
// whether the line after it is the one that names that library.
struct UndefinedReference {
  std::string_view name;
  std::optional<std::string_view> version;
  std::optional<std::string_view> library;
  bool library_is_next = false;
};

// `written` as a linker writes a name needed at a version, "name@version", or
// a name alone.
auto SplitVersion(std::string_view written) -> UndefinedReference {
  const std::size_t at = written.rfind('@');
  if (at == std::string_view::npos || at + 1 == written.size()) {
    return {.name = written, .version = std::nullopt, .library = std::nullopt};
  }
  // A library's default version of a name is written after two.
  const std::string_view name = written.substr(0, at);
  return {
      .name = name.ends_with('@') ? name.substr(0, name.size() - 1) : name,
      .version = written.substr(at + 1),
      .library = std::nullopt};
}

// The shared library GNU ld and gold open the report of a reference with, given
// what `said` holds before the reference. An object's reference is placed
// instead, at an offset of a section or a line of its source.
auto LibraryReferring(std::string_view said)
    -> std::optional<std::string_view> {
  for (const std::string_view after : {": ", ": error"}) {
    if (said.ends_with(after)) {
      said.remove_suffix(after.size());
    }
  }
  if (const std::size_t before = said.rfind(": ");
      before != std::string_view::npos) {
    said.remove_prefix(before + 2);
  }
  const std::string_view last = said.substr(said.rfind(':') + 1);
  const bool is_a_place =
      said.ends_with(')') ||
      last.find_first_not_of("0123456789") == std::string_view::npos;
  if (is_a_place) {
    return std::nullopt;
  }
  return said;
}

// The name a line of a linker's report says nothing it links defines, where it
// says one. GNU ld and gold write "undefined reference to" and the name in
// quotes, repeated for the places that refer to it, gold writing a version
// after it, and lld and mold "undefined symbol: name" once for each name, lld
// naming an internal, hidden or protected one as such. For a name a shared
// library refers to, lld writes "undefined reference" and the name, and the
// library on the next line. GNU ld's "undefined reference to symbol 'name'" is
// not one of these: it says the name is defined in a library the link was not
// given.
auto UndefinedReferenceOn(std::string_view line)
    -> std::optional<UndefinedReference> {
  constexpr std::string_view kReference = "undefined reference to ";
  if (const std::size_t at = line.find(kReference);
      at != std::string_view::npos) {
    const std::string_view quoted = line.substr(at + kReference.size());
    if (!quoted.starts_with('`') && !quoted.starts_with('\'')) {
      return std::nullopt;
    }
    const std::size_t close = quoted.find('\'', 1);
    if (close == std::string_view::npos || close == 1) {
      return std::nullopt;
    }
    UndefinedReference reference = SplitVersion(quoted.substr(1, close - 1));
    constexpr std::string_view kVersion = ", version '";
    std::string_view after = quoted.substr(close + 1);
    if (after.starts_with(kVersion) && after.ends_with('\'')) {
      after.remove_prefix(kVersion.size());
      after.remove_suffix(1);
      reference.version = after;
    }
    reference.library = LibraryReferring(line.substr(0, at));
    return reference;
  }
  struct Wording {
    std::string_view said;
    bool library_is_next;
  };
  constexpr std::array<Wording, 6> kWordings = {
      {{.said = "undefined symbol: ", .library_is_next = false},
       {.said = "undefined internal symbol: ", .library_is_next = false},
       {.said = "undefined hidden symbol: ", .library_is_next = false},
       {.said = "undefined protected symbol: ", .library_is_next = false},
       {.said = "undefined reference: ", .library_is_next = true},
       {.said = "undefined reference due to --no-allow-shlib-undefined: ",
        .library_is_next = true}}};
  for (const Wording& wording : kWordings) {
    if (const std::size_t at = line.find(wording.said);
        at != std::string_view::npos) {
      const std::string_view name = line.substr(at + wording.said.size());
      if (name.empty()) {
        return std::nullopt;
      }
      UndefinedReference reference = SplitVersion(name);
      reference.library_is_next = wording.library_is_next;
      return reference;
    }
  }
  return std::nullopt;
}

// The shared library lld names on the line after a name one refers to.
auto LibraryOn(std::string_view line) -> std::optional<std::string_view> {
  constexpr std::string_view kReferenced = ">>> referenced by ";
  if (!line.starts_with(kReferenced)) {
    return std::nullopt;
  }
  line.remove_prefix(kReferenced.size());
  return line.substr(0, line.find(" (disallowed by "));
}

// Whether a ">>>" line after a name's line in lld's or mold's report says
// where the name is referred to, rather than giving a hint about it.
auto IsAPlaceReferringToIt(std::string_view line) -> bool {
  return line.starts_with(">>> referenced ") || line.starts_with(">>>  ");
}

// Whether `line` is what the compiler driver says of the linker's exit status,
// which the build reports as its own.
auto IsDriverExitSummary(std::string_view line) -> bool {
  return line.find("ld returned") != std::string_view::npos ||
         line.find("error: linker command failed") != std::string_view::npos;
}

// The names a linker's report says nothing it links defines, and the rest of
// what it said. A name's report is its own line and the lines saying where it
// is referred to: GNU ld's "in function" line before it, and lld's and mold's
// ">>>" lines after it. Every other line is kept as the linker wrote it -- a
// second definition, lld's hint at what was meant, lld stopping at its limit
// of errors, the report being cut off -- since a list of names alone would
// read as all that went wrong.
auto ReadUndefinedNames(std::string_view report) -> UndefinedNames {
  std::set<std::string, std::less<>> names;
  std::set<MissingVersion> missing_versions;
  std::string rest;
  // What a reference adds to the answer: the version, where a shared library
  // needs the name at one, and otherwise the name, with any version it has.
  const auto record = [&](const UndefinedReference& reference) {
    if (reference.version && reference.library) {
      missing_versions.insert(
          {.library = std::string(*reference.library),
           .version = std::string(*reference.version)});
      return;
    }
    names.insert(
        reference.version
            ? std::format("{}@{}", reference.name, *reference.version)
            : std::string(reference.name));
  };
  const auto keep = [&](std::string_view line) {
    if (!rest.empty()) {
      rest += '\n';
    }
    rest.append(line);
  };
  // A line naming the function the next line is about, held until that line
  // says whether it is a name's report.
  std::optional<std::string_view> in_function;
  // A reference whose library the next line names, held until that line.
  std::optional<UndefinedReference> awaiting_library;
  bool after_name = false;
  for (const auto written : std::views::split(report, '\n')) {
    const std::string_view line(written.begin(), written.end());
    if (awaiting_library) {
      awaiting_library->library = LibraryOn(line);
      record(*awaiting_library);
      awaiting_library.reset();
    }
    if (const auto reference = UndefinedReferenceOn(line)) {
      if (reference->library_is_next) {
        awaiting_library = reference;
      } else {
        record(*reference);
      }
      in_function.reset();
      after_name = true;
      continue;
    }
    if (after_name && line.starts_with(">>>")) {
      if (!IsAPlaceReferringToIt(line)) {
        keep(line);
      }
      continue;
    }
    after_name = false;
    if (in_function) {
      keep(*in_function);
      in_function.reset();
    }
    if (line.find(": in function ") != std::string_view::npos &&
        line.ends_with("':")) {
      in_function = line;
    } else if (!line.empty() && !IsDriverExitSummary(line)) {
      keep(line);
    }
  }
  if (awaiting_library) {
    record(*awaiting_library);
  }
  if (in_function) {
    keep(*in_function);
  }
  return UndefinedNames{
      .names = {names.begin(), names.end()},
      .missing_versions = {missing_versions.begin(), missing_versions.end()},
      .rest = std::move(rest)};
}

// Runs the link of `inputs` and `flags` into `program`, driven by `cxx`. The
// report is read for the names the link found nothing defining, so it is asked
// for in the language a linker writes when no other is chosen, as rustc asks
// for it.
auto RunLink(
    std::span<const std::string> inputs, std::span<const std::string> flags,
    const std::filesystem::path& program, const std::filesystem::path& cxx)
    -> std::expected<ProcessResult, base::DiagMessage> {
  std::vector<std::string> args(flags.begin(), flags.end());
  args.insert(args.end(), inputs.begin(), inputs.end());
  args.emplace_back("-o");
  args.push_back(program.string());
  return RunProcessCaptured(
      ProcessRequest{
          .exe = cxx,
          .args = std::move(args),
          .environment = {{.name = "LC_ALL", .value = "C"}},
          .working_directory = std::nullopt});
}

// The action of rendering `body` as C++: what its lowering reads, which `body`
// states as one fingerprint, the code generator doing it, and where the text
// states lines, where each of the body's pieces of source lies. Text is the
// same at every level a host compiler is asked for, so none is an input.
auto RenderingAction(
    const compiler::BodyToLower& body,
    const std::optional<source::LineTables>& lines,
    const std::filesystem::path& code_generator) -> Action {
  const hir::CompilationUnit& hir = body.Hir();
  Action action("render a body as C++");
  action.Input("unit", hir.name);
  action.Input("body", hir.body_name);
  action.InputDigest("lowering", body.InputsFingerprint());
  action.InputExecutable("code generator", code_generator);
  if (lines.has_value()) {
    action.InputDigest("lines", DigestOfLineTables(*lines));
  }
  return action;
}

}  // namespace

auto FindUsualCompiler() -> std::optional<std::filesystem::path> {
  for (const std::string_view usual : {"clang++", "c++"}) {
    if (auto found = observed::FindProgramByName(usual)) {
      return *std::move(found);
    }
  }
  return std::nullopt;
}

auto DigestOfPreludeInputs(
    const std::filesystem::path& cxx, const std::filesystem::path& include_root,
    const CodeGenOptions& options) -> diag::Result<stable_hash::Fingerprint> {
  std::vector<std::string> args = CompileFlags(include_root, options);
  args.insert(
      args.end(), {"-M", "-MT", "prelude", "-xc++-header",
                   (include_root / support::kRuntimePreludeHeader).string()});
  auto listed = FilesReadBy(
      cxx, args,
      base::DiagMessage(
          "the runtime's headers do not compile with '{}'", cxx.string()));
  if (!listed) {
    return std::unexpected(std::move(listed.error()));
  }
  return DigestOfFiles(include_root, *listed);
}

auto CompileTranslationUnits(
    const std::filesystem::path& dir,
    std::span<const TranslationUnit> translation_units,
    const RuntimeLocation& runtime, const HostBuild& host,
    std::optional<std::string_view> link_time, ActionCache& actions)
    -> diag::Result<std::vector<ActionResult>> {
  const auto headers = HeadersOf(runtime, host, actions, dir);
  if (!headers) {
    return std::unexpected(headers.error());
  }

  const status::Phase phase("Compiling C++");
  status::Pieces(translation_units.size());
  return CompileEach(
      translation_units.size(), host.compile_width,
      [&](std::size_t i) -> diag::Result<ActionResult> {
        const TranslationUnit& unit = translation_units[i];
        std::vector<std::string> flags =
            CompileFlags(runtime.include_root, host.code_gen);
        if (link_time) {
          flags.emplace_back(*link_time);
        }
        flags.push_back(RandomSeedFlag(unit.relpath));
        const status::Piece piece(unit.source_name);
        return actions.Execute(
            CompileFile(dir, unit, *headers, host.cxx, flags),
            [&](const std::filesystem::path& object) {
              return CompileOne(
                  dir, unit.relpath, object, host.cxx, flags, headers->prepared,
                  actions);
            });
      });
}

auto LinkFlagsFor(
    const LinkTimeForm& form, OptimizationLevel level, std::size_t width,
    const std::optional<std::filesystem::path>& cache)
    -> std::vector<std::string> {
  std::vector<std::string> flags{
      std::string(form.compile), std::string(OptimizationFlag(level)),
      std::format("{}{}", form.width, width)};
  if (form.cache && cache) {
    flags.push_back(std::string(form.cache->spelling) + cache->string());
  }
  return flags;
}

auto AcceptedLinkTimeForm(const HostBuild& host, ActionCache& actions)
    -> std::optional<LinkTimeForm> {
  Action action("find how the host compiler optimizes at the link");
  action.InputHostTool("compiler", host.cxx);
  action.Input("probe", kLinkTimeProbe);
  for (const LinkTimeForm& form : kLinkTimeForms) {
    action.Input("compile", form.compile);
    action.Input("width", form.width);
    action.Input("cache", form.cache ? form.cache->spelling : "");
  }
  const status::Phase phase("Checking link-time optimization");
  // The output names the accepted form by its place in the list, and is empty
  // where none is accepted.
  auto probed = actions.Execute(
      action, [&](const std::filesystem::path& output) -> diag::Result<void> {
        std::filesystem::path dir = output;
        dir += ".probe";
        std::error_code ec;
        std::filesystem::create_directories(dir, ec);
        if (ec) {
          return diag::Fail(
              diag::DiagCode::kHostIoError, "cannot create '{}' ({})",
              dir.string(), ec.message());
        }
        const std::filesystem::path source = dir / "probe.cpp";
        const std::filesystem::path object = dir / "probe.o";
        if (auto written = WriteFile(source, kLinkTimeProbe); !written) {
          return written;
        }
        // Whether the probe compiles and links under `form`.
        const auto accepts = [&](const LinkTimeForm& form) {
          const auto succeeds = [&](const std::vector<std::string>& args) {
            const auto run = RunProcessCaptured(host.cxx, args);
            return run && run->exit_code == 0;
          };
          std::vector<std::string> link =
              LinkFlagsFor(form, OptimizationLevel::kO2, 1, dir / "cache");
          link.push_back(object.string());
          link.emplace_back("-o");
          link.push_back((dir / "probe").string());
          return succeeds(
                     {std::string(form.compile),
                      std::string(OptimizationFlag(OptimizationLevel::kO2)),
                      "-c", source.string(), "-o", object.string()}) &&
                 succeeds(link);
        };
        const auto* const first = std::ranges::find_if(kLinkTimeForms, accepts);
        return WriteFile(
            output,
            first == kLinkTimeForms.end()
                ? std::string()
                : std::format(
                      "{}", std::distance(kLinkTimeForms.begin(), first)));
      });
  if (!probed) {
    return std::nullopt;
  }
  std::ifstream in(probed->path);
  std::size_t index = 0;
  if (!(in >> index) || index >= kLinkTimeForms.size()) {
    return std::nullopt;
  }
  return kLinkTimeForms.at(index);
}

auto CompileRuntimeSources(
    const RuntimeLocation& runtime, const HostBuild& host,
    std::optional<std::string_view> link_time, ActionCache& actions,
    const std::filesystem::path& dir)
    -> diag::Result<std::vector<ActionResult>> {
  auto sources = ReadRuntimeSources(runtime.sources_root);
  if (!sources) {
    return std::unexpected(std::move(sources.error()));
  }
  const auto headers = HeadersOf(runtime, host, actions, dir);
  if (!headers) {
    return std::unexpected(headers.error());
  }
  const stable_hash::Fingerprint tree = DigestOfTree(runtime.sources_root);
  const stable_hash::Fingerprint include_tree =
      DigestOfTree(runtime.include_root);

  const status::Phase phase("Compiling the runtime");
  status::Pieces(sources->translation_units.size());
  return CompileEach(
      sources->translation_units.size(), host.compile_width,
      [&](std::size_t i) -> diag::Result<ActionResult> {
        const RuntimeSource& unit = sources->translation_units[i];
        const std::filesystem::path& source = unit.path;
        const std::string name =
            source.lexically_relative(runtime.sources_root).generic_string();
        const bool is_c = source.extension() == ".c";
        // Lyra's own source finds the runtime's headers where a design's file
        // does, since a header reached under two paths is two headers.
        const bool reads_runtime_headers =
            !is_c && name.starts_with(std::format("{}/", kRuntimeOwnSourceDir));
        std::vector<std::string> flags = [&] {
          if (is_c) {
            return RuntimeCCompileFlags(host.code_gen);
          }
          if (reads_runtime_headers) {
            return CompileFlags(runtime.include_root, host.code_gen);
          }
          return DesignCompileFlags(host.code_gen);
        }();
        flags.insert(flags.end(), sources->flags.begin(), sources->flags.end());
        flags.insert(flags.end(), unit.flags.begin(), unit.flags.end());
        if (link_time) {
          flags.emplace_back(*link_time);
        }
        flags.push_back(RandomSeedFlag(name));
        const status::Piece piece(source.filename().string());
        Action action("compile runtime source");
        action.Input("source", name);
        action.InputDigest("source tree", tree);
        if (reads_runtime_headers) {
          action.InputDigest("runtime headers", include_tree);
          InputHeaders(action, *headers);
        }
        action.InputHostTool("compiler", host.cxx);
        for (const std::string& flag : flags) {
          action.Input("flag", flag);
        }
        return actions.Execute(
            action, [&](const std::filesystem::path& object) {
              return CompileOne(
                  dir, source, object, host.cxx, flags,
                  reads_runtime_headers ? headers->prepared : std::nullopt,
                  actions);
            });
      });
}

auto LinkProgram(
    std::span<const std::string> inputs, std::span<const std::string> flags,
    const std::filesystem::path& program, const std::filesystem::path& cxx)
    -> std::expected<void, LinkFailure> {
  const status::Phase phase("Linking");
  auto result_or = RunLink(inputs, flags, program, cxx);
  if (!result_or) {
    return std::unexpected<LinkFailure>(
        diag::Make(diag::DiagCode::kHostIoError, std::move(result_or.error())));
  }
  if (result_or->exit_code == 0) {
    return {};
  }
  UndefinedNames undefined = ReadUndefinedNames(result_or->stderr_text);
  if (!undefined.names.empty() || !undefined.missing_versions.empty()) {
    return std::unexpected<LinkFailure>(std::move(undefined));
  }
  return std::unexpected<LinkFailure>(
      diag::Make(diag::DiagCode::kHostBuildFailed, "linking the program failed")
          .WithNote("{}", result_or->stderr_text));
}

auto FindMissingVersions(
    std::span<const DpiLinkInput> inputs, const std::filesystem::path& trial,
    const std::filesystem::path& cxx) -> std::vector<MissingVersion> {
  std::vector<DpiLinked> libraries;
  for (const DpiLinkInput& input : inputs) {
    if (const auto* library = std::get_if<DpiSharedLibrary>(&input)) {
      libraries.emplace_back(*library);
    }
  }
  if (libraries.empty()) {
    return {};
  }
  const status::Phase phase("Checking shared libraries");
  // The C library's start of a program calls a `main`, which is the design's.
  const std::array<std::string, 1> flags = {"-nostartfiles"};
  const auto linked = RunLink(DpiLinkArguments(libraries), flags, trial, cxx);
  if (!linked || linked->exit_code == 0) {
    return {};
  }
  return ReadUndefinedNames(linked->stderr_text).missing_versions;
}

auto CppProjectSink::Render(
    const mir::CompilationUnit& unit, const source::PresumedLocs& positions,
    diag::DiagnosticSink& refusals) const -> std::optional<RenderedBody> {
  const profiling::TimeTraceScope traced(
      "emit C++", [&] { return unit.body_name; });
  backend::cpp::CppUnitArtifacts artifacts = backend::cpp::EmitCppUnit(
      unit, backend::cpp::TypeOperationBodiesOf(unit, body_builder_for_(unit)),
      LineTablesFor(debug_info_, positions, compilation_directory_), refusals);
  if (refusals.HasErrors()) {
    return std::nullopt;
  }
  return RenderedBody{
      .artifacts = std::move(artifacts),
      .pieces = mir::SourceLocationPieces(unit),
      .foreign = dpi::AbiFragmentOf(unit)};
}

auto CppProjectSink::LowerAndRender(
    const compiler::BodyToLower& body, const source::PresumedLocs& positions,
    diag::DiagnosticSink& refusals) const -> std::optional<RenderedBody> {
  auto unit = body.Lower(refusals);
  if (!unit) {
    return std::nullopt;
  }
  return Render(*unit, positions, refusals);
}

auto CppProjectSink::Write(
    const compiler::BodyToLower& body, const source::PresumedLocs& positions,
    diag::DiagnosticSink& refusals) const -> std::optional<WrittenUnit> {
  const base::WorkStage stage("cpp");
  auto rendered = [&]() -> std::optional<RenderedBody> {
    if (!store_.has_value()) {
      return LowerAndRender(body, positions, refusals);
    }
    return store_->actions->Execute<RenderedBody>(
        RenderingAction(
            body, LineTablesFor(debug_info_, positions, compilation_directory_),
            store_->code_generator),
        refusals, [&] { return LowerAndRender(body, positions, refusals); });
  }();
  if (!rendered.has_value()) {
    return std::nullopt;
  }
  const hir::CompilationUnit& hir = body.Hir();
  return WriteRendered(
      hir.name, hir.body_name, hir.source_name, *std::move(rendered), positions,
      refusals);
}

auto CppProjectSink::WriteRoot(
    const mir::CompilationUnit& root, const source::PresumedLocs& positions,
    diag::DiagnosticSink& refusals) const -> std::optional<WrittenUnit> {
  const base::WorkStage stage("cpp");
  std::optional<RenderedBody> rendered = Render(root, positions, refusals);
  if (!rendered.has_value()) {
    return std::nullopt;
  }
  return WriteRendered(
      root.name, root.body_name, root.source_name, *std::move(rendered),
      positions, refusals);
}

auto CppProjectSink::WriteRendered(
    const std::string& unit_name, const std::string& body_name,
    const std::string& source_name, RenderedBody rendered,
    const source::PresumedLocs& positions, diag::DiagnosticSink& refusals) const
    -> std::optional<WrittenUnit> {
  backend::cpp::CppUnitArtifacts& artifacts = rendered.artifacts;
  // The static data recording the places the body's code names, which code
  // naming none does without.
  std::optional<backend::cpp::CppArtifact> data;
  if (!rendered.pieces.empty()) {
    data = backend::cpp::EmitCppStaticData(
        mir::SourceLocationUnit(
            unit_name, body_name, rendered.pieces, positions));
  }
  std::vector<
      std::pair<const backend::cpp::CppArtifact*, statistics::ArtifactKind>>
      compiled{{&artifacts.code, statistics::ArtifactKind::kCppSource}};
  if (data.has_value()) {
    compiled.emplace_back(
        &*data, statistics::ArtifactKind::kCppStaticDataSource);
  }
  WrittenUnit written{
      .body_name = body_name,
      .source_name = source_name,
      .translation_units = {},
      .dpi_fragment = std::move(rendered.foreign),
      .declarations = std::move(artifacts.declarations),
      .shared_code = std::move(artifacts.shared_code)};
  std::vector<statistics::Artifact> recorded;
  for (const auto& [file, kind] : compiled) {
    if (auto r = WriteArtifact(*file); !r) {
      refusals.Report(std::move(r.error()));
      return std::nullopt;
    }
    recorded.push_back(
        statistics::Artifact{
            .kind = kind,
            .name = file->relpath,
            .bytes = file->content.size(),
            .made = true});
    written.translation_units.push_back(
        TranslationUnit{
            .relpath = file->relpath,
            .source_name = source_name,
            .includes = file->includes});
  }
  statistics::RecordBody(body_name, source_name, std::move(recorded));
  return written;
}

auto CppProjectSink::FirstStated(
    const WrittenUnit& written, const backend::cpp::CppArtifact& file) -> bool {
  const stable_hash::Fingerprint says =
      stable_hash::FingerprintOfText(file.content);
  const auto [stated, first] = stated_.try_emplace(file.relpath, says);
  if (!first && stated->second != says) {
    throw InternalError(
        std::format(
            "backend::cpp: '{}' states '{}' differently from another body "
            "-- please report this as a bug",
            written.body_name, file.relpath));
  }
  return first;
}

void CppProjectSink::WriteSharedCode(WrittenUnit& written) {
  std::vector<statistics::Artifact> recorded;
  for (const backend::cpp::CppArtifact& code : written.shared_code) {
    if (!FirstStated(written, code)) {
      continue;
    }
    if (auto r = WriteArtifact(code); !r) {
      sink_->Report(std::move(r.error()));
      continue;
    }
    written_.push_back(code.relpath);
    translation_units_.push_back(
        TranslationUnit{
            .relpath = code.relpath,
            .source_name = {},
            .includes = code.includes});
    recorded.push_back(
        statistics::Artifact{
            .kind = statistics::ArtifactKind::kCppSource,
            .name = code.relpath,
            .bytes = code.content.size(),
            .made = true});
  }
  statistics::RecordBody(
      written.body_name, written.source_name, std::move(recorded));
}

void CppProjectSink::WriteDeclarations(WrittenUnit& written) {
  std::vector<statistics::Artifact> recorded;
  for (const backend::cpp::CppArtifact& declaration : written.declarations) {
    if (!FirstStated(written, declaration)) {
      continue;
    }
    if (auto r = WriteArtifact(declaration); !r) {
      sink_->Report(std::move(r.error()));
      continue;
    }
    includes_of_.emplace(declaration.relpath, declaration.includes);
    written_.push_back(declaration.relpath);
    recorded.push_back(
        statistics::Artifact{
            .kind = statistics::ArtifactKind::kCppHeader,
            .name = declaration.relpath,
            .bytes = declaration.content.size(),
            .made = true});
  }
  statistics::RecordBody(
      written.body_name, written.source_name, std::move(recorded));
}

void CppProjectSink::Collect(WrittenUnit written) {
  const base::WorkStage stage("cpp");
  WriteDeclarations(written);
  WriteSharedCode(written);
  for (const TranslationUnit& unit : written.translation_units) {
    written_.push_back(unit.relpath);
  }
  translation_units_.insert(
      translation_units_.end(),
      std::make_move_iterator(written.translation_units.begin()),
      std::make_move_iterator(written.translation_units.end()));
  if (written.dpi_fragment.has_value()) {
    dpi::AddAbiFragment(dpi_fragments_, *std::move(written.dpi_fragment));
  }
}

void CppProjectSink::Finish(
    const mir::CompilationUnit& root, WrittenUnit written,
    std::string_view notices) {
  const base::WorkStage stage("cpp");
  Collect(std::move(written));
  if (sink_->HasErrors()) {
    return;
  }
  const backend::cpp::CppArtifact host_main =
      backend::cpp::EmitCppHostMain(root, notices);
  if (auto r = WriteArtifact(host_main); !r) {
    sink_->Report(std::move(r.error()));
    return;
  }
  Collect(
      WrittenUnit{
          .body_name = root.body_name,
          .source_name = root.source_name,
          .translation_units = {TranslationUnit{
              .relpath = host_main.relpath,
              .source_name = {},
              .includes = host_main.includes}},
          .dpi_fragment = std::nullopt,
          .declarations = {},
          .shared_code = {}});
  if (formatting_ == SourceFormatting::kOn) {
    if (auto formatted = FormatSources(written_, dir_); !formatted) {
      sink_->Report(std::move(formatted.error()));
      return;
    }
  }
  ResolveLineDirectives();
}

// Each file's text is final only once every body is written and formatted, so
// this is the one place a line of it is numbered.
void CppProjectSink::ResolveLineDirectives() {
  switch (debug_info_) {
    case DebugInfo::kNone:
      return;
    case DebugInfo::kLineTablesOnly:
      break;
  }
  for (const std::string& relpath : written_) {
    auto text = ReadFile(dir_ / relpath);
    if (!text) {
      sink_->Report(std::move(text.error()));
      continue;
    }
    if (auto r = WriteFile(
            dir_ / relpath,
            backend::cpp::ResolveLineDirectives(relpath, *text));
        !r) {
      sink_->Report(std::move(r.error()));
    }
  }
}

auto CppProjectSink::TakeSources() -> EmittedCppSources {
  const base::WorkStage stage("cpp");
  for (TranslationUnit& unit : translation_units_) {
    std::set<std::string> reached;
    std::vector<std::string> pending = std::move(unit.includes);
    while (!pending.empty()) {
      std::string file = std::move(pending.back());
      pending.pop_back();
      if (!reached.insert(file).second) continue;
      const auto found = includes_of_.find(file);
      if (found == includes_of_.end()) {
        throw InternalError(
            std::format(
                "backend::cpp: '{}' includes '{}', which the project does not "
                "hold -- please report this as a bug",
                unit.relpath, file));
      }
      pending.insert(pending.end(), found->second.begin(), found->second.end());
    }
    unit.includes.assign(reached.begin(), reached.end());
  }
  return EmittedCppSources{
      .translation_units = std::move(translation_units_),
      .dpi_fragments = std::move(dpi_fragments_)};
}

auto CppProjectSink::WriteArtifact(const backend::cpp::CppArtifact& file) const
    -> diag::Result<void> {
  return WriteFile(dir_ / file.relpath, file.content);
}

auto AssembleProject(
    const RuntimeLocation& runtime, const EmittedCppSources& sources,
    const std::filesystem::path& dir, const HostBuild& host,
    std::span<const DpiLinkInput> dpi_inputs, std::string_view notices)
    -> diag::Result<void> {
  if (auto r = RefuseSonamesNamingAPath(dpi_inputs); !r) {
    return r;
  }
  if (auto r = WriteFile(dir / kNoticesFile, notices); !r) {
    return r;
  }
  auto surface = WriteDpiSurface(runtime, sources.dpi_fragments, dir);
  if (!surface) {
    return std::unexpected(std::move(surface.error()));
  }
  auto carried = CarryDpiInputs(dpi_inputs, host, dir, *surface);
  if (!carried) {
    return std::unexpected(std::move(carried.error()));
  }

  const auto script_path = dir / "build.sh";
  if (auto r = WriteFile(
          script_path,
          RenderBuildScript(host, *carried, sources.translation_units));
      !r) {
    return r;
  }
  std::error_code ec;
  std::filesystem::permissions(
      script_path,
      std::filesystem::perms::owner_exec | std::filesystem::perms::group_exec |
          std::filesystem::perms::others_exec,
      std::filesystem::perm_options::add, ec);
  if (ec) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot make '{}' executable ({})",
        script_path.string(), ec.message());
  }

  return ExportRuntimeTree(
      runtime, dir, host.link_time, host.code_gen.sanitizer);
}

}  // namespace lyra::driver
