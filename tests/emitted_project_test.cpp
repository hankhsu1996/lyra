// What an emitted C++ project is worth once it has left the compiler: that the
// directory rebuilds standalone through the recipe it ships, that a second
// toolchain accepts its headers and still links the runtime the first one
// compiled, that it is built as wide as a caller asked, and that a build whose
// prepared header is refused still produces a program.
//
// Every case here builds a project with the host compiler, several of them more
// than once, and no two can share what one prepared -- a prepared header is
// bound to the paths of the headers it was made from, and every project carries
// its own copy. So the file costs what it asserts, and it is answered on the
// schedule that answers everything else about that path. Cases about the
// command line itself belong beside it in `cli_test.cpp`, which gates.

#include <algorithm>
#include <array>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <fstream>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <ios>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/compiles_at_once.hpp"
#include "tests/framework/debug_lines.hpp"

namespace {

using conformance::framework::ExitedWithCode;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcess;
using lyra::test::CompilesAtOnce;
using lyra::test::ResolveLyra;
using lyra::test::WriteTrivialSource;
using testing::Ne;

// A design that crosses the DPI-C boundary in both directions (LRM 35): a
// package imports a C function, which calls back the function the package
// exports. Both lie in one scope, since a context import runs in the scope
// declaring it and reaches the exports of that scope (LRM 35.5.3).
auto WriteDpiSource(const std::filesystem::path& path) -> void {
  std::ofstream out(path);
  out << "package pkg;\n"
      << "  import \"DPI-C\" context function int call_pkg(input int x);\n"
      << "  export \"DPI-C\" function triple;\n"
      << "  function automatic int triple(int x);\n"
      << "    return x * 3;\n"
      << "  endfunction\n"
      << "endpackage\n"
      << "module Test;\n"
      << "  initial $display(\"dpi %0d\", pkg::call_pkg(7));\n"
      << "endmodule\n";
}

// The foreign half, stating no prototype of its own: the generated ABI header
// carries both the import it defines and the export it calls. It reads a
// header beside it, one under an include directory its declaration states,
// and a macro its declaration defines, whose value holds what a shell would
// take apart, as foreign code written in several files does. The declaration,
// `lyra.toml` beside the design's source, names both halves.
auto WriteDpiForeignSource(const std::filesystem::path& root) -> void {
  std::filesystem::create_directories(root / "c");
  std::filesystem::create_directories(root / "inc");
  std::ofstream(root / "c" / "foreign.c")
      << "#include \"dpi.h\"\n"
      << "#include \"beside.h\"\n"
      << "#include \"searched.h\"\n"
      << "\n"
      << "int call_pkg(int x) {\n"
      << "  return triple(x) * FROM_BESIDE + FROM_SEARCHED;\n"
      << "}\n";
  std::ofstream(root / "c" / "beside.h") << "#define FROM_BESIDE 1\n";
  std::ofstream(root / "inc" / "searched.h")
      << "#define FROM_SEARCHED (SCALE * 2)\n";
  std::ofstream(root / "lyra.toml")
      << "[library]\nname = \"portable\"\nfiles = [\"test.sv\"]\n"
      << "dpi = [\"c/foreign.c\"]\ndpi_defines = [\"SCALE=(1+2)\"]\n"
      << "dpi_incdir = [\"inc\"]\n\n[design]\ntop = [\"Test\"]\n";
}

TEST(LyraEmittedProject, ProducesPortableBuildableProject) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto out_dir = *tmp_or / "out";

  const std::vector<std::string> args = {
      "emit", "cpp", "--top", "Test", "-o", out_dir.string(), src.string()};
  const auto emitted = RunChildProcess(lyra, args);
  ASSERT_THAT(emitted, ExitedWithCode(0))
      << emitted.stdout_text << emitted.stderr_text;
  ASSERT_TRUE(std::filesystem::exists(out_dir / "build.sh"));

  // The directory builds standalone, with no Lyra checkout, through the
  // build.sh it ships.
  const auto program = out_dir / "program";
  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> rebuild = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};
  const auto built = RunChildProcess(*sh_or, rebuild);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;
  ASSERT_TRUE(std::filesystem::exists(program)) << program.string();

  const auto run = RunChildProcess(program, {});
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("ran 42"), std::string::npos)
      << "stdout: " << run.stdout_text;

  // The recipe also takes a compiler the project was not produced with, which
  // is the rest of what portable means: the headers satisfy a second
  // implementation, and the program still links the runtime library the first
  // one compiled. Skipped where no second implementation is installed.
  auto other_or = conformance::framework::FindOnPath("g++");
  if (!other_or) return;
  std::filesystem::remove(program);
  const std::vector<std::string> rebuild_other = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh --cxx '" +
                other_or->string() + "'"};
  const auto other_built = RunChildProcess(*sh_or, rebuild_other);
  ASSERT_THAT(other_built, ExitedWithCode(0)) << other_built.stderr_text;

  const auto other_run = RunChildProcess(program, {});
  EXPECT_THAT(other_run, ExitedWithCode(0)) << other_run.stderr_text;
  EXPECT_NE(other_run.stdout_text.find("ran 42"), std::string::npos)
      << "stdout: " << other_run.stdout_text;
}

// A supported library is taken from a port, its SystemVerilog and its foreign
// half alike, and an emitted project carries what it took: it still builds and
// runs once the store it was taken from is gone.
TEST(LyraEmittedProject, CarriesThePortItTook) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto store = *tmp_or / "store";
  const auto tree = store / "greet" / "1.0" / "1";
  std::filesystem::create_directories(tree / "c");
  std::ofstream(tree / "lyra.toml")
      << "[library]\nname = \"greet\"\nfiles = [\"greet.sv\"]\n"
      << "dpi = [\"c/greet.c\"]\n";
  std::ofstream(tree / "greet.sv")
      << "module greeter;\n"
      << "  import \"DPI-C\" function int greeting();\n"
      << "  initial $display(\"greet %0d\", greeting());\n"
      << "endmodule\n";
  std::ofstream(tree / "c" / "greet.c")
      << "int greeting(void) { return 42; }\n";
  const auto failed = lyra::test::PreparePort(
      store, {.name = "greet", .version = "1.0", .port_version = 1});
  ASSERT_FALSE(failed.has_value()) << *failed;

  const auto project = *tmp_or / "project";
  std::filesystem::create_directories(project);
  std::ofstream(project / "lyra.toml")
      << "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      << "\n[design]\ntop = [\"Top\"]\n"
      << "\n[dependencies]\ngreet = { version = \"1.0\" }\n";
  std::ofstream(project / "top.sv")
      << "module Top;\n  greeter g ();\nendmodule\n";
  const auto out_dir = *tmp_or / "out";
  const auto emitted = lyra::test::RunLyraFrom(
      lyra, project,
      std::format(
          "emit cpp --ports '{}' -o '{}'", store.string(), out_dir.string()));
  ASSERT_THAT(emitted, ExitedWithCode(0)) << emitted.stderr_text;

  std::filesystem::remove_all(store);
  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> rebuild = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};
  const auto built = RunChildProcess(*sh_or, rebuild);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;
  const auto run = RunChildProcess(out_dir / "program", {});
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("greet 42"), std::string::npos)
      << "stdout: " << run.stdout_text;
}

// A project emitted for a debugger states the line of each statement's code,
// and formatting it keeps those lines: a statement the formatter writes over
// several lines still stands at its own line, so no code is at a line of the
// design that holds no statement, or one past the end of its file.
TEST(LyraEmittedProject, KeepsTheLineOfItsCodeOnceFormatted) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  if (!conformance::framework::FindOnPath("clang-format")) {
    GTEST_SKIP() << "no clang-format to format the project with";
  }
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  std::ofstream(*tmp_or / "test.sv")
      << "module Test;\n"
      << "  int first = 1, second = 2, third = 3;\n"
      << "  initial begin\n"
      << "    $display(\"a line the formatter has to wrap %0d %0d %0d\", "
         "first, second, third);\n"
      << "    $display(\"and one more it has to wrap %0d %0d %0d\", third, "
         "second, first);\n"
      << "  end\n"
      << "endmodule\n";
  const auto out_dir = *tmp_or / "out";
  const auto emitted = lyra::test::RunLyraFrom(
      lyra, *tmp_or,
      std::format(
          "emit cpp -g --format --top Test -o '{}' test.sv", out_dir.string()));
  ASSERT_THAT(emitted, ExitedWithCode(0)) << emitted.stderr_text;

  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> rebuild = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};
  const auto built = RunChildProcess(*sh_or, rebuild);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  const auto lines = lyra::test::SourceLinesWithCode(out_dir / "program");
  for (const std::uint32_t line : {4U, 5U}) {
    EXPECT_TRUE(lines.contains({"test.sv", line}))
        << "no code at test.sv:" << line;
  }
  for (const auto& [file, line] : lines) {
    EXPECT_TRUE(file == "test.sv" && line >= 1 && line <= 5)
        << "code at " << file << ":" << line
        << ", where the design holds no statement";
  }
  const auto run = RunChildProcess(out_dir / "program", {});
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
}

// Re-emitting one directory at the other optimization must rebuild. The recipe
// caches a precompiled header beside the project, and a compiler refuses one
// built under different options, so the two builds need separate cache
// entries.
TEST(LyraEmittedProject, RebuildsAfterSwitchingOptimization) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto out_dir = *tmp_or / "out";
  const auto program = out_dir / "program";

  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> rebuild = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};

  for (const std::string_view mode : {"", "-O2"}) {
    std::vector<std::string> args = {"emit", "cpp", "--top",
                                     "Test", "-o",  out_dir.string()};
    if (!mode.empty()) args.emplace_back(mode);
    args.push_back(src.string());
    const auto emitted = RunChildProcess(lyra, args);
    ASSERT_THAT(emitted, ExitedWithCode(0))
        << mode << ": " << emitted.stderr_text;

    const auto built = RunChildProcess(*sh_or, rebuild);
    ASSERT_THAT(built, ExitedWithCode(0)) << mode << ": " << built.stderr_text;

    const auto run = RunChildProcess(program, {});
    EXPECT_THAT(run, ExitedWithCode(0)) << mode << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("ran 42"), std::string::npos)
        << mode << " stdout: " << run.stdout_text;
  }
}

// A wrapper leaves a file behind each time the step it watches runs, so a build
// that never attempted the optimization cannot pass, and one that refuses
// nothing leaves another wherever a link takes the prebuilt runtime, which is
// the plain build. A compile names `-c`; a link does not, and the probe's link
// writes a file named `probe`.
namespace {

struct LinkTimeRefusal {
  std::string_view name;
  std::string_view watched;
  bool refuses = true;
};

constexpr std::array<LinkTimeRefusal, 3> kLinkTimeRefusals{{
    {.name = "refuses-compile", .watched = R"x(*" -flto"*" -c "*)x"},
    {.name = "refuses-link", .watched = R"x(*" -c "*) ;; *" -flto"*)x"},
    {.name = "refuses-nothing",
     .watched = R"x(*" -c "*|*"/probe "*) ;; *" -flto"*)x",
     .refuses = false},
}};

// The two things that build a design: the recipe a project ships, and the
// build Lyra runs itself.
enum class Builder : std::uint8_t {
  kRecipe,
  kLyra,
};

auto NameOf(Builder builder) -> std::string_view {
  switch (builder) {
    case Builder::kRecipe:
      return "recipe";
    case Builder::kLyra:
      return "lyra";
  }
  std::unreachable();
}

class LinkTimeOptimizationRefused
    : public testing::TestWithParam<
          std::tuple<lyra::test::HostCompiler, std::size_t, Builder>> {};

class ProgramBuiltToCheckItsMemory : public testing::TestWithParam<Builder> {};

// What a case is called: the compiler, what its wrapper refuses, and what
// builds.
auto LinkTimeRefusalName(
    const testing::TestParamInfo<LinkTimeOptimizationRefused::ParamType>& info)
    -> std::string {
  const auto& [compiler, refusal, builder] = info.param;
  std::string name = std::format(
      "{}_{}_{}", compiler.name, kLinkTimeRefusals.at(refusal).name,
      NameOf(builder));
  std::ranges::replace(name, '-', '_');
  return name;
}

}  // namespace

// A build under --lto optimizes the design together with the runtime in the
// first way the host compiler and the linker it drives accept, which is theirs
// to say, and a small program built each way decides which. A compiler that
// refuses to compile for it and a linker that refuses to link so each still
// leave a program, from the project's recipe and from the build Lyra runs
// itself; a toolchain refusing nothing links the program optimized and never
// falls back. Each is a wrapper around the compiler that watches, and where it
// refuses fails, exactly that step. A build that optimizes compiles the runtime
// whole, so each builder under each refusal is a case of its own, which is what
// lets a sharded run take them side by side. The runtime's own sources read the
// headers the design's files do, so each is compiled with the header prepared
// for those.
TEST_P(LinkTimeOptimizationRefused, StillBuildsAProgram) {
  const auto [compiler, refusal, builder] = GetParam();
  const LinkTimeRefusal& watching = kLinkTimeRefusals.at(refusal);
  const std::filesystem::path real = compiler.find();
  ASSERT_FALSE(real.empty()) << compiler.name << " was not found";
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);

  const std::string label = std::format("{}-{}", compiler.name, watching.name);
  const auto wrapper = *tmp_or / label;
  const auto attempted_marker = *tmp_or / (label + ".attempted");
  const auto plain_marker = *tmp_or / (label + ".plain");
  const auto offered_marker = *tmp_or / (label + ".offered");
  const auto unoffered_marker = *tmp_or / (label + ".unoffered");
  std::ofstream(wrapper) << "#!/bin/sh\n"
                         << "case \" $* \" in\n"
                         << R"x(*" -include "*" -c "*/src/lyra/*.cpp" "*))x"
                         << " touch '" << offered_marker.string() << "' ;;\n"
                         << R"x(*" -c "*/src/lyra/*.cpp" "*))x" << " touch '"
                         << unoffered_marker.string() << "' ;;\n"
                         << "esac\n"
                         << "case \" $* \" in " << watching.watched
                         << ") touch '" << attempted_marker.string() << "'"
                         << (watching.refuses ? "; exit 1" : "")
                         << " ;; *libcpp_runtime.a*) touch '"
                         << plain_marker.string() << "' ;; esac\n"
                         << "exec '" << real.string() << "' \"$@\"\n";
  std::filesystem::permissions(
      wrapper, std::filesystem::perms::owner_all,
      std::filesystem::perm_options::add);

  std::filesystem::path program;
  switch (builder) {
    case Builder::kRecipe: {
      const auto out_dir = *tmp_or / "out";
      const std::vector<std::string> emit = {"emit",      "cpp",
                                             "-O2",       "--lto",
                                             "--top",     "Test",
                                             "--cxx",     wrapper.string(),
                                             "-o",        out_dir.string(),
                                             src.string()};
      const auto emitted = RunChildProcess(lyra, emit);
      ASSERT_THAT(emitted, ExitedWithCode(0)) << emitted.stderr_text;
      const std::vector<std::string> recipe = {
          "-c", std::format(
                    "cd '{}' && sh build.sh -j {}", out_dir.string(),
                    CompilesAtOnce())};
      const auto built = RunChildProcess(*sh_or, recipe);
      ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
      program = out_dir / "program";
      break;
    }
    case Builder::kLyra: {
      program = *tmp_or / "program";
      const std::vector<std::string> build = {
          "build",
          "--backend",
          "cpp",
          "-O2",
          "--lto",
          "-j",
          std::to_string(CompilesAtOnce()),
          "--top",
          "Test",
          "--cxx",
          wrapper.string(),
          "--cache-dir",
          (*tmp_or / "cache").string(),
          "-o",
          program.string(),
          src.string()};
      const auto built = RunChildProcess(lyra, build);
      ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
      break;
    }
  }
  EXPECT_TRUE(std::filesystem::exists(attempted_marker))
      << "the build never attempted link-time optimization";
  EXPECT_EQ(std::filesystem::exists(plain_marker), watching.refuses)
      << "the build's fallback to the plain build";
  EXPECT_EQ(std::filesystem::exists(offered_marker), !watching.refuses)
      << "the runtime's own sources compiled with the prepared header";
  EXPECT_FALSE(std::filesystem::exists(unoffered_marker))
      << "one of the runtime's own sources compiled without it";
  const auto ran = RunChildProcess(program, {});
  EXPECT_NE(ran.stdout_text.find("ran 42"), std::string::npos)
      << "stdout: " << ran.stdout_text;
}

INSTANTIATE_TEST_SUITE_P(
    LyraEmittedProject, LinkTimeOptimizationRefused,
    testing::Combine(
        testing::Values(
            lyra::test::HostCompiler{
                .name = "clang", .find = &lyra::test::ResolveHostClang},
            lyra::test::HostCompiler{
                .name = "gcc", .find = &lyra::test::ResolveHostGcc}),
        testing::Range<std::size_t>(0, kLinkTimeRefusals.size()),
        testing::Values(Builder::kRecipe, Builder::kLyra)),
    LinkTimeRefusalName);

// A project built to check its memory compiles the design and the runtime with
// its own compiler's sanitizer, from its recipe and from the build Lyra runs
// itself, and the program ends at the first read of storage that has ended,
// with a report naming where it was freed: here the runtime copying text a
// foreign function freed. Before that the design waits under a foreign call,
// which runs on a stack of its own, so a switch the check mistook for a fault
// would be the report printed instead. The execution backend's own check is
// held to the same program. Each builder compiles the runtime whole, so each is
// a case of its own.
TEST_P(ProgramBuiltToCheckItsMemory, ReportsAReadOfFreedStorage) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  import \"DPI-C\" context task pause();\n"
                     << "  import \"DPI-C\" function string gone();\n"
                     << "  export \"DPI-C\" task wait_a_step;\n"
                     << "  task wait_a_step();\n"
                     << "    #1;\n"
                     << "  endtask\n"
                     << "  initial begin\n"
                     << "    string text;\n"
                     << "    pause();\n"
                     << "    text = gone();\n"
                     << "    $display(\"read %0d characters\", text.len());\n"
                     << "  end\n"
                     << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign)
      << "#include <stdlib.h>\n"
      << "#include <string.h>\n"
      << "#include \"dpi.h\"\n"
      << "int pause(void) {\n"
      << "  return wait_a_step();\n"
      << "}\n"
      << "const char* gone(void) {\n"
      << "  char* text = malloc(64);\n"
      << "  strcpy(text, \"text the foreign side has already freed\");\n"
      << "  free(text);\n"
      << "  return text;\n"
      << "}\n";

  std::filesystem::path program;
  switch (GetParam()) {
    case Builder::kRecipe: {
      const auto out_dir = *tmp_or / "out";
      const std::vector<std::string> emit = {
          "emit",      "cpp", "--sanitize",     "address",    "--top",
          "Test",      "-o",  out_dir.string(), "--dpi-link", foreign.string(),
          src.string()};
      const auto emitted = RunChildProcess(lyra, emit);
      ASSERT_THAT(emitted, ExitedWithCode(0)) << emitted.stderr_text;
      const std::vector<std::string> recipe = {
          "-c", std::format(
                    "cd '{}' && sh build.sh -j {}", out_dir.string(),
                    CompilesAtOnce())};
      const auto built = RunChildProcess(*sh_or, recipe);
      ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
      program = out_dir / "program";
      break;
    }
    case Builder::kLyra: {
      program = *tmp_or / "program";
      const std::vector<std::string> build = {
          "build",
          "--backend",
          "cpp",
          "--sanitize",
          "address",
          "-j",
          std::to_string(CompilesAtOnce()),
          "--top",
          "Test",
          "--cache-dir",
          (*tmp_or / "cache").string(),
          "-o",
          program.string(),
          "--dpi-link",
          foreign.string(),
          src.string()};
      const auto built = RunChildProcess(lyra, build);
      ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
      break;
    }
  }
  const auto ran = RunChildProcess(program, {});
  EXPECT_THAT(ran, ExitedWithCode(Ne(0)));
  EXPECT_THAT(
      ran.stderr_text,
      testing::AllOf(
          testing::HasSubstr("ERROR: AddressSanitizer: heap-use-after-free"),
          testing::HasSubstr("freed by thread")));
}

INSTANTIATE_TEST_SUITE_P(
    LyraEmittedProject, ProgramBuiltToCheckItsMemory,
    testing::Values(Builder::kRecipe, Builder::kLyra),
    [](const testing::TestParamInfo<Builder>& info) {
      return std::string(NameOf(info.param));
    });

// Nothing compiled in advance decides whether a build succeeds, at either thing
// that builds a design. The project's recipe prepares a header, and is handed
// it back after every header's timestamp has moved under it, which is what a
// checkout leaves, and what a compiler judging by timestamps would refuse. The
// in-process build is handed back a prepared header that is not one at all.
// Both still owe a program. The timestamps are moved here by hand because Lyra
// no longer moves them itself and a checkout is not something a test can stage.
TEST(LyraEmittedProject, BuildsEvenWhenThePrecompiledHeaderIsRefused) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto out_dir = *tmp_or / "out";

  const std::vector<std::string> emit = {
      "emit", "cpp", "--top", "Test", "-o", out_dir.string(), src.string()};
  const auto emitted = RunChildProcess(lyra, emit);
  ASSERT_THAT(emitted, ExitedWithCode(0)) << emitted.stderr_text;
  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> recipe = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};
  const auto first = RunChildProcess(*sh_or, recipe);
  ASSERT_THAT(first, ExitedWithCode(0)) << first.stderr_text;

  const auto headers = out_dir / "runtime" / "include";
  ASSERT_TRUE(std::filesystem::exists(headers)) << headers.string();
  std::size_t moved = 0;
  for (const auto& entry :
       std::filesystem::recursive_directory_iterator(headers)) {
    if (!entry.is_regular_file()) continue;
    std::filesystem::last_write_time(
        entry.path(), std::filesystem::last_write_time(entry.path()) +
                          std::chrono::hours(24));
    ++moved;
  }
  ASSERT_GT(moved, 0U) << "no header to move under " << headers.string();

  const auto second = RunChildProcess(*sh_or, recipe);
  EXPECT_THAT(second, ExitedWithCode(0))
      << "the recipe was failed by the header it had prepared for itself:\n"
      << second.stderr_text;
  const auto ran = RunChildProcess(out_dir / "program", {});
  EXPECT_NE(ran.stdout_text.find("ran 42"), std::string::npos)
      << "stdout: " << ran.stdout_text;

  // A store of this test's own, so what the second build is handed is what the
  // first one left rather than whatever the developer's store happens to hold.
  // The second build is of another design, so it compiles rather than reusing
  // the program the first one kept, while the header it is handed is the one
  // the first prepared.
  const auto store = *tmp_or / "store";
  const auto program = *tmp_or / "program";
  const auto build = [&](const std::filesystem::path& design) {
    return std::vector<std::string>{
        "build",          "--backend",   "cpp",
        "--top",          "Test",        "-o",
        program.string(), "--cache-dir", store.string(),
        design.string()};
  };
  const auto prepared = RunChildProcess(lyra, build(src));
  ASSERT_THAT(prepared, ExitedWithCode(0)) << prepared.stderr_text;
  // A kept result is named by its digest alone, so the prepared header is
  // found by what the compiler writes at the start of one: clang's mark, or
  // GCC's.
  constexpr std::array<std::string_view, 2> kPreparedHeaderMagic = {
      "CPCH", "gpch"};
  std::size_t spoiled = 0;
  for (const auto& entry : std::filesystem::directory_iterator(store / "cas")) {
    std::string magic(kPreparedHeaderMagic.front().size(), '\0');
    std::ifstream(entry.path(), std::ios::binary)
        .read(magic.data(), static_cast<std::streamsize>(magic.size()));
    if (std::ranges::contains(kPreparedHeaderMagic, magic)) {
      std::ofstream(entry.path(), std::ios::trunc) << "not a prepared header";
      ++spoiled;
    }
  }
  ASSERT_GT(spoiled, 0U) << "the build prepared no header to spoil";

  const auto other = *tmp_or / "other.sv";
  std::ofstream(other) << "module Test;\n"
                       << "  initial $display(\"ran %0d again\", 6 * 7);\n"
                       << "endmodule\n";
  const auto rebuilt = RunChildProcess(lyra, build(other));
  EXPECT_THAT(rebuilt, ExitedWithCode(0))
      << "a build was failed by the header it was handed:\n"
      << rebuilt.stderr_text;
  const auto run = RunChildProcess(program, {});
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("ran 42"), std::string::npos)
      << "stdout: " << run.stdout_text;
}

// How many units are compiled at once is the caller's to say, at both things
// that build a design, and it changes nothing about the program produced: one
// at a time, and as many as the test may run at once. What a width buys is
// measured elsewhere; asserting on it here would be asserting on the machine
// the test happens to run on.
TEST(LyraEmittedProject, TakesTheWidthItIsGiven) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto out_dir = *tmp_or / "out";
  const auto program = out_dir / "program";

  const auto built_program = *tmp_or / "built";
  const std::vector<std::string> build = {
      "build",
      "--backend",
      "cpp",
      "--top",
      "Test",
      "-j",
      std::to_string(CompilesAtOnce()),
      "-o",
      built_program.string(),
      "--cache-dir",
      (*tmp_or / "store").string(),
      src.string()};
  const auto built = RunChildProcess(lyra, build);
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  const auto ran = RunChildProcess(built_program, {});
  EXPECT_NE(ran.stdout_text.find("ran 42"), std::string::npos)
      << "stdout: " << ran.stdout_text;

  const std::vector<std::string> emit = {
      "emit", "cpp", "--top", "Test", "-o", out_dir.string(), src.string()};
  const auto emitted = RunChildProcess(lyra, emit);
  ASSERT_THAT(emitted, ExitedWithCode(0)) << emitted.stderr_text;
  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  ASSERT_GT(CompilesAtOnce(), 1U) << "one at a time is the only width asked";
  for (const std::size_t width : {std::size_t{1}, CompilesAtOnce()}) {
    std::filesystem::remove(program);
    const std::vector<std::string> rebuild = {
        "-c",
        std::format("cd '{}' && sh build.sh -j {}", out_dir.string(), width)};
    const auto built = RunChildProcess(*sh_or, rebuild);
    ASSERT_THAT(built, ExitedWithCode(0)) << width << ": " << built.stderr_text;

    const auto run = RunChildProcess(program, {});
    EXPECT_THAT(run, ExitedWithCode(0)) << width << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("ran 42"), std::string::npos)
        << width << " stdout: " << run.stdout_text;
  }
}

// Emitting and building twice into one directory, with nothing about the design
// changed. The second emit rewrites the same runtime headers, and clang checks
// the precompiled header the recipe kept against them as it loads it -- so a
// generator that rewrote an unchanged file, under a check reading timestamps,
// would make the build reject a header it had just produced.
TEST(LyraEmittedProject, BuildsTwiceIntoOneDirectory) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto out_dir = *tmp_or / "out";
  const auto program = out_dir / "program";

  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> emit = {
      "emit", "cpp", "--top", "Test", "-o", out_dir.string(), src.string()};
  const std::vector<std::string> recipe = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};
  for (const std::string_view pass : {"first", "second"}) {
    const auto emitted = RunChildProcess(lyra, emit);
    ASSERT_THAT(emitted, ExitedWithCode(0))
        << pass << ": " << emitted.stderr_text;
    const auto built = RunChildProcess(*sh_or, recipe);
    ASSERT_THAT(built, ExitedWithCode(0)) << pass << ": " << built.stderr_text;

    const auto run = RunChildProcess(program, {});
    EXPECT_THAT(run, ExitedWithCode(0)) << pass << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("ran 42"), std::string::npos)
        << pass << " stdout: " << run.stdout_text;
  }
}

TEST(LyraEmittedProject, PortableProjectBuildsItsDpiSources) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteDpiSource(*tmp_or / "test.sv");
  WriteDpiForeignSource(*tmp_or);
  // The project is written over the directory the sources lie in, which is
  // where a user typing `-o .` puts it, so it is the foreign boundary alone
  // that the carried sources do not include.
  const auto& out_dir = *tmp_or;

  const std::vector<std::string> args = {"emit", "cpp", "-o", "."};
  const auto emit = RunChildProcess(lyra, args, std::nullopt, *tmp_or);
  ASSERT_THAT(emit, ExitedWithCode(0)) << emit.stdout_text << emit.stderr_text;

  // The emitted directory carries the whole foreign boundary: the generated
  // prototypes, the standard header they are spelled in, and a copy of every
  // file the user's source reads, so it builds where the originals are not
  // reachable.
  EXPECT_TRUE(std::filesystem::exists(out_dir / "dpi.h"));
  EXPECT_TRUE(std::filesystem::exists(out_dir / "svdpi.h"));
  std::filesystem::remove_all(*tmp_or / "c");
  std::filesystem::remove_all(*tmp_or / "inc");

  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> build = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};
  const auto built = RunChildProcess(*sh_or, build);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  const auto run = RunChildProcess(out_dir / "program", {});
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("dpi 27"), std::string::npos)
      << "stdout: " << run.stdout_text;
}

// A project carries foreign code handed over compiled as it carries a source:
// copied in, so it builds after the originals are gone, and its program finds
// each shared library among those copies, beside wherever it is moved to. A
// library whose soname is a path, which a program would look for there rather
// than among the copies, is refused before the project is written.
TEST(LyraEmittedProject, PortableProjectCarriesForeignCodeHandedOverCompiled) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto given = *tmp_or / "given";
  std::filesystem::create_directories(given);
  const auto src = *tmp_or / "test.sv";
  lyra::test::WriteForeignCodeDesign(src);
  const auto compiled = lyra::test::CompileForeignCodeInto(given);
  ASSERT_THAT(compiled, ExitedWithCode(0))
      << compiled.stdout_text << compiled.stderr_text;
  const auto out_dir = *tmp_or / "out";
  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";

  const auto pathed = given / "libpathed.so";
  const std::vector<std::string> make_pathed = {
      "-c", "cc -shared -fPIC -Wl,-soname,sub/libpathed.so '" +
                (given / "shared.c").string() + "' -o '" + pathed.string() +
                "'"};
  const auto made = RunChildProcess(*sh_or, make_pathed);
  ASSERT_THAT(made, ExitedWithCode(0)) << made.stdout_text << made.stderr_text;
  const std::vector<std::string> refused_args = {
      "emit",           "cpp",        "--top",         "Test",      "-o",
      out_dir.string(), "--dpi-link", pathed.string(), src.string()};
  const auto refused = RunChildProcess(lyra, refused_args);
  EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << refused.stdout_text;
  EXPECT_NE(
      refused.stderr_text.find("declares the soname 'sub/libpathed.so'"),
      std::string::npos)
      << refused.stderr_text;
  EXPECT_FALSE(std::filesystem::exists(out_dir / "dpi"));

  const std::vector<std::string> args = {
      "emit",       "cpp",
      "--top",      "Test",
      "-o",         out_dir.string(),
      "--dpi-link", (given / "object.o").string(),
      "--dpi-link", (given / "libarchive.a").string(),
      "--dpi-link", (given / "shared/libshared.so.1").string(),
      "-sv_root",   (given / "plain").string(),
      "-sv_lib",    "libplain",
      src.string()};
  const auto emit = RunChildProcess(lyra, args);
  ASSERT_THAT(emit, ExitedWithCode(0)) << emit.stdout_text << emit.stderr_text;
  std::filesystem::remove_all(given);

  const std::vector<std::string> build = {
      "-c", "cd '" + out_dir.string() + "' && sh build.sh"};
  const auto built = RunChildProcess(*sh_or, build);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  const auto moved = *tmp_or / "moved";
  std::filesystem::rename(out_dir, moved);
  const auto run =
      RunChildProcess(moved / "program", {}, std::nullopt, *tmp_or);
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("foreign 21 22 23 24"), std::string::npos)
      << "stdout: " << run.stdout_text;
}

}  // namespace
