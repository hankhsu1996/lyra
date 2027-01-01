// What the command line itself decides: what a `lyra.toml` declares, what an
// invocation adds to or replaces in that declaration, which top a
// design element may be, what a unit publishes to whoever reads it, how a
// design that fails at run time is reported, and what a build owes whoever
// started it besides the program: a refusal before the work, nothing left
// behind, and a word on where it is.
//
// None of it is a statement about what a backend emits, so a case that has to
// run a design runs it on the backend Lyra ships, and each case costs a few
// small builds. What holds of a run on every path is asked of each path in
// `cli_path_test.cpp`, and what an emitted C++ project is worth once built in
// `emitted_project_test.cpp`.

#include <algorithm>
#include <array>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <format>
#include <fstream>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <ios>
#include <map>
#include <nlohmann/json.hpp>
#include <optional>
#include <ranges>
#include <set>
#include <string>
#include <string_view>
#include <toml.hpp>
#include <tuple>
#include <utility>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/ports/port.hpp"
#include "tests/framework/cli_fixture.hpp"
#include "tests/framework/compiles_at_once.hpp"

namespace {

using conformance::framework::ExitedWithCode;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcess;
using conformance::framework::RunShellScript;
using conformance::framework::RunUnderAddressLimit;
using lyra::test::CachedActions;
using lyra::test::CompilesAtOnce;
using lyra::test::CountEntries;
using lyra::test::CountOccurrences;
using lyra::test::DesignCacheOf;
using lyra::test::ReadJson;
using lyra::test::ReadWholeFile;
using lyra::test::ResolveLyra;
using lyra::test::RunLyraFrom;
using lyra::test::WriteFile;
using lyra::test::WriteLibraryChain;
using lyra::test::WriteProjectNamingItsFiles;
using lyra::test::WriteTrivialSource;
using testing::HasSubstr;
using testing::Ne;
using testing::Not;

TEST(LyraEmit, ReEmitIntoSameDirectorySucceeds) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto out_dir = *tmp_or / "out";

  const std::vector<std::string> args = {
      "emit", "cpp", "--top", "Test", "-o", out_dir.string(), src.string()};
  // The bundled runtime is copied from a read-only source; emitting twice into
  // the same directory must still succeed (the copy is made writable).
  for (int i = 0; i < 2; ++i) {
    const auto emit = RunChildProcess(lyra, args);
    ASSERT_THAT(emit, ExitedWithCode(0))
        << "iteration " << i << ": " << emit.stderr_text;
  }
  EXPECT_TRUE(
      std::filesystem::exists(out_dir / "runtime/lib/libcpp_runtime.a"));
}

// What a variant of the child changes: nothing, only what its bodies do, a
// declaration it adds, or the order it declares its two ports in -- the axes a
// referrer's dependency on the child is judged on.
enum class ChildEdit : std::uint8_t {
  kNone,
  kBodies,
  kDeclaration,
  kPortOrder,
};

// The parts of the child's text an edit chooses: its port list, what it
// declares beside its ports, and its bodies.
struct ChildText {
  std::string_view ports;
  std::string_view declarations;
  std::string_view bodies;
};

auto ChildTextOf(ChildEdit edit) -> ChildText {
  constexpr std::string_view kPorts =
      "    input  logic [31:0] a,\n"
      "    output logic [31:0] y\n";
  constexpr std::string_view kBodies =
      "  always_comb begin\n"
      "    y = a + 32'd1;\n"
      "  end\n";
  switch (edit) {
    case ChildEdit::kNone:
      return ChildText{.ports = kPorts, .declarations = "", .bodies = kBodies};
    case ChildEdit::kBodies:
      return ChildText{
          .ports = kPorts,
          .declarations = "",
          .bodies =
              "  always_comb begin\n"
              "    y = a + 32'd2;\n"
              "  end\n"
              "  initial #1 $display(\"y=%0d\", y);\n"};
    case ChildEdit::kDeclaration:
      return ChildText{
          .ports = kPorts,
          .declarations = "  logic [6:0] added;\n",
          .bodies = kBodies};
    case ChildEdit::kPortOrder:
      return ChildText{
          .ports =
              "    output logic [31:0] y,\n"
              "    input  logic [31:0] a\n",
          .declarations = "",
          .bodies = kBodies};
  }
  std::unreachable();
}

// A parent and the child it instantiates, the child edited as `edit` says.
auto WriteParentAndChild(const std::filesystem::path& path, ChildEdit edit)
    -> void {
  const ChildText child = ChildTextOf(edit);
  std::ofstream out(path);
  out << "module Leaf (\n"
      << child.ports << ");\n"
      << child.declarations << child.bodies;
  out << "endmodule\n"
      << "module Test;\n"
      << "  logic [31:0] src;\n"
      << "  logic [31:0] dst;\n"
      << "  Leaf u (.a(src), .y(dst));\n"
      << "  initial begin\n"
      << "    src = 32'd41;\n"
      << "    #1;\n"
      << "    $display(\"y=%0d\", dst);\n"
      << "  end\n"
      << "endmodule\n";
}

// Everything a referrer of the unit of the definition `definition` compiles
// against, read out of `dir` as one text. That unit is named by its definition
// and the digest of what it publishes, and its declarations are spread over
// several headers;
// which of them a piece of text sits in is the backend's own business, so the
// claim below is made against the whole of what a referrer reads.
auto ReadDeclarationsOf(
    const std::filesystem::path& dir, std::string_view definition)
    -> std::string {
  std::vector<std::filesystem::path> files;
  for (const auto& entry : std::filesystem::directory_iterator(dir)) {
    const std::string name = entry.path().filename().string();
    if (entry.path().extension() == ".hpp" &&
        name.starts_with(std::format("{}__", definition))) {
      files.push_back(entry.path());
    }
  }
  std::ranges::sort(files);
  std::string out;
  for (const std::filesystem::path& file : files) {
    out += ReadWholeFile(file);
  }
  return out;
}

// Emits one variant of that design into its own directory and answers with
// everything the child published.
auto EmitChildSignature(
    const std::filesystem::path& lyra, const std::filesystem::path& root,
    std::string_view variant, ChildEdit edit) -> std::string {
  const auto dir = root / variant;
  std::filesystem::create_directories(dir);
  const auto src = dir / "test.sv";
  WriteParentAndChild(src, edit);
  const auto out_dir = dir / "out";
  const std::vector<std::string> args = {
      "emit", "cpp", "--top", "Test", "-o", out_dir.string(), src.string()};
  const auto emit = RunChildProcess(lyra, args);
  EXPECT_THAT(emit, ExitedWithCode(0)) << variant << ": " << emit.stderr_text;
  return ReadDeclarationsOf(out_dir, "Leaf");
}

// What a unit's referrers compile against is what that unit declares, every
// named declaration being reachable by name (LRM 23.6). An edit confined to its
// bodies must move none of it, even where the bodies keep more state than
// before, and a change to what it declares must.
TEST(LyraEmit, TheSignatureCarriesWhatTheUnitDeclaresAndNothingElse) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const std::string declared =
      EmitChildSignature(lyra, *tmp_or, "declared", ChildEdit::kNone);
  ASSERT_FALSE(declared.empty());

  EXPECT_EQ(
      declared,
      EmitChildSignature(lyra, *tmp_or, "bodies", ChildEdit::kBodies));
  EXPECT_NE(
      declared,
      EmitChildSignature(lyra, *tmp_or, "added", ChildEdit::kDeclaration));
  EXPECT_NE(
      declared,
      EmitChildSignature(lyra, *tmp_or, "reordered", ChildEdit::kPortOrder));
}

// A library spread over a directory with a testbench beside it, declared by a
// `lyra.toml`. Every path in the declaration is relative, which is what makes
// the file's own directory -- rather than whatever directory a command was
// typed in -- the thing these tests are about. The testbench, the define only
// it reads and a configuration naming it are the design's, apart from what the
// library is made of.
auto WriteDeclaredLibrary(const std::filesystem::path& root) -> void {
  std::filesystem::create_directories(root / "rtl");
  std::filesystem::create_directories(root / "include");
  std::filesystem::create_directories(root / "sub");

  std::ofstream header(root / "include" / "width.svh");
  header << "`ifndef LYRA_WIDTH\n`define LYRA_WIDTH 8\n`endif\n";

  std::ofstream leaf(root / "rtl" / "alu.sv");
  leaf << "`include \"width.svh\"\n"
       << "module alu;\n"
       << "  logic [`LYRA_WIDTH-1:0] y;\n"
       << "  initial $display(\"alu width %0d\", $bits(y));\n"
       << "endmodule\n";

  std::ofstream top(root / "rtl" / "soc_tb.sv");
  top << "module soc_tb;\n"
      << "  alu u_alu ();\n"
      << "  initial $display(\"tb trace %0d\", `TRACE);\n"
      << "endmodule\n";

  std::ofstream config(root / "rtl" / "soc_cfg.sv");
  config << "config soc_cfg;\n"
         << "  design soc.soc_tb;\n"
         << "  default liblist soc;\n"
         << "endconfig\n";

  std::ofstream manifest(root / "lyra.toml");
  manifest << "[library]\n"
           << "name = \"soc\"\n"
           << "files = [\"rtl/alu.sv\"]\n"
           << "incdir = [\"include\"]\n"
           << "\n[design]\n"
           << "top = [\"soc_tb\"]\n"
           << "files = [\"rtl/soc_tb.sv\", \"rtl/soc_cfg.sv\"]\n"
           << "defines = [\"TRACE=1\"]\n"
           << "\n[compile]\nsingle_unit = true\n";
}

// The whole point of the file: a library and what is run of it are described
// once, and the command line that runs it carries nothing. Running from a
// subdirectory is the same test asking whether a relative path in the
// declaration was resolved against the declaration or against whatever
// directory the command was typed in.
TEST(LyraManifest, DeclaresWhatIsRunFromAnyDirectoryWithin) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteDeclaredLibrary(*tmp_or);

  for (const auto& from : {*tmp_or, *tmp_or / "sub"}) {
    const auto run = RunLyraFrom(lyra, from, "run --backend llvm");
    ASSERT_THAT(run, ExitedWithCode(0))
        << from.string() << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("tb trace 1"), std::string::npos)
        << from.string() << ": " << run.stdout_text;
    EXPECT_NE(run.stdout_text.find("alu width 8"), std::string::npos)
        << from.string() << ": " << run.stdout_text;
  }
}

// The declared name is the library the cells compiled here belong to (LRM
// 33.3.1), so a configuration may name its own library by it (LRM 33.4.1.1):
// the design statement and the library list below resolve only if the front end
// was told the name.
TEST(LyraManifest, TheCellsBelongToTheDeclaredLibrary) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteDeclaredLibrary(*tmp_or);

  const auto run =
      RunLyraFrom(lyra, *tmp_or, "run --backend llvm --top soc_cfg");
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("tb trace 1"), std::string::npos)
      << run.stdout_text;
  EXPECT_NE(run.stdout_text.find("alu width 8"), std::string::npos)
      << run.stdout_text;
}

// The precedence rule in both directions at once: a define given on the command
// line joins the declaration's rather than replacing it, while a top given
// there replaces the declaration's rather than joining it.
TEST(LyraManifest, CommandLineJoinsMaterialAndReplacesSelection) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteDeclaredLibrary(*tmp_or);

  const auto joined =
      RunLyraFrom(lyra, *tmp_or, "run --backend llvm -D LYRA_WIDTH=16");
  ASSERT_THAT(joined, ExitedWithCode(0)) << joined.stderr_text;
  // The declaration's own define survived, and the command line's won over the
  // default the header would otherwise have supplied.
  EXPECT_NE(joined.stdout_text.find("tb trace 1"), std::string::npos)
      << joined.stdout_text;
  EXPECT_NE(joined.stdout_text.find("alu width 16"), std::string::npos)
      << joined.stdout_text;

  // Where both define one macro, the command line's is the one that stands.
  const auto overridden =
      RunLyraFrom(lyra, *tmp_or, "run --backend llvm -D TRACE=5");
  ASSERT_THAT(overridden, ExitedWithCode(0)) << overridden.stderr_text;
  EXPECT_NE(overridden.stdout_text.find("tb trace 5"), std::string::npos)
      << overridden.stdout_text;

  const auto narrowed =
      RunLyraFrom(lyra, *tmp_or, "run --backend llvm --top alu");
  ASSERT_THAT(narrowed, ExitedWithCode(0)) << narrowed.stderr_text;
  EXPECT_NE(narrowed.stdout_text.find("alu width 8"), std::string::npos)
      << narrowed.stdout_text;
  EXPECT_EQ(narrowed.stdout_text.find("tb trace"), std::string::npos)
      << "the declaration's top was joined rather than replaced: "
      << narrowed.stdout_text;
}

// Naming a source is naming a design outright, so no declaration is searched
// for -- which is what makes an invocation mean the same thing in any
// directory. The tell is that the design's other half is missing. Naming a
// declaration as well names a second design, and a build reads one.
TEST(LyraManifest, NamingASourceUsesNoDeclaration) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteDeclaredLibrary(*tmp_or);

  const auto checked = RunLyraFrom(lyra, *tmp_or, "check rtl/soc_tb.sv");
  EXPECT_THAT(checked, ExitedWithCode(Ne(0))) << checked.stdout_text;
  EXPECT_NE(checked.stderr_text.find("unknown module 'alu'"), std::string::npos)
      << checked.stderr_text;

  const auto both =
      RunLyraFrom(lyra, *tmp_or, "check --config lyra.toml rtl/soc_tb.sv");
  EXPECT_THAT(both, ExitedWithCode(Ne(0))) << both.stdout_text;
  EXPECT_NE(
      both.stderr_text.find(
          "'--config' names a declared design, and the command line names "
          "source files as well"),
      std::string::npos)
      << both.stderr_text;
}

// Every refusal the schema makes, in one case because they are one feature: a
// declaration states what a library is and what is run of it, and anything else
// in it is a mistake that has to be reported rather than ignored.
TEST(LyraManifest, RefusesWhatAFileCannotDeclare) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Refusal {
    std::string_view name;
    std::string_view body;
    std::string_view expected;
    // What the command line says beside the file.
    std::string_view options = {};
  };
  static constexpr std::array<Refusal, 22> kRefusals = {
      {{.name = "unknown-key.toml",
        .body = "[design]\ntops = [\"a\"]\n",
        .expected = "unknown-key.toml:2:1: error: '[design] tops' is not a "
                    "recognized key"},
       {.name = "tool-limit.toml",
        .body = "[compile]\nerror_limit = 10\n",
        .expected = "note: pass '--error-limit' on the command line instead"},
       {.name = "depth-limit.toml",
        .body = "[compile]\nmax_include_depth = 4\n",
        .expected =
            "note: pass '--max-include-depth' on the command line instead"},
       {.name = "bad-std.toml",
        .body = "[library]\nname = \"a\"\n[compile]\nstd = \"1800-2099\"\n",
        .expected = "bad-std.toml:4:7: error: '1800-2099' given to '[compile] "
                    "std' is not what '--std' takes"},
       {.name = "bad-timescale.toml",
        .body = "[library]\nname = \"a\"\n[compile]\ntimescale = \"1ns/1zs\"\n",
        .expected = "bad-timescale.toml:4:13: error: '1ns/1zs' given to "
                    "'[compile] timescale' is not what '--timescale' takes"},
       {.name = "bad-translate-off.toml",
        .body = "[library]\nname = \"a\"\n[compile]\n"
                "translate_off_format = [\"pragma,translate_off\"]\n",
        .expected =
            "bad-translate-off.toml:4:25: error: "
            "'pragma,translate_off' given to '[compile] "
            "translate_off_format' is not what '--translate-off-format' "
            "takes"},
       {.name = "bad-compat-beside-the-command-line.toml",
        .body = "[library]\nname = \"a\"\n[compile]\ncompat = \"loose\"\n",
        .expected = "bad-compat-beside-the-command-line.toml:4:10: error: "
                    "'loose' given to '[compile] compat' is not what "
                    "'--compat' takes",
        .options = "--compat vcs"},
       {.name = "unknown-warning.toml",
        .body = "[compile.warnings]\nno-such-warning = \"warn\"\n",
        .expected = "unknown-warning.toml:2:1: error: '[compile.warnings] "
                    "no-such-warning' names no warning and no group of them"},
       {.name = "bad-level.toml",
        .body = "[compile.warnings]\nbad-procedural-force = \"loud\"\n",
        .expected =
            "bad-level.toml:2:24: error: 'loud' given to "
            "'[compile.warnings] bad-procedural-force' is not 'ignore', "
            "'warn' or 'error'"},
       {.name = "not-a-flag.toml",
        .body = "[compile]\nallow_hierarchical_const = \"yes\"\n",
        .expected = "not-a-flag.toml:2:28: error: '[compile] "
                    "allow_hierarchical_const' is neither true nor false"},
       {.name = "bad-compat.toml",
        .body = "[library]\nname = \"a\"\n[compile]\ncompat = \"loose\"\n",
        .expected = "bad-compat.toml:4:10: error: 'loose' given to '[compile] "
                    "compat' is not what '--compat' takes"},
       {.name = "roots-in-the-library.toml",
        .body = "[library]\nname = \"a\"\ntop = [\"a\"]\n",
        .expected = "roots-in-the-library.toml:3:1: error: '[library] top' is "
                    "not a recognized key"},
       {.name = "unknown-table.toml",
        .body = "[designs]\ntop = [\"a\"]\n",
        .expected = "is not a recognized table"},
       {.name = "invocation-key.toml",
        .body = "[compile]\nlto = true\n",
        .expected = "note: pass '--lto' on the command line instead"},
       {.name = "verify-key.toml",
        .body = "[compile]\nverify_cache = true\n",
        .expected = "note: pass '--verify-cache' on the command line instead"},
       {.name = "debug-key.toml",
        .body = "[compile]\ndebug = true\n",
        .expected = "note: pass '-g' on the command line instead"},
       {.name = "pattern.toml",
        .body = "[library]\nfiles = [\"rtl/*.sv\"]\n",
        .expected = "note: list the files, and find a cell by name with "
                    "'searchdir' and 'searchext'"},
       {.name = "license-pattern.toml",
        .body = "[library]\nlicense_files = [\"LICENSE*\"]\n",
        .expected = "note: list each path"},
       {.name = "bad-assertion-policy.toml",
        .body = "[compile]\nassertions = \"loud\"\n",
        .expected = "bad-assertion-policy.toml:2:14: error: 'loud' given to "
                    "'[compile] assertions' is neither 'check' nor 'skip'"},
       {.name = "bad-covergroup-policy.toml",
        .body = "[compile]\ncovergroups = \"loud\"\n",
        .expected = "bad-covergroup-policy.toml:2:15: error: 'loud' given to "
                    "'[compile] covergroups' is neither 'sample' nor 'skip'"},
       {.name = "name-not-an-identifier.toml",
        .body = "[library]\nname = \"riscv-cpu\"\n",
        .expected = "is not an identifier"},
       {.name = "notices-of-no-name.toml",
        .body = "[library]\nlicense_files = [\"LICENSE\"]\n",
        .expected = "notices-of-no-name.toml:2:17: error: a library naming "
                    "the files its notices are in has to give itself a name"}}};

  for (const auto& refusal : kRefusals) {
    const auto path = *tmp_or / refusal.name;
    std::ofstream(path) << refusal.body;
    const auto checked = RunLyraFrom(
        lyra, *tmp_or,
        std::format("check {} --config '{}'", refusal.options, path.string()));
    EXPECT_THAT(checked, ExitedWithCode(Ne(0))) << refusal.name << ": accepted";
    EXPECT_NE(checked.stderr_text.find(refusal.expected), std::string::npos)
        << refusal.name << ": " << checked.stderr_text;
  }
}

// A build flow lists a library's sources in command files, and a declaration
// names those files rather than listing the sources again. Each is read as the
// front end reads one given with '-F': comments, environment variables, a
// nested '-f' whose paths are spelled from the file naming it and a nested
// '-F' whose paths are spelled from the directory it lies in, reached through
// a link as the front end reaches it. What a command file lists stands beneath
// what the table lists itself: its sources come first, and the table's
// definition of a macro is the one read. Each table that holds sources may name
// them, in the library being built, in what is run of it and in a library
// depended on, whose design is never read. A design nobody depends on needs no
// name: its cells are the build's default library, and the program it builds
// is named after its top.
TEST(LyraManifest, ReadsTheCommandFilesABuildFlowWrites) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path soc = *tmp_or / "soc";
  const std::filesystem::path app = *tmp_or / "app";

  WriteFile(
      soc / "flow" / "files.f",
      "// what the build flow lists for the library\n"
      "+incdir+../include\n"
      "+define+FLOW_WIDTH=4\n"
      "-U FLOW_UNUSED\n"
      "${LYRA_FLOW_RTL}/alu.sv\n"
      "-f nested.f\n"
      "-F ../ip/ip.f\n"
      "-y ../cells +libext+.sv\n");
  WriteFile(soc / "flow" / "nested.f", "../rtl/adder.sv\n");
  // The IP is reached through a link, and a '..' in its command file climbs
  // from where the IP really lies.
  WriteFile(*tmp_or / "vendor" / "ip" / "ip.f", "../common/ip_core.sv\n");
  std::filesystem::create_directory_symlink(
      *tmp_or / "vendor" / "ip", soc / "ip");
  WriteFile(soc / "include" / "width.svh", "`define FLOW_DEPTH 3\n");
  WriteFile(
      soc / "rtl" / "alu.sv",
      "`include \"width.svh\"\n"
      "module alu;\n"
      "  leaf_cell u_leaf ();\n"
      "  initial $display(\"alu width %0d depth %0d\", `FLOW_WIDTH,\n"
      "                   `FLOW_DEPTH);\n"
      "endmodule\n");
  WriteFile(
      soc / "rtl" / "adder.sv",
      "module adder;\n  initial $display(\"adder\");\nendmodule\n");
  WriteFile(
      *tmp_or / "vendor" / "common" / "ip_core.sv",
      "module ip_core;\n  initial $display(\"ip core\");\nendmodule\n");
  WriteFile(
      soc / "cells" / "leaf_cell.sv",
      "module leaf_cell;\n  initial $display(\"leaf cell\");\nendmodule\n");
  WriteFile(
      soc / "rtl" / "extra.sv",
      "module extra;\n  initial $display(\"extra\");\nendmodule\n");
  WriteFile(
      soc / "lyra.toml",
      "[library]\nname = \"soc\"\ncommand_files = [\"flow/files.f\"]\n"
      "files = [\"rtl/extra.sv\"]\ndefines = [\"FLOW_WIDTH=8\"]\n"
      "\n[design]\ncommand_files = [\"bench/never_written.f\"]\n");

  WriteFile(app / "flow" / "lib.f", "../rtl/bridge.sv\n");
  WriteFile(
      app / "rtl" / "bridge.sv",
      "module bridge;\n  initial $display(\"bridge\");\nendmodule\n");
  WriteFile(app / "bench" / "tb.f", "tb.sv\n");
  // A trailing comma in a list of arguments is read only under the tolerant
  // reading the declaration asks for.
  WriteFile(
      app / "bench" / "tb.sv",
      "module tb;\n"
      "  function automatic int add(\n"
      "    input int a,\n"
      "    input int b,\n"
      "  );\n"
      "    return a + b;\n"
      "  endfunction\n"
      "  alu u_alu ();\n"
      "  adder u_adder ();\n"
      "  ip_core u_ip ();\n"
      "  extra u_extra ();\n"
      "  bridge u_bridge ();\n"
      "  initial $display(\"tb sum %0d\", add(2, 3));\n"
      "endmodule\n");
  const auto declare_app = [&](std::string_view compile) {
    WriteFile(
        app / "lyra.toml",
        std::format(
            "[library]\ncommand_files = [\"flow/lib.f\"]\n"
            "\n[design]\ntop = [\"tb\"]\ncommand_files = [\"bench/tb.f\"]\n"
            "\n[dependencies]\nsoc = {{ path = \"../soc\" }}\n{}",
            compile));
  };
  const auto lyra_in = [&](const std::filesystem::path& dir,
                           std::string_view args) {
    return RunShellScript(
        std::format(
            "cd '{}' && LYRA_FLOW_RTL='{}' '{}' {}", dir.string(),
            (soc / "rtl").string(), lyra.string(), args));
  };

  declare_app("\n[compile]\ncompat = \"all\"\n");
  const auto run = lyra_in(app / "bench", "run --backend llvm");
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  for (const std::string_view line :
       {"alu width 8 depth 3", "leaf cell", "adder", "ip core", "extra",
        "bridge", "tb sum 5"}) {
    EXPECT_NE(run.stdout_text.find(line), std::string::npos)
        << line << ": " << run.stdout_text;
  }

  const auto named = lyra_in(
      *tmp_or,
      std::format("check --config '{}'", (app / "lyra.toml").string()));
  EXPECT_THAT(named, ExitedWithCode(0)) << named.stderr_text;

  const auto built = lyra_in(app, "build");
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  EXPECT_TRUE(std::filesystem::is_regular_file(app / "tb"))
      << "the program was not named after the top: " << built.stderr_text;

  declare_app("");
  const auto strict = lyra_in(app, "check");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the declared tolerance was not what read the testbench";

  // The build's default library is called what the standard calls it, so a
  // library depended on cannot take that name as well.
  WriteFile(*tmp_or / "work" / "lyra.toml", "[library]\nname = \"work\"\n");
  WriteFile(
      app / "lyra.toml",
      "[design]\ntop = [\"tb\"]\ncommand_files = [\"bench/tb.f\"]\n"
      "\n[dependencies]\nwork = { path = \"../work\" }\n");
  const auto clash = lyra_in(app, "check");
  EXPECT_THAT(clash, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      clash.stderr_text.find("the build already holds a library of that name"),
      std::string::npos)
      << clash.stderr_text;
}

// A command file a declaration names lists what the library is made of and
// nothing else, so anything else in it, a flag included, is refused where the
// file writes it.
TEST(LyraManifest, RefusesWhatACommandFileCannotList) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "lyra.toml",
      "[design]\ntop = [\"t\"]\ncommand_files = [\"files.f\"]\n");
  WriteFile(*tmp_or / "t.sv", "module t;\nendmodule\n");

  struct Refusal {
    std::string_view listed;
    std::string_view expected;
  };
  static constexpr std::array<Refusal, 8> kRefusals = {
      {{.listed = "t.sv\nrtl/*.sv\n",
        .expected = "files.f:2:1: error: 'rtl/*.sv' is a pattern"},
       {.listed = "t.sv\n--top t\n",
        .expected = "files.f:2:1: error: unknown command line argument "
                    "'--top'"},
       {.listed = "--timescale 1ns/1ps\nt.sv\n",
        .expected = "note: a command file a 'lyra.toml' names lists only "
                    "sources, include directories, macros, and where a cell "
                    "is searched for"},
       {.listed = "t.sv\n--single-unit\n",
        .expected = "files.f:2:1: error: unknown command line argument "
                    "'--single-unit'"},
       {.listed = "-v lib.v\n",
        .expected = "files.f:1:4: error: '-v' in a command file a "
                    "'lyra.toml' names is not yet supported"},
       {.listed = "-f missing.f\n",
        .expected = "files.f:1:4: error: cannot read command file"},
       {.listed = "-f files.f\n", .expected = "is named again"},
       {.listed = "--no-such-option\n",
        .expected = "files.f:1:1: error: unknown command line argument"}}};

  for (const auto& refusal : kRefusals) {
    WriteFile(*tmp_or / "files.f", refusal.listed);
    const auto checked = RunLyraFrom(lyra, *tmp_or, "check");
    EXPECT_THAT(checked, ExitedWithCode(Ne(0)))
        << refusal.listed << ": accepted";
    EXPECT_NE(checked.stderr_text.find(refusal.expected), std::string::npos)
        << refusal.listed << ": " << checked.stderr_text;
  }

  WriteFile(
      *tmp_or / "lyra.toml",
      "[design]\ntop = [\"t\"]\ncommand_files = [\"absent.f\"]\n");
  const auto absent = RunLyraFrom(lyra, *tmp_or, "check");
  EXPECT_THAT(absent, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      absent.stderr_text.find(
          std::format(
              "lyra.toml:3:18: error: cannot read command file '{}'",
              (*tmp_or / "absent.f").string())),
      std::string::npos)
      << absent.stderr_text;
}

// A path a declaration names, in its own keys or in a command file it lists,
// means what the front end makes of the same path on its command line: an
// include directory that names no directory is a warning, and a search
// directory or a source that names nothing is an error. Each is reported where
// it is written.
TEST(LyraManifest, ReportsAPathNamingNothingWhereItIsWritten) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(*tmp_or / "t.sv", "module t;\nendmodule\n");
  WriteFile(*tmp_or / "more.f", "+incdir+no/such\n");

  constexpr std::string_view kListing =
      "[design]\ntop = [\"t\"]\ncommand_files = [\"files.f\"]\n";
  struct Position {
    std::string_view declared;
    std::string_view listed;
    std::string_view expected;
    bool accepted;
    std::string_view args = "check";
  };
  static constexpr std::array<Position, 10> kPositions = {
      {{.declared = kListing,
        .listed = "+incdir+no/such\nt.sv\n",
        .expected = "files.f:1:1: warning: cannot read include directory",
        .accepted = true},
       {.declared = kListing,
        .listed = "+incdir+t.sv\nt.sv\n",
        .expected = "files.f:1:1: warning: cannot read include directory",
        .accepted = true},
       {.declared = kListing,
        .listed = "-f more.f\nt.sv\n",
        .expected = "more.f:1:1: warning: cannot read include directory",
        .accepted = true},
       {.declared = kListing,
        .listed = "-y no/such\nt.sv\n",
        .expected = "files.f:1:4: error: cannot read search directory",
        .accepted = false},
       {.declared = kListing,
        .listed = "t.sv\nabsent.sv\n",
        .expected = "files.f:2:1: error: cannot read source file",
        .accepted = false},
       {.declared = "[design]\ntop = [\"t\"]\nfiles = [\"t.sv\"]\n"
                    "incdir = [\"no/such\"]\n",
        .listed = "",
        .expected = "lyra.toml:4:11: warning: cannot read include directory",
        .accepted = true},
       {.declared =
            "[library]\nfiles = [\"t.sv\"]\n"
            "export_incdir = [\"no/such\"]\n\n[design]\ntop = [\"t\"]\n",
        .listed = "",
        .expected = "lyra.toml:3:18: warning: cannot read include directory",
        .accepted = true},
       {.declared = "[design]\ntop = [\"t\"]\nfiles = [\"t.sv\"]\n"
                    "searchdir = [\"no/such\"]\n",
        .listed = "",
        .expected = "lyra.toml:4:14: error: cannot read search directory",
        .accepted = false},
       {.declared = "[design]\ntop = [\"t\"]\n"
                    "files = [\"t.sv\", \"absent.sv\"]\n",
        .listed = "",
        .expected = "lyra.toml:3:18: error: cannot read source file",
        .accepted = false},
       // The same command file named on the command line, which the front end
       // reads itself.
       {.declared = kListing,
        .listed = "+incdir+no/such\nt.sv\n",
        .expected = "files.f:1:1: warning: include directory",
        .accepted = true,
        .args = "check --top t -F files.f"}}};

  for (const auto& position : kPositions) {
    WriteFile(*tmp_or / "lyra.toml", position.declared);
    WriteFile(*tmp_or / "files.f", position.listed);
    const auto checked = RunLyraFrom(lyra, *tmp_or, position.args);
    if (position.accepted) {
      EXPECT_THAT(checked, ExitedWithCode(0))
          << position.declared << position.listed << checked.stderr_text;
    } else {
      EXPECT_THAT(checked, ExitedWithCode(Ne(0)))
          << position.declared << position.listed << ": accepted";
    }
    EXPECT_NE(checked.stderr_text.find(position.expected), std::string::npos)
        << position.declared << position.listed << checked.stderr_text;
  }

  // A dependency's design is never read into the build, so nothing it names
  // is opened.
  WriteFile(
      *tmp_or / "dep" / "lyra.toml",
      "[library]\nname = \"dep\"\n\n[design]\nincdir = [\"no/such\"]\n"
      "searchdir = [\"no/such\"]\nfiles = [\"absent.sv\"]\n");
  WriteFile(
      *tmp_or / "lyra.toml",
      "[design]\ntop = [\"t\"]\nfiles = [\"t.sv\"]\n\n"
      "[dependencies]\ndep = { path = \"dep\" }\n");
  const auto unread = RunLyraFrom(lyra, *tmp_or, "check");
  EXPECT_THAT(unread, ExitedWithCode(0)) << unread.stderr_text;
  EXPECT_EQ(unread.stderr_text.find("no/such"), std::string::npos)
      << unread.stderr_text;
}

// A foreign source is compiled once (LRM J.4), so the library and the design
// may both name it only where both state the same macros for it; naming it
// under two sets of macros is refused rather than compiled under the first.
TEST(LyraManifest, RefusesAForeignSourceCompiledTwoWays) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(*tmp_or / "top.sv", "module Top;\nendmodule\n");
  WriteFile(*tmp_or / "model.c", "int model(void) { return 1; }\n");
  const auto declare = [&](std::string_view design_macro) {
    WriteFile(
        *tmp_or / "lyra.toml",
        std::format(
            "[library]\nname = \"twice\"\nfiles = [\"top.sv\"]\n"
            "dpi = [\"model.c\"]\ndpi_defines = [\"A\"]\n"
            "\n[design]\ntop = [\"Top\"]\ndpi = [\"model.c\"]\n"
            "dpi_defines = [\"{}\"]\n",
            design_macro));
  };

  declare("A");
  const auto same = RunLyraFrom(lyra, *tmp_or, "check");
  EXPECT_THAT(same, ExitedWithCode(0)) << same.stderr_text;

  declare("B");
  const auto other = RunLyraFrom(lyra, *tmp_or, "check");
  EXPECT_THAT(other, ExitedWithCode(Ne(0))) << other.stdout_text;
  EXPECT_NE(
      other.stderr_text.find("is named twice, with different macros"),
      std::string::npos)
      << other.stderr_text;
}

// A port of the supported library `name` in a store a run is given, its cell
// `<name>er` printing `greeting` and its license file saying whose release it
// is, prepared as Lyra prepares the ports it ships.
auto WritePort(
    const std::filesystem::path& store, std::string_view name,
    std::string_view version, std::string_view port_version,
    std::string_view greeting) -> void {
  const std::filesystem::path tree = store / name / version / port_version;
  WriteFile(
      tree / "lyra.toml", std::format(
                              "[library]\nname = \"{}\"\nfiles = [\"g.sv\"]\n"
                              "license_files = [\"LICENSE\"]\n",
                              name));
  WriteFile(tree / "LICENSE", std::format("the {} release's license\n", name));
  WriteFile(
      tree / "g.sv",
      std::format(
          "module {}er;\n  initial $display(\"{}\");\nendmodule\n", name,
          greeting));
  // A directory whose name is not how a port version is spelled gets no
  // metadata, so a store holding it is one a resolution has to pass over.
  const auto parsed = lyra::ports::ParsePortVersion(port_version);
  if (!parsed) {
    return;
  }
  const auto failed = lyra::test::PreparePort(
      store, {.name = std::string(name),
              .version = std::string(version),
              .port_version = *parsed});
  ASSERT_FALSE(failed.has_value()) << *failed;
}

// A project whose design instantiates `greet`'s cell, taking `greet` at
// `version` from whichever store a run names.
auto WriteGreetedProject(
    const std::filesystem::path& root, std::string_view version) -> void {
  WriteFile(
      root / "lyra.toml",
      std::format(
          "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
          "\n[design]\ntop = [\"Top\"]\n"
          "\n[dependencies]\ngreet = {{ version = \"{}\" }}\n",
          version));
  WriteFile(root / "top.sv", "module Top;\n  greeter g ();\nendmodule\n");
}

// A published port is never changed: every port Lyra ships still has the
// content it was published with, so a change to a port's recipe has to be a new
// port version beside it.
TEST(LyraSupportedLibrary, EveryShippedPortIsTheOnePublished) {
  const auto lyra = ResolveLyra();
  const auto store = lyra::driver::ResolveShippedPortStore(lyra.string());
  ASSERT_TRUE(store.has_value()) << store.error().message;
  std::size_t checked = 0;
  for (const auto& name : std::filesystem::directory_iterator(*store)) {
    for (const auto& version : std::filesystem::directory_iterator(name)) {
      for (const std::int64_t port_version : lyra::ports::PortVersionsIn(
               *store, name.path().filename().string(),
               version.path().filename().string())) {
        const lyra::ports::PortIdentity port{
            .name = name.path().filename().string(),
            .version = version.path().filename().string(),
            .port_version = port_version};
        const auto verified = lyra::ports::VerifiedPort(*store, port);
        EXPECT_TRUE(verified.has_value())
            << "port " << port.name << " " << port.version << " "
            << port.port_version
            << " is not the content it was published with, and a published "
               "port is never changed, so a change is a new port version: "
            << verified.error();
        ++checked;
      }
    }
  }
  EXPECT_GT(checked, 0U) << "no port is shipped at " << store->string();
}

// A port holds a release of someone else's library, so the port of every
// shipped release a project takes when it has locked none names the files its
// notices are in, and the release holds each one.
TEST(LyraSupportedLibrary, TheLatestPortOfEveryShippedReleaseNamesItsNotices) {
  const auto lyra = ResolveLyra();
  const auto store = lyra::driver::ResolveShippedPortStore(lyra.string());
  ASSERT_TRUE(store.has_value()) << store.error().message;
  std::size_t checked = 0;
  for (const auto& name : std::filesystem::directory_iterator(*store)) {
    for (const auto& version : std::filesystem::directory_iterator(name)) {
      const std::vector<std::int64_t> port_versions =
          lyra::ports::PortVersionsIn(
              *store, name.path().filename().string(),
              version.path().filename().string());
      ASSERT_FALSE(port_versions.empty()) << version.path().string();
      const std::filesystem::path tree =
          version.path() / std::to_string(std::ranges::max(port_versions));
      const toml::parse_result manifest =
          toml::parse_file((tree / "lyra.toml").string());
      const toml::array* files =
          manifest["library"]["license_files"].as_array();
      ASSERT_NE(files, nullptr)
          << tree.string() << " names no files its notices are in";
      EXPECT_FALSE(files->empty()) << tree.string();
      for (const toml::node& file : *files) {
        const std::optional<std::string> relative = file.value<std::string>();
        ASSERT_TRUE(relative.has_value()) << tree.string();
        EXPECT_TRUE(std::filesystem::is_regular_file(tree / *relative))
            << tree.string() << " holds no " << *relative;
      }
      ++checked;
    }
  }
  EXPECT_GT(checked, 0U) << "no port is shipped at " << store->string();
}

// The reason a lock exists: a project keeps the port it first took across an
// upgrade of the stores Lyra ships, while a project new to the upgraded store
// takes its latest, and the same content laid out elsewhere is the same port.
// The root's lock records what a library of the project's own took, and that
// library keeps no lock of its own.
TEST(LyraSupportedLibrary, AProjectKeepsThePortItLockedAcrossAnUpgrade) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto before = *tmp_or / "before";
  const auto after = *tmp_or / "after";
  WritePort(before, "greet", "1.0", "1", "greet port 1");
  WritePort(after, "greet", "1.0", "1", "greet port 1");
  WritePort(after, "greet", "1.0", "2", "greet port 2");

  const auto locked = *tmp_or / "locked";
  WriteGreetedProject(locked, "1.0");
  const auto first = RunLyraFrom(
      lyra, locked,
      std::format("run --backend llvm --ports '{}'", before.string()));
  ASSERT_THAT(first, ExitedWithCode(0)) << first.stderr_text;
  EXPECT_NE(first.stdout_text.find("greet port 1"), std::string::npos)
      << first.stdout_text;
  const std::string lock = ReadWholeFile(locked / "lyra.lock");
  EXPECT_NE(lock.find("port_version = 1"), std::string::npos) << lock;

  const auto upgraded = RunLyraFrom(
      lyra, locked,
      std::format("run --backend llvm --ports '{}'", after.string()));
  ASSERT_THAT(upgraded, ExitedWithCode(0)) << upgraded.stderr_text;
  EXPECT_NE(upgraded.stdout_text.find("greet port 1"), std::string::npos)
      << upgraded.stdout_text;
  EXPECT_EQ(ReadWholeFile(locked / "lyra.lock"), lock);

  const auto fresh = *tmp_or / "fresh";
  WriteGreetedProject(fresh, "1.0");
  const auto latest = RunLyraFrom(
      lyra, fresh,
      std::format("run --backend llvm --ports '{}'", after.string()));
  ASSERT_THAT(latest, ExitedWithCode(0)) << latest.stderr_text;
  EXPECT_NE(latest.stdout_text.find("greet port 2"), std::string::npos)
      << latest.stdout_text;
  EXPECT_NE(
      ReadWholeFile(fresh / "lyra.lock").find("port_version = 2"),
      std::string::npos);

  const auto elsewhere = *tmp_or / "moved" / "deeper" / "before";
  std::filesystem::create_directories(elsewhere.parent_path());
  std::filesystem::copy(
      before, elsewhere, std::filesystem::copy_options::recursive);
  const auto moved =
      RunLyraFrom(lyra, locked, "check --ports ../moved/deeper/before");
  EXPECT_THAT(moved, ExitedWithCode(0)) << moved.stderr_text;
  EXPECT_EQ(ReadWholeFile(locked / "lyra.lock"), lock);

  const auto nested = *tmp_or / "nested";
  WriteFile(
      nested / "mid" / "lyra.toml",
      "[library]\nname = \"mid\"\nfiles = []\n"
      "\n[dependencies]\ngreet = { version = \"1.0\" }\n");
  WriteFile(
      nested / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "\n[dependencies]\nmid = { path = \"mid\" }\n");
  WriteFile(nested / "top.sv", "module Top;\nendmodule\n");
  const auto through = RunLyraFrom(
      lyra, nested, std::format("check --ports '{}'", after.string()));
  ASSERT_THAT(through, ExitedWithCode(0)) << through.stderr_text;
  EXPECT_NE(
      ReadWholeFile(nested / "lyra.lock").find("port_version = 2"),
      std::string::npos);
  EXPECT_FALSE(std::filesystem::exists(nested / "mid" / "lyra.lock"));
}

// A project moves to a newer port of a release it locked only when its user
// asks: the libraries named, wherever on the command line, or every one where
// none is named, each taken as though the lock recorded nothing of it. What
// moved is printed and nothing else, and a name the project takes no port of
// is refused, a library taken by its path among them. The declaration is read
// whole, its `[compile]` table included, though no design is read.
TEST(LyraSupportedLibrary, AProjectMovesToANewerPortWhenItsUserAsks) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto before = *tmp_or / "before";
  const auto after = *tmp_or / "after";
  for (const auto& store : {before, after}) {
    WritePort(store, "greet", "1.0", "1", "greet port 1");
    WritePort(store, "wave", "1.0", "1", "wave port 1");
  }
  WritePort(after, "greet", "1.0", "2", "greet port 2");
  WritePort(after, "wave", "1.0", "2", "wave port 2");
  WritePort(after, "greet", "2.0", "1", "greet 2.0 port 1");
  const std::string newer = std::format("--ports '{}'", after.string());

  const auto project = *tmp_or / "project";
  const auto declare = [&](std::string_view greet_version) {
    WriteFile(
        project / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
            "\n[design]\ntop = [\"Top\"]\n"
            "\n[compile]\nstd = \"1800-2023\"\n"
            "\n[dependencies]\ngreet = {{ version = \"{}\" }}\n"
            "wave = {{ version = \"1.0\" }}\nlocal = {{ path = \"local\" }}\n",
            greet_version));
  };
  declare("1.0");
  WriteFile(
      project / "local" / "lyra.toml",
      "[library]\nname = \"local\"\nfiles = []\n");
  WriteFile(
      project / "top.sv",
      "module Top;\n  greeter g ();\n  waveer w ();\nendmodule\n");
  ASSERT_THAT(
      RunLyraFrom(
          lyra, project, std::format("check --ports '{}'", before.string())),
      ExitedWithCode(0));
  const std::string lock = ReadWholeFile(project / "lyra.lock");
  const auto ran = [&](std::string_view expected_greet,
                       std::string_view expected_wave) {
    const auto run =
        RunLyraFrom(lyra, project, std::format("run --backend llvm {}", newer));
    ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
    EXPECT_NE(run.stdout_text.find(expected_greet), std::string::npos)
        << run.stdout_text;
    EXPECT_NE(run.stdout_text.find(expected_wave), std::string::npos)
        << run.stdout_text;
  };

  // An update exists to change the lock, which '--locked' forbids, and it
  // reads no design, which the front end's options describe; a path one of
  // them names is never read.
  for (const std::string_view given :
       {"--locked", "--top Top", "-y nodir", "-f nofile.f"}) {
    const auto refused =
        RunLyraFrom(lyra, project, std::format("update {} {}", given, newer));
    EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << given;
    EXPECT_NE(
        refused.stderr_text.find(
            std::format(
                "error: unknown command line argument '{}'",
                given.substr(0, given.find(' ')))),
        std::string::npos)
        << refused.stderr_text;
  }
  EXPECT_EQ(ReadWholeFile(project / "lyra.lock"), lock);

  const auto one =
      RunLyraFrom(lyra, project, std::format("update {} greet", newer));
  ASSERT_THAT(one, ExitedWithCode(0)) << one.stderr_text;
  EXPECT_EQ(one.stdout_text, "port 2 of greet 1.0 (was port 1 of greet 1.0)\n");
  ran("greet port 2", "wave port 1");

  const auto every =
      RunLyraFrom(lyra, project, std::format("update {}", newer));
  ASSERT_THAT(every, ExitedWithCode(0)) << every.stderr_text;
  EXPECT_EQ(every.stdout_text, "port 2 of wave 1.0 (was port 1 of wave 1.0)\n");
  ran("greet port 2", "wave port 2");

  const auto again =
      RunLyraFrom(lyra, project, std::format("update {}", newer));
  ASSERT_THAT(again, ExitedWithCode(0)) << again.stderr_text;
  EXPECT_EQ(again.stdout_text, "");

  const std::string moved = ReadWholeFile(project / "lyra.lock");
  for (const std::string_view name : {"nope", "local"}) {
    const auto unknown = RunLyraFrom(
        lyra, project, std::format("update greet {} {}", name, newer));
    EXPECT_THAT(unknown, ExitedWithCode(Ne(0))) << name;
    EXPECT_NE(
        unknown.stderr_text.find(
            std::format(
                "'{}' names no supported library this project takes", name)),
        std::string::npos)
        << unknown.stderr_text;
  }
  EXPECT_EQ(ReadWholeFile(project / "lyra.lock"), moved);

  // A release the manifest moved to is named beside the one it moved from.
  declare("2.0");
  const auto released =
      RunLyraFrom(lyra, project, std::format("update greet {}", newer));
  ASSERT_THAT(released, ExitedWithCode(0)) << released.stderr_text;
  EXPECT_EQ(
      released.stdout_text, "port 1 of greet 2.0 (was port 2 of greet 1.0)\n");

  const auto fresh = *tmp_or / "fresh";
  WriteGreetedProject(fresh, "1.0");
  const auto first = RunLyraFrom(lyra, fresh, std::format("update {}", newer));
  ASSERT_THAT(first, ExitedWithCode(0)) << first.stderr_text;
  EXPECT_EQ(first.stdout_text, "port 2 of greet 1.0\n");
  EXPECT_NE(
      ReadWholeFile(fresh / "lyra.lock").find("port_version = 2"),
      std::string::npos);

  const auto nowhere = *tmp_or / "nowhere";
  std::filesystem::create_directories(nowhere / ".git");
  const auto undeclared =
      RunLyraFrom(lyra, nowhere, std::format("update {}", newer));
  EXPECT_THAT(undeclared, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      undeclared.stderr_text.find("found no 'lyra.toml'"), std::string::npos)
      << undeclared.stderr_text;
}

// The lock is the build's own output, so writing it changes nothing the next
// build reads: a build after the one that wrote or rewrote the lock hits the
// cache, and so does one whose lock is written differently but records the same
// ports. A lock that moves a library to another port is a change, and a lock
// moved back hits what was cached for it.
TEST(LyraSupportedLibrary, ALockTheBuildWritesIsNoChangeToTheNextBuild) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto ports = *tmp_or / "ports";
  const auto stats = *tmp_or / "stats.json";
  WritePort(ports, "greet", "1.0", "1", "greet port 1");
  const auto project = *tmp_or / "project";
  WriteGreetedProject(project, "1.0");
  const std::string common = std::format(
      "--ports '{}' --cache-dir '{}' --stats-file '{}'", ports.string(),
      (*tmp_or / "cache").string(), stats.string());
  // The design cache record of a run that printed `printed`.
  const auto run = [&](std::string_view printed, std::string_view after) {
    std::filesystem::remove(stats);
    const auto ran = RunLyraFrom(
        lyra, project, std::format("run --backend llvm {}", common));
    EXPECT_THAT(ran, ExitedWithCode(0)) << after << ": " << ran.stderr_text;
    EXPECT_NE(ran.stdout_text.find(printed), std::string::npos)
        << after << ": " << ran.stdout_text;
    return DesignCacheOf(stats);
  };
  const auto hit = [&](std::string_view printed, std::string_view after) {
    const nlohmann::json cache = run(printed, after);
    EXPECT_EQ(cache.value("hit", false), true) << after << ": " << cache.dump();
  };
  const auto miss = [&](std::string_view printed, std::string_view reason,
                        std::string_view after) {
    const nlohmann::json cache = run(printed, after);
    EXPECT_EQ(cache.value("hit", true), false) << after << ": " << cache.dump();
    EXPECT_EQ(cache.value("miss_reason", ""), reason)
        << after << ": " << cache.dump();
  };

  miss("greet port 1", "not_cached", "no lock yet");
  ASSERT_TRUE(std::filesystem::exists(project / "lyra.lock"));
  hit("greet port 1", "the lock the build wrote");
  const std::string port_one = ReadWholeFile(project / "lyra.lock");

  WriteFile(project / "lyra.lock", "# moved by hand\n" + port_one);
  hit("greet port 1", "the same ports written otherwise");

  // A record of a library the project no longer declares, which the build
  // drops by writing the lock again.
  WriteFile(
      project / "lyra.lock",
      port_one +
          "\n[[library]]\nname = \"gone\"\nversion = \"1.0\"\nport_version = "
          "1\ndigest = \"0\"\n");
  hit("greet port 1", "a stale lock");
  EXPECT_EQ(ReadWholeFile(project / "lyra.lock"), port_one);
  hit("greet port 1", "the lock the build rewrote");

  // The first build chose its port from what the store held, so another port
  // beside it is a change to that read; one that read the lock is not.
  WritePort(ports, "greet", "1.0", "2", "greet port 2");
  miss("greet port 1", "digest_mismatch", "a port added beside the locked one");
  hit("greet port 1", "a port added, read again");
  const auto updated = RunLyraFrom(
      lyra, project, std::format("update --ports '{}'", ports.string()));
  ASSERT_THAT(updated, ExitedWithCode(0)) << updated.stderr_text;
  miss("greet port 2", "not_cached", "the lock moved to another port");
  hit("greet port 2", "the moved lock again");
  WriteFile(project / "lyra.lock", port_one);
  hit("greet port 1", "the lock moved back");
}

// A port is taken only as it was prepared and as the lock recorded it, a lock
// is read only as Lyra writes one, a published release reaches only what is
// published too, and a build that cannot resolve every dependency, or would
// change a lock it was told not to, leaves the lock as it was.
TEST(LyraSupportedLibrary, RefusesAPortItCannotTrust) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto store = *tmp_or / "store";
  WritePort(store, "greet", "1.0", "1", "greet 1.0");
  WritePort(store, "greet", "2.0", "1", "greet 2.0");
  WritePort(store, "greet", "3.0", "01", "greet 3.0");
  const auto refused = [&](const std::filesystem::path& project,
                           std::string_view args, std::string_view expected) {
    const auto checked = RunLyraFrom(lyra, project, args);
    EXPECT_THAT(checked, ExitedWithCode(Ne(0)))
        << project.string() << ": accepted";
    EXPECT_NE(checked.stderr_text.find(expected), std::string::npos)
        << project.string() << ": " << checked.stderr_text;
  };
  const std::string given = std::format("check --ports '{}'", store.string());

  // Changed after it was prepared, before any project took it: refused, and
  // never recorded in a lock.
  const auto changed = *tmp_or / "changed";
  std::filesystem::copy(
      store, changed, std::filesystem::copy_options::recursive);
  WriteFile(
      changed / "greet" / "1.0" / "1" / "g.sv", "module greeter;\nendmodule\n");
  const auto unlocked = *tmp_or / "unlocked";
  WriteGreetedProject(unlocked, "1.0");
  refused(
      unlocked, std::format("check --ports '{}'", changed.string()),
      "not the sha256:");
  EXPECT_FALSE(std::filesystem::exists(unlocked / "lyra.lock"));

  // Changed after a project locked it: refused against the lock too.
  const auto locked = *tmp_or / "locked";
  WriteGreetedProject(locked, "1.0");
  ASSERT_THAT(RunLyraFrom(lyra, locked, given), ExitedWithCode(0));
  const std::string lock = ReadWholeFile(locked / "lyra.lock");
  refused(
      locked, std::format("check --ports '{}'", changed.string()),
      "not the sha256:");

  // A lock naming a port the store does not hold.
  std::string seventh = lock;
  seventh.replace(seventh.find("port_version = 1"), 16, "port_version = 7");
  WriteFile(locked / "lyra.lock", seventh);
  refused(locked, given, "records port 7 of greet 1.0");

  // A store holding the same port prepared again from other content, which
  // states its own digest: what the lock recorded is not what it holds.
  const auto again = *tmp_or / "again";
  WritePort(again, "greet", "1.0", "1", "greet again");
  WriteFile(locked / "lyra.lock", lock);
  refused(
      locked, std::format("check --ports '{}'", again.string()),
      "records port 1 of greet 1.0 with the digest");

  // A tree whose metadata names another port than the one its place names.
  const auto misnamed = *tmp_or / "misnamed";
  std::filesystem::create_directories(misnamed / "greet" / "1.0");
  std::filesystem::copy(
      store / "greet" / "2.0" / "1", misnamed / "greet" / "1.0" / "1",
      std::filesystem::copy_options::recursive);
  refused(
      unlocked, std::format("check --ports '{}'", misnamed.string()),
      "states port 1 of greet 2.0");

  // A lock listing its libraries out of order, as two changes each adding one
  // may merge into, records the same, and is kept as it is.
  WritePort(store, "wave", "1.0", "1", "wave 1.0");
  const auto ordered = *tmp_or / "ordered";
  WriteFile(
      ordered / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      "\n[dependencies]\ngreet = { version = \"1.0\" }\n"
      "wave = { version = \"1.0\" }\n");
  WriteFile(ordered / "top.sv", "module Top;\nendmodule\n");
  ASSERT_THAT(RunLyraFrom(lyra, ordered, given), ExitedWithCode(0));
  const std::string both = ReadWholeFile(ordered / "lyra.lock");
  const std::size_t greet_at = both.find("\n[[library]]");
  const std::size_t wave_at = both.find("\n[[library]]", greet_at + 1);
  ASSERT_NE(wave_at, std::string::npos) << both;
  const std::string swapped = both.substr(0, greet_at) + both.substr(wave_at) +
                              both.substr(greet_at, wave_at - greet_at);
  WriteFile(ordered / "lyra.lock", swapped);
  const auto kept_order = RunLyraFrom(lyra, ordered, given + " --locked");
  EXPECT_THAT(kept_order, ExitedWithCode(0)) << kept_order.stderr_text;
  EXPECT_EQ(ReadWholeFile(ordered / "lyra.lock"), swapped);

  // A lock not as Lyra writes one: a library written as one table, a key it
  // never writes, and one library recorded twice.
  std::string one_table = lock;
  one_table.replace(one_table.find("[[library]]"), 11, "[library]");
  WriteFile(locked / "lyra.lock", one_table);
  refused(locked, given, "is not a lock file as Lyra writes one");
  WriteFile(locked / "lyra.lock", lock + "source = \"elsewhere\"\n");
  refused(locked, given, "is not a lock file as Lyra writes one");
  WriteFile(
      locked / "lyra.lock", lock + lock.substr(lock.find("\n[[library]]")));
  refused(locked, given, "records library 'greet' twice");
  WriteFile(locked / "lyra.lock", lock);

  // A version the store holds no port of, including one only under a name no
  // port version is spelled with.
  const auto unknown = *tmp_or / "unknown";
  WriteGreetedProject(unknown, "9.9");
  refused(unknown, given, "holds no port of it");
  WriteGreetedProject(unknown, "3.0");
  refused(unknown, given, "holds no port of it");

  // Two releases of one library in one build: a library of the project's own
  // takes greet 1.0, and the design greet 2.0.
  const auto conflict = *tmp_or / "conflict";
  WriteFile(
      conflict / "mid" / "lyra.toml",
      "[library]\nname = \"mid\"\nfiles = []\n"
      "\n[dependencies]\ngreet = { version = \"1.0\" }\n");
  WriteFile(
      conflict / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      "\n[dependencies]\nmid = { path = \"mid\" }\n"
      "greet = { version = \"2.0\" }\n");
  WriteFile(conflict / "top.sv", "module Top;\nendmodule\n");
  refused(conflict, given, "the build already holds a library of that name");
  EXPECT_FALSE(std::filesystem::exists(conflict / "lyra.lock"));

  // A port depending on a library by its path, which is no release.
  const auto nesting_store = *tmp_or / "nesting-store";
  const auto nesting = nesting_store / "nesting" / "1.0" / "1";
  WriteFile(
      nesting / "lyra.toml",
      "[library]\nname = \"nesting\"\nfiles = []\n"
      "\n[dependencies]\ninner = { path = \"inner\" }\n");
  WriteFile(
      nesting / "inner" / "lyra.toml",
      "[library]\nname = \"inner\"\nfiles = []\n");
  const auto first = lyra::ports::ParsePortVersion("1");
  ASSERT_TRUE(first.has_value());
  const auto unprepared = lyra::test::PreparePort(
      nesting_store,
      {.name = "nesting", .version = "1.0", .port_version = *first});
  ASSERT_FALSE(unprepared.has_value()) << *unprepared;
  const auto nested_taker = *tmp_or / "nested-taker";
  WriteFile(
      nested_taker / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      "\n[dependencies]\nnesting = { version = \"1.0\" }\n");
  WriteFile(nested_taker / "top.sv", "module Top;\nendmodule\n");
  refused(
      nested_taker, std::format("check --ports '{}'", nesting_store.string()),
      "'[dependencies] inner' names a path; port 1 of nesting 1.0 as Lyra "
      "prepares it is a published release, which can depend only on another "
      "release");

  // A resolution failing at its second library leaves the lock it found, the
  // first library it took differing from what that lock records.
  const auto midway = *tmp_or / "midway";
  WriteGreetedProject(midway, "1.0");
  ASSERT_THAT(RunLyraFrom(lyra, midway, given), ExitedWithCode(0));
  const std::string kept = ReadWholeFile(midway / "lyra.lock");
  WriteFile(
      midway / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      "\n[dependencies]\ngreet = { version = \"2.0\" }\n"
      "absent = { version = \"1.0\" }\n");
  refused(midway, given, "holds no port of it");
  EXPECT_EQ(ReadWholeFile(midway / "lyra.lock"), kept);

  // Told the lock may not change: a missing lock, and one recording a library
  // no longer declared, are refused and left as they were.
  const auto fresh = *tmp_or / "fresh";
  WriteGreetedProject(fresh, "1.0");
  refused(fresh, given + " --locked", "does not record what this build takes");
  EXPECT_FALSE(std::filesystem::exists(fresh / "lyra.lock"));
  WriteFile(
      midway / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n");
  WriteFile(midway / "top.sv", "module Top;\nendmodule\n");
  refused(midway, given + " --locked", "does not record what this build takes");
  EXPECT_EQ(ReadWholeFile(midway / "lyra.lock"), kept);
  ASSERT_THAT(RunLyraFrom(lyra, midway, given), ExitedWithCode(0));
  EXPECT_EQ(
      ReadWholeFile(midway / "lyra.lock").find("[[library]]"),
      std::string::npos)
      << ReadWholeFile(midway / "lyra.lock");
}

// UVM 1.2 and uvm-core, the library of IEEE 1800.2, are each taken from the
// port Lyra ships: a design names one by version and is read against it, its C
// included, with no store given, under the time scale the design states and
// the port does not, and with nothing told of the port's text.
TEST(LyraSupportedLibrary, UvmIsTakenFromThePortLyraShips) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  for (const std::string_view version : {"1.2", "2020.3.1"}) {
    auto tmp_or = MakeScratchDir();
    ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
    WriteFile(
        *tmp_or / "lyra.toml",
        std::format(
            "[library]\nname = \"bench\"\nfiles = [\"top.sv\"]\n"
            "\n[design]\ntop = [\"Top\"]\n"
            "\n[dependencies]\nuvm = {{ version = \"{}\" }}\n"
            "\n[compile]\ntimescale = \"1ns/1ns\"\n",
            version));
    WriteFile(
        *tmp_or / "top.sv",
        "`include \"uvm_macros.svh\"\n"
        "module Top;\n"
        "  import uvm_pkg::*;\n"
        "  initial `uvm_info(\"TOP\", \"from the shipped port\", UVM_LOW)\n"
        "endmodule\n");
    const auto checked = RunLyraFrom(lyra, *tmp_or, "check");
    ASSERT_THAT(checked, ExitedWithCode(0))
        << "UVM " << version << ": " << checked.stderr_text;
    EXPECT_EQ(checked.stderr_text, "") << "UVM " << version;
    const std::string lock = ReadWholeFile(*tmp_or / "lyra.lock");
    EXPECT_NE(lock.find("name = \"uvm\""), std::string::npos) << lock;
    EXPECT_NE(
        lock.find(std::format("version = \"{}\"", version)), std::string::npos)
        << lock;
    EXPECT_NE(lock.find("port_version = 3"), std::string::npos) << lock;
  }
}

// A build tells its user what their own text gives cause for, and of a
// published release's text -- a port, its declaration included, and whatever a
// port reaches -- and of the text the tool supplies itself, only what the front
// end classes as an error. No warning there is shown, whatever the command line
// turns on or makes an error, and neither is one the front end's reading of the
// standard makes an error. A macro such a text defines is that text wherever
// the user expands it, and what the user hands the macro is the user's. A
// port's text is published however the store holds its files, through links
// to files elsewhere included. The same tree taken by its path is the
// project's own, and is told of in full.
TEST(LyraSupportedLibrary, APublishedTextWarnsOfNothing) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto store = *tmp_or / "store";
  const auto first = lyra::ports::ParsePortVersion("1");
  ASSERT_TRUE(first.has_value());
  const auto prepare = [&](std::string_view name, std::string_view version) {
    const auto failed = lyra::test::PreparePort(
        store, {.name = std::string(name),
                .version = std::string(version),
                .port_version = *first});
    ASSERT_FALSE(failed.has_value()) << *failed;
  };

  // A release whose cell `noisyer` holds `body`, which includes a header of its
  // own and offers its dependents a header of macros. Its declaration names an
  // include directory that is not there, which reading it warns of.
  const auto write_noisy = [&](std::string_view version,
                               std::string_view body) {
    const auto tree = store / "noisy" / version / "1";
    WriteFile(
        tree / "lyra.toml",
        "[library]\nname = \"noisy\"\nfiles = [\"n.sv\"]\n"
        "incdir = [\"private\", \"absent\"]\nexport_incdir = [\"inc\"]\n");
    WriteFile(
        tree / "n.sv",
        std::format(
            "`include \"inner.svh\"\nmodule noisyer;\n{}endmodule\n", body));
    WriteFile(
        tree / "private" / "inner.svh",
        "module inner;\n  initial while (0);\nendmodule\n");
    WriteFile(
        tree / "inc" / "noisy_macros.svh",
        "`define NOISY_WAIT(n) for (int k = 0; k < n; k++);\n"
        "`define NOISY_RUN(statement) statement\n");
    prepare("noisy", version);
  };
  // The last line is a form the front end warns of and its reading of the
  // standard makes an error.
  write_noisy(
      "1.0",
      "  string s = \"\\.(\";\n  initial for (int i = 0; i < 1; i++);\n"
      "  int odd = 'h_F;\n");
  write_noisy("2.0", "  initial undeclared = 1;\n");
  WriteFile(
      store / "outer" / "1.0" / "1" / "lyra.toml",
      "[library]\nname = \"outer\"\nfiles = [\"o.sv\"]\n"
      "\n[dependencies]\nnoisy = { version = \"1.0\" }\n");
  WriteFile(
      store / "outer" / "1.0" / "1" / "o.sv",
      "module outerer;\n  noisyer n ();\n  initial while (0);\nendmodule\n");
  prepare("outer", "1.0");

  const std::string given = std::format("check --ports '{}'", store.string());
  const auto project = [&](std::string_view name, std::string_view dependency,
                           std::string_view top) {
    const auto root = *tmp_or / name;
    WriteFile(
        root / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
            "\n[design]\ntop = [\"Top\"]\n"
            "\n[dependencies]\n{}\n",
            dependency));
    WriteFile(root / "top.sv", top);
    return root;
  };
  const std::string_view uses_noisy =
      "`include \"noisy_macros.svh\"\n"
      "module Top;\n"
      "  noisyer n ();\n"
      "  initial `NOISY_WAIT(2)\n"
      "  initial `NOISY_RUN(for (int j = 0; j < 1; j++);)\n"
      "  initial while (0);\n"
      "endmodule\n";
  const auto warned_of = [](std::string_view at, std::string_view loop) {
    return std::format(
        "{}: warning: {} loop has empty body (put the semicolon on a separate "
        "line to silence this warning) [-Wempty-body]",
        at, loop);
  };

  // Taken as a release: only the user's own loop and the loop the user hands
  // the macro are warned of, and making warnings errors makes only those two
  // errors.
  const auto mine =
      project("mine", "noisy = { version = \"1.0\" }", uses_noisy);
  const auto checked = RunLyraFrom(lyra, mine, given);
  EXPECT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;
  EXPECT_NE(
      checked.stderr_text.find(warned_of("top.sv:5:49", "for")),
      std::string::npos)
      << checked.stderr_text;
  EXPECT_NE(
      checked.stderr_text.find(warned_of("top.sv:6:20", "while")),
      std::string::npos)
      << checked.stderr_text;
  EXPECT_EQ(CountOccurrences(checked.stderr_text, "warning:"), 2U)
      << checked.stderr_text;
  const auto as_errors = RunLyraFrom(lyra, mine, given + " -Werror");
  EXPECT_THAT(as_errors, ExitedWithCode(Ne(0))) << as_errors.stdout_text;
  EXPECT_EQ(CountOccurrences(as_errors.stderr_text, "error:"), 2U)
      << as_errors.stderr_text;
  EXPECT_EQ(CountOccurrences(as_errors.stderr_text, "top.sv:"), 2U)
      << as_errors.stderr_text;

  // The same tree taken by its path is the project's own text.
  const auto by_path = project(
      "by-path",
      std::format(
          "noisy = {{ path = '{}' }}",
          (store / "noisy" / "1.0" / "1").string()),
      uses_noisy);
  const auto own = RunLyraFrom(lyra, by_path, "check");
  EXPECT_THAT(own, ExitedWithCode(Ne(0))) << own.stdout_text;
  EXPECT_EQ(CountOccurrences(own.stderr_text, "warning:"), 7U)
      << own.stderr_text;
  EXPECT_EQ(CountOccurrences(own.stderr_text, "error:"), 1U) << own.stderr_text;
  EXPECT_NE(
      own.stderr_text.find(
          "n.sv:5:15: error: numeric literals must not start with a leading "
          "underscore"),
      std::string::npos)
      << own.stderr_text;
  EXPECT_NE(
      own.stderr_text.find("warning: cannot read include directory"),
      std::string::npos)
      << own.stderr_text;
  EXPECT_NE(
      own.stderr_text.find(
          "n.sv:3:15: warning: unknown character escape sequence '\\.'"),
      std::string::npos)
      << own.stderr_text;
  EXPECT_NE(
      own.stderr_text.find(warned_of("inner.svh:2:20", "while")),
      std::string::npos)
      << own.stderr_text;

  // A release reached through another, a covergroup and a `semaphore`, whose
  // classes are the tool's own text, are told of nothing under every warning
  // made an error.
  const auto quiet = project(
      "quiet", "outer = { version = \"1.0\" }",
      "`include \"noisy_macros.svh\"\n"
      "module Top;\n"
      "  outerer o ();\n"
      "  initial `NOISY_WAIT(2)\n"
      "  covergroup cg with function sample (bit [1:0] x);\n"
      "    value: coverpoint x;\n"
      "  endgroup\n"
      "  cg c = new;\n"
      "  semaphore keys = new(1);\n"
      "  initial begin\n"
      "    keys.get(1);\n"
      "    c.sample(2'd1);\n"
      "    $display(\"%0d\", $rtoi(c.get_coverage()));\n"
      "  end\n"
      "endmodule\n");
  const auto silent = RunLyraFrom(lyra, quiet, given + " -Weverything -Werror");
  EXPECT_THAT(silent, ExitedWithCode(0)) << silent.stderr_text;
  EXPECT_EQ(silent.stderr_text, "");

  // A store laid out as the one Lyra ships, each port's declaration and
  // metadata a file of its own and every other file a link to one elsewhere,
  // publishes the same text.
  const auto linked = *tmp_or / "linked";
  for (const auto& entry :
       std::filesystem::recursive_directory_iterator(store)) {
    const auto at = linked / entry.path().lexically_relative(store);
    const auto name = entry.path().filename();
    if (entry.is_directory()) {
      std::filesystem::create_directories(at);
    } else if (name == "lyra.toml" || name == lyra::ports::kPortMetadataFile) {
      std::filesystem::copy_file(entry.path(), at);
    } else {
      std::filesystem::create_symlink(entry.path(), at);
    }
  }
  const std::string through_links =
      std::format("check --ports '{}'", linked.string());
  const auto linked_checked = RunLyraFrom(lyra, mine, through_links);
  EXPECT_THAT(linked_checked, ExitedWithCode(0)) << linked_checked.stderr_text;
  EXPECT_EQ(CountOccurrences(linked_checked.stderr_text, "warning:"), 2U)
      << linked_checked.stderr_text;
  const auto linked_silent =
      RunLyraFrom(lyra, quiet, through_links + " -Weverything -Werror");
  EXPECT_THAT(linked_silent, ExitedWithCode(0)) << linked_silent.stderr_text;
  EXPECT_EQ(linked_silent.stderr_text, "");

  // An error in a release's text is told, where it is.
  const auto broken = project(
      "broken", "noisy = { version = \"2.0\" }",
      "module Top;\n  noisyer n ();\nendmodule\n");
  const auto refused = RunLyraFrom(lyra, broken, given);
  EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << refused.stdout_text;
  EXPECT_NE(
      refused.stderr_text.find(
          "n.sv:3:11: error: use of undeclared identifier 'undeclared'"),
      std::string::npos)
      << refused.stderr_text;

  // Nothing hidden counts against the number of errors a build shows before
  // it says it stopped showing them.
  const auto one_error = project(
      "one-error", "noisy = { version = \"1.0\" }",
      "module Top;\n  int odd = 'h_F;\n  noisyer n ();\nendmodule\n");
  const auto limited = RunLyraFrom(lyra, one_error, given + " --error-limit=1");
  EXPECT_THAT(limited, ExitedWithCode(Ne(0))) << limited.stdout_text;
  EXPECT_EQ(CountOccurrences(limited.stderr_text, "error:"), 1U)
      << limited.stderr_text;
  EXPECT_NE(limited.stderr_text.find("top.sv:2:15: error:"), std::string::npos)
      << limited.stderr_text;
}

// What an artifact Lyra writes holds of others' work is what it carries the
// notices of. The runtime's text names each work its builds hold -- Lyra's
// own, the standard's attributions, and what the toolchain puts in, its C++
// and C libraries and the kernel's headers, among them -- and nothing only the
// compiler holds. A project `emit cpp`
// writes carries it, then its design's libraries', beside itself as `NOTICES`,
// the text its program prints, and a program checked for its memory carries
// the same, since the sanitizer's runtime is one of the runtime's builds. A
// supported library's port names its release's files as a library of the
// project does, and a library naming a file it does not hold is reported.
TEST(LyraNotices, AnArtifactCarriesTheNoticesOfWhatItHolds) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const auto runtime = lyra::driver::ResolveRuntimeLocation(
      lyra.string(), lyra::driver::RuntimeStatistics::kNotKept);
  ASSERT_TRUE(runtime.has_value()) << runtime.error().message;
  const std::string runtime_notices = ReadWholeFile(runtime->notices);
  for (const std::string_view held :
       {"Lyra (Apache-2.0 WITH LLVM-exception)", "Boost (BSL-1.0)",
        "CaDiCaL (MIT)", "CUDD (BSD-3-Clause)",
        "The Regents of the Univ. of California",
        "libfst (MIT AND BSD-2-Clause)", "zlib (Zlib)",
        "The LLVM Compiler Infrastructure",
        "GCC runtime libraries (GPL-3.0-or-later WITH GCC-exception-3.1)",
        "The GNU C Library (LGPL-2.1-or-later)",
        "Linux kernel headers (GPL-2.0-only WITH Linux-syscall-note)",
        "IEEE Std 1800-2023 C interface headers (NOASSERTION)",
        "the C source code of Annex N.2"}) {
    EXPECT_NE(runtime_notices.find(held), std::string::npos)
        << "the runtime's notices name no '" << held << "'";
  }
  EXPECT_EQ(runtime_notices.find("JSON for Modern C++"), std::string::npos)
      << "the runtime holds what only the compiler holds";

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  lyra::test::WriteNotedProject(*tmp_or);
  const std::string program_notices = std::format(
      "{}\n{}\n{}", runtime_notices, lyra::test::kNotedLibraryNotices,
      lyra::test::kTopLibraryNotices);

  const auto emitted = RunLyraFrom(lyra, *tmp_or / "top", "emit cpp -o out");
  ASSERT_THAT(emitted, ExitedWithCode(0)) << emitted.stderr_text;
  EXPECT_EQ(
      ReadWholeFile(*tmp_or / "top" / "out" / "NOTICES"), program_notices);

  const auto checked = RunLyraFrom(
      lyra, *tmp_or / "top",
      "run --backend llvm --sanitize address -- +lyra+licenses");
  ASSERT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;
  EXPECT_EQ(checked.stdout_text, program_notices);

  const auto store = *tmp_or / "store";
  WritePort(store, "greet", "1.0", "1", "greet 1.0");
  WriteGreetedProject(*tmp_or / "greeted", "1.0");
  const auto greeted = RunLyraFrom(
      lyra, *tmp_or / "greeted",
      std::format(
          "run --backend llvm --ports '{}' -- +lyra+licenses", store.string()));
  ASSERT_THAT(greeted, ExitedWithCode(0)) << greeted.stderr_text;
  EXPECT_EQ(
      greeted.stdout_text,
      std::format(
          "{}\ngreet\n\nthe greet release's license\n", runtime_notices));

  std::filesystem::remove(*tmp_or / "noted" / "legal" / "NOTICE");
  const auto missing = RunLyraFrom(lyra, *tmp_or / "top", "emit cpp -o out");
  EXPECT_THAT(missing, ExitedWithCode(Ne(0))) << missing.stdout_text;
  EXPECT_NE(
      missing.stderr_text.find(
          "which library 'noted' names among the files its notices are in"),
      std::string::npos)
      << missing.stderr_text;
}

// A text macro is named by its name alone (LRM 3.13), and a header one library
// exports is read by each library that includes it, so a value the build gives
// a macro is the value every library of the build reads. The build gives one
// on the command line or in the root's `[design]`, by its defines, its
// undefines and what its command files list, the command line's standing over
// the root's and the root's over a library's own. A library's `[library]`
// defines are its own, and a dependency's `[design]` is never read.
TEST(LyraManifest, TheBuildsMacrosReachEveryLibrary) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "leaf" / "include" / "probe.svh",
      "`ifndef BUILD_WIDTH\n`define BUILD_WIDTH 4\n`endif\n"
      "`ifdef OWN\n`define OWN_SEEN `OWN\n`else\n`define OWN_SEEN 0\n`endif\n"
      "`ifdef GONE\n`define GONE_SEEN 1\n`else\n`define GONE_SEEN 0\n`endif\n"
      "`ifdef LISTED\n`define LISTED_SEEN `LISTED\n`else\n"
      "`define LISTED_SEEN 0\n`endif\n"
      "`ifdef PRIVATE\n`define PRIVATE_SEEN 1\n`else\n"
      "`define PRIVATE_SEEN 0\n`endif\n"
      "`ifdef LEAF_DESIGN\n`define LEAF_DESIGN_SEEN 1\n`else\n"
      "`define LEAF_DESIGN_SEEN 0\n`endif\n"
      "`define PROBE(who) initial $display(\"%s width %0d own %0d gone %0d "
      "listed %0d private %0d leaf design %0d\", who, `BUILD_WIDTH, "
      "`OWN_SEEN, `GONE_SEEN, `LISTED_SEEN, `PRIVATE_SEEN, "
      "`LEAF_DESIGN_SEEN);\n");
  WriteFile(
      *tmp_or / "leaf" / "leaf.sv",
      "`include \"probe.svh\"\nmodule leaf;\n  `PROBE(\"leaf\")\nendmodule\n");
  WriteFile(
      *tmp_or / "leaf" / "lyra.toml",
      "[library]\nname = \"leaf\"\nfiles = [\"leaf.sv\"]\n"
      "export_incdir = [\"include\"]\ndefines = [\"OWN=1\", \"GONE=1\"]\n"
      "\n[design]\ndefines = [\"LEAF_DESIGN=1\"]\n");
  WriteFile(
      *tmp_or / "mid" / "mid.sv",
      "`include \"probe.svh\"\nmodule mid;\n  leaf l ();\n  `PROBE(\"mid\")\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "mid" / "lyra.toml",
      "[library]\nname = \"mid\"\nfiles = [\"mid.sv\"]\n"
      "\n[dependencies]\nleaf = { path = \"../leaf\" }\n");
  WriteFile(
      *tmp_or / "app" / "top.sv",
      "`include \"probe.svh\"\nmodule Top;\n  mid m ();\n  `PROBE(\"app\")\n"
      "endmodule\n");
  WriteFile(*tmp_or / "app" / "bench" / "build.f", "+define+LISTED=6\n");
  WriteFile(
      *tmp_or / "app" / "lyra.toml",
      "[library]\nname = \"app\"\ndefines = [\"PRIVATE=1\"]\n"
      "\n[design]\ntop = [\"Top\"]\nfiles = [\"top.sv\"]\n"
      "command_files = [\"bench/build.f\"]\n"
      "defines = [\"BUILD_WIDTH=16\", \"OWN=9\"]\nundefines = [\"GONE\"]\n"
      "\n[dependencies]\nmid = { path = \"../mid\" }\n");

  const auto run = RunLyraFrom(lyra, *tmp_or / "app", "run --backend llvm");
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  for (const std::string_view line :
       {"app width 16 own 9 gone 0 listed 6 private 1 leaf design 0",
        "mid width 16 own 9 gone 0 listed 6 private 0 leaf design 0",
        "leaf width 16 own 9 gone 0 listed 6 private 0 leaf design 0"}) {
    EXPECT_NE(run.stdout_text.find(line), std::string::npos)
        << "no '" << line << "' in: " << run.stdout_text;
  }

  const auto told = RunLyraFrom(
      lyra, *tmp_or / "app", "run --backend llvm -D BUILD_WIDTH=32");
  ASSERT_THAT(told, ExitedWithCode(0)) << told.stderr_text;
  for (const std::string_view who : {"app", "mid", "leaf"}) {
    EXPECT_NE(
        told.stdout_text.find(std::format("{} width 32", who)),
        std::string::npos)
        << who << ": " << told.stdout_text;
  }
}

// Each library is read in compilation units of its own (LRM 3.12.1): one for
// all its files where it states `single_unit`, else one per file, and a
// library's statement reaches no other library. The command line's answer,
// either way, is every library's. Each library here defines a macro in one
// file and reads it in another, which only a single unit sees.
TEST(LyraManifest, EachLibraryIsReadInTheUnitsItStates) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(*tmp_or / "dep" / "a.sv", "`define DEP_WIDTH 8\n");
  WriteFile(
      *tmp_or / "dep" / "b.sv",
      "module Leaf(output logic [`DEP_WIDTH-1:0] q);\n"
      "  assign q = '1;\n"
      "endmodule\n");
  WriteFile(*tmp_or / "app" / "a.sv", "`define APP_WIDTH 8\n");
  WriteFile(
      *tmp_or / "app" / "top.sv",
      "module Top;\n"
      "  logic [`APP_WIDTH-1:0] q;\n"
      "  Leaf leaf (.q(q));\n"
      "endmodule\n");
  constexpr std::string_view kSingleUnit = "\n[compile]\nsingle_unit = true\n";

  struct Build {
    std::string_view app;
    std::string_view dep;
    std::string_view option;
    // The file that reads a macro it cannot see, or empty where each library
    // is read as a single unit.
    std::string_view unread;
  };
  static constexpr std::array<Build, 5> kBuilds = {
      {{.app = kSingleUnit, .dep = kSingleUnit, .option = "", .unread = ""},
       {.app = kSingleUnit, .dep = "", .option = "", .unread = "b.sv"},
       {.app = "", .dep = kSingleUnit, .option = "", .unread = "top.sv"},
       {.app = "", .dep = "", .option = "--single-unit", .unread = ""},
       {.app = kSingleUnit,
        .dep = kSingleUnit,
        .option = "--single-unit=false",
        .unread = "b.sv"}}};

  for (const Build& build : kBuilds) {
    WriteFile(
        *tmp_or / "dep" / "lyra.toml",
        std::format(
            "[library]\nname = \"dep\"\nfiles = [\"a.sv\", \"b.sv\"]\n{}",
            build.dep));
    WriteFile(
        *tmp_or / "app" / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\nfiles = [\"a.sv\", \"top.sv\"]\n"
            "\n[design]\ntop = [\"Top\"]\n{}"
            "\n[dependencies]\ndep = {{ path = \"../dep\" }}\n",
            build.app));
    const auto checked = RunLyraFrom(
        lyra, *tmp_or / "app", std::format("check {}", build.option));
    const std::string what = std::format(
        "app '{}', dep '{}', '{}'", build.app, build.dep, build.option);
    if (build.unread.empty()) {
      EXPECT_THAT(checked, ExitedWithCode(0))
          << what << ": " << checked.stderr_text;
    } else {
      EXPECT_THAT(checked, ExitedWithCode(Ne(0))) << what << ": read";
      EXPECT_NE(
          checked.stderr_text.find(std::format("{}:", build.unread)),
          std::string::npos)
          << what << ": " << checked.stderr_text;
      EXPECT_NE(
          checked.stderr_text.find("unknown macro or compiler directive"),
          std::string::npos)
          << what << ": " << checked.stderr_text;
    }
  }
}

// Each library is compiled into a library of its own (LRM 33.5.3), so a file
// several libraries list is read into each of them, under each one's macros,
// whatever the others list, and an instance binds the copy its own library
// holds. Here every library reads `Shared.sv` its own way: the root through its
// library and its design or by searching a directory of its own, `left`
// directly, `right` directly, through its command file and a command file that
// one names, and `found` only by searching. A file one library lists more than
// once is one file of it, as the front end reads a command file given with
// '-F'. A package is the exception the standard makes. The package name space
// is one for the design (LRM 3.13), so a package two libraries list is declared
// twice, which the front end reports under a name the build may relax.
TEST(LyraManifest, AFileSeveralLibrariesListIsReadIntoEach) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "shared" / "Shared.sv",
      "function automatic string read_in();\n"
      "  return `LIB;\n"
      "endfunction\n"
      "interface SharedPort;\nendinterface\n"
      "program SharedProgram;\n"
      "  initial $display(\"program read in %s\", read_in());\n"
      "endprogram\n"
      "module Shared;\n"
      "  SharedPort port ();\n"
      "  SharedProgram program_ ();\n"
      "  initial $display(\"Shared read in %s\", read_in());\n"
      "endmodule\n"
      "module Bound;\n"
      "  initial $display(\"bound in %s\", read_in());\n"
      "endmodule\n"
      "bind Shared Bound bound ();\n");
  const auto declare = [&](std::string_view name, std::string_view text) {
    WriteFile(
        *tmp_or / name / "lyra.toml",
        std::format(
            "[library]\nname = \"{0}\"\ndefines = [\"LIB=\\\"{0}\\\"\"]\n{1}",
            name, text));
  };
  WriteFile(
      *tmp_or / "left" / "left.sv",
      "module Left;\n  Shared s ();\nendmodule\n");
  declare("left", "files = [\"../shared/Shared.sv\", \"left.sv\"]\n");
  WriteFile(
      *tmp_or / "right" / "right.sv",
      "module Right;\n  Shared s ();\nendmodule\n");
  WriteFile(
      *tmp_or / "right" / "right.f",
      "../shared/Shared.sv\nright.sv\n-f again.f\n");
  WriteFile(*tmp_or / "right" / "again.f", "../shared/Shared.sv\n");
  declare(
      "right",
      "files = [\"../shared/Shared.sv\"]\ncommand_files = [\"right.f\"]\n");
  WriteFile(
      *tmp_or / "found" / "found.sv",
      "module Found;\n  Shared s ();\nendmodule\n");
  declare(
      "found",
      "files = [\"found.sv\"]\nsearchdir = [\"../shared\"]\n"
      "searchext = [\".sv\"]\n");
  WriteFile(
      *tmp_or / "app" / "top.sv",
      "module Top;\n"
      "  Shared s ();\n"
      "  Left l ();\n"
      "  Right r ();\n"
      "  Found f ();\n"
      "endmodule\n");
  for (const std::string_view reads :
       {"files = [\"../shared/Shared.sv\"]\n"
        "\n[design]\ntop = [\"Top\"]\n"
        "files = [\"../shared/Shared.sv\", \"top.sv\"]\n",
        "searchdir = [\"../shared\"]\nsearchext = [\".sv\"]\n"
        "\n[design]\ntop = [\"Top\"]\nfiles = [\"top.sv\"]\n"}) {
    declare(
        "app", std::format(
                   "{}\n[dependencies]\nleft = {{ path = \"../left\" }}\n"
                   "right = {{ path = \"../right\" }}\n"
                   "found = {{ path = \"../found\" }}\n",
                   reads));
    for (const std::string_view units : {"", "--single-unit"}) {
      const auto run = RunLyraFrom(
          lyra, *tmp_or / "app", std::format("run --backend llvm {}", units));
      ASSERT_THAT(run, ExitedWithCode(0))
          << reads << units << ": " << run.stderr_text;
      for (const std::string_view library : {"app", "left", "right", "found"}) {
        for (const std::string_view what :
             {"Shared read in", "program read in", "bound in"}) {
          const std::string line = std::format("{} {}\n", what, library);
          EXPECT_EQ(CountOccurrences(run.stdout_text, line), 1)
              << reads << units << ": '" << line << "' in: " << run.stdout_text;
        }
      }
    }
  }

  WriteFile(
      *tmp_or / "shared" / "shared_pkg.sv",
      "package SharedPkg;\n  localparam int W = 3;\nendpackage\n");
  declare("left", "files = [\"../shared/shared_pkg.sv\"]\n");
  WriteFile(
      *tmp_or / "app" / "top.sv",
      "module Top;\n  initial $display(\"W %0d\", SharedPkg::W);\nendmodule\n");
  const auto declare_app = [&](std::string_view warnings) {
    declare(
        "app", std::format(
                   "files = [\"../shared/shared_pkg.sv\", \"top.sv\"]\n"
                   "\n[design]\ntop = [\"Top\"]\n"
                   "\n[dependencies]\nleft = {{ path = \"../left\" }}\n{}",
                   warnings));
  };
  declare_app("");
  const auto twice = RunLyraFrom(lyra, *tmp_or / "app", "check");
  EXPECT_THAT(twice, ExitedWithCode(Ne(0))) << twice.stdout_text;
  EXPECT_NE(
      twice.stderr_text.find("error: duplicate definition of 'SharedPkg'"),
      std::string::npos)
      << twice.stderr_text;
  declare_app("\n[compile.warnings]\nduplicate-definition = \"warn\"\n");
  const auto relaxed = RunLyraFrom(lyra, *tmp_or / "app", "run --backend llvm");
  ASSERT_THAT(relaxed, ExitedWithCode(0)) << relaxed.stderr_text;
  EXPECT_NE(relaxed.stdout_text.find("W 3"), std::string::npos)
      << relaxed.stdout_text;
}

// One build is read under one language version, one default time scale and one
// value of each option the front end reads over the whole build, the command
// line's where it gives one, else the root's, and for the language version
// else the one Lyra reads by default; a list is the command line's values and
// then the root's. A dependency stating one is read only where the build reads
// every setting the statement decides as the dependency does, as the front end
// reads both: a list is the set it keeps, a flag nobody gave is off or whatever
// a compatibility mode turns on, two spellings of one version or one time
// scale are one, and a compatibility mode decides every flag and every
// diagnostic's severity it sets, whoever else set them. A warning's level is
// part of that reading too: each diagnostic a dependency's level names is read
// at the severity the build gives it, the root's level with the command line's
// standing over it. A dependency stating none takes the build's. What a
// dependency states that the front end cannot take is refused where its own
// file states it.
TEST(LyraManifest, ADependencyIsReadAsTheBuildIs) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "dep" / "lyra.toml",
      "[library]\nname = \"dep\"\nfiles = []\n"
      "\n[compile]\ntimescale = \"1ns/1ns\"\n");
  const auto declare_root = [&](std::string_view compile) {
    WriteFile(
        *tmp_or / "app" / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
            "\n[dependencies]\ndep = {{ path = \"../dep\" }}\n{}",
            compile));
  };
  WriteFile(*tmp_or / "app" / "top.sv", "module Top;\nendmodule\n");
  const auto check = [&](std::string_view args) {
    return RunLyraFrom(lyra, *tmp_or / "app", args);
  };

  declare_root("\n[compile]\ntimescale = \"1ns/1ns\"\n");
  EXPECT_THAT(check("check"), ExitedWithCode(0));
  const auto overridden = check("check --timescale 1ps/1ps");
  EXPECT_THAT(overridden, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      overridden.stderr_text.find(
          "is '1ns / 1ns' for library 'dep', and the build is read under "
          "'1ps / 1ps'"),
      std::string::npos)
      << overridden.stderr_text;

  declare_root("");
  EXPECT_THAT(check("check"), ExitedWithCode(Ne(0)));
  const auto given = check("check --timescale 1ns/1ns");
  EXPECT_THAT(given, ExitedWithCode(0)) << given.stderr_text;

  WriteFile(
      *tmp_or / "dep" / "lyra.toml",
      "[library]\nname = \"dep\"\nfiles = []\n"
      "\n[compile]\nstd = \"1800-2023\"\n");
  const auto by_default = check("check");
  EXPECT_THAT(by_default, ExitedWithCode(0)) << by_default.stderr_text;
  const auto older = check("check --std 1800-2017");
  EXPECT_THAT(older, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      older.stderr_text.find(
          "is '1800-2023' for library 'dep', and the build is read under "
          "'1800-2017'"),
      std::string::npos)
      << older.stderr_text;

  constexpr std::string_view kWholeBuild =
      "\n[compile]\ncompat = \"all\"\nallow_hierarchical_const = true\n"
      "ignore_directive = [\"celldefine\"]\n";
  WriteFile(
      *tmp_or / "dep" / "lyra.toml",
      std::format("[library]\nname = \"dep\"\nfiles = []\n{}", kWholeBuild));
  declare_root("");
  const auto unstated = check("check");
  EXPECT_THAT(unstated, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      unstated.stderr_text.find(
          "'[compile] allow_hierarchical_const' is 'true' for library 'dep', "
          "and the build is read under 'false'"),
      std::string::npos)
      << unstated.stderr_text;
  const auto given_alike = check(
      "check --compat all --allow-hierarchical-const --ignore-directive "
      "celldefine");
  EXPECT_THAT(given_alike, ExitedWithCode(0)) << given_alike.stderr_text;

  declare_root(kWholeBuild);
  const auto declared_alike = check("check");
  EXPECT_THAT(declared_alike, ExitedWithCode(0)) << declared_alike.stderr_text;
  struct Overridden {
    std::string_view options;
    std::string_view expected;
  };
  for (const Overridden& over : std::array<Overridden, 3>{
           {{.options = "--compat vcs",
             .expected = "'[compile] compat' is 'all' for library 'dep', which "
                         "reads '[compile] allow_dup_initial_drivers' as "
                         "'true', and the "
                         "build reads it as 'false'; reading the libraries of "
                         "one build under different values of it is not yet "
                         "supported"},
            {.options = "--allow-hierarchical-const=false",
             .expected = "'[compile] allow_hierarchical_const' is 'true' for "
                         "library 'dep', and the build is read under 'false'; "
                         "reading the libraries of one build under different "
                         "values of it is not yet supported"},
            {.options = "--ignore-directive resetall",
             .expected = "'[compile] ignore_directive' is 'celldefine' for "
                         "library 'dep', and the build is read under "
                         "'celldefine', 'resetall'"}}}) {
    const auto refused = check(std::format("check {}", over.options));
    EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << over.options;
    EXPECT_NE(refused.stderr_text.find(over.expected), std::string::npos)
        << over.options << ": " << refused.stderr_text;
  }

  WriteFile(
      *tmp_or / "dep" / "lyra.toml",
      "[library]\nname = \"dep\"\nfiles = []\n"
      "\n[compile]\ncompat = \"loose\"\n");
  const auto unreadable = check("check");
  EXPECT_THAT(unreadable, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      unreadable.stderr_text.find(
          "dep/lyra.toml:6:10: error: 'loose' given to '[compile] compat' is "
          "not what '--compat' takes"),
      std::string::npos)
      << unreadable.stderr_text;

  struct Stated {
    std::string_view dependency;
    std::string_view root;
  };
  const auto declare_both = [&](const Stated& stated) {
    WriteFile(
        *tmp_or / "dep" / "lyra.toml",
        std::format(
            "[library]\nname = \"dep\"\nfiles = []\n\n[compile]\n{}\n",
            stated.dependency));
    declare_root(std::format("\n[compile]\n{}\n", stated.root));
  };
  for (const Stated& alike : std::array<Stated, 9>{
           {{.dependency = R"(ignore_directive = ["resetall", "celldefine"])",
             .root = R"(ignore_directive = ["celldefine", "resetall"])"},
            {.dependency = R"(ignore_directive = ["celldefine", "celldefine"])",
             .root = R"(ignore_directive = ["celldefine"])"},
            {.dependency = "allow_hierarchical_const = false", .root = ""},
            {.dependency = "allow_hierarchical_const = true",
             .root = "compat = \"all\""},
            {.dependency = "std = \"latest\"", .root = "std = \"1800-2023\""},
            {.dependency = "timescale = \"1ns/1ps\"",
             .root = "timescale = \"1 ns / 1 ps\""},
            {.dependency = "compat = \"default\"", .root = ""},
            {.dependency = "allow_macro_trailing_space = true",
             .root = "compat = \"vcs\""},
            {.dependency = "incdir_first = true",
             .root = "compat = \"vcs\""}}}) {
    declare_both(alike);
    const auto read = check("check");
    EXPECT_THAT(read, ExitedWithCode(0))
        << alike.dependency << " under " << alike.root << ": "
        << read.stderr_text;
  }
  constexpr std::string_view kWarnsOfAForcedPart =
      "[compile.warnings]\nbad-procedural-force = \"warn\"";
  declare_both(
      {.dependency = kWarnsOfAForcedPart, .root = kWarnsOfAForcedPart});
  const auto warned_alike = check("check");
  EXPECT_THAT(warned_alike, ExitedWithCode(0)) << warned_alike.stderr_text;
  struct Raised {
    Stated stated;
    std::string_view options;
    std::string_view expected;
  };
  for (const Raised& raised : std::array<Raised, 3>{
           {{.stated = {.dependency = kWarnsOfAForcedPart, .root = ""},
             .options = "",
             .expected = "'[compile.warnings] bad-procedural-force' is 'warn' "
                         "for library 'dep', which reads diagnostic "
                         "'bad-procedural-force' as 'Warning', and the build "
                         "reads it as 'Error'; reading the libraries of one "
                         "build under different warning levels is not yet "
                         "supported"},
            {.stated =
                 {.dependency = kWarnsOfAForcedPart,
                  .root = kWarnsOfAForcedPart},
             .options = "-Werror=bad-procedural-force",
             .expected = "'[compile.warnings] bad-procedural-force' is 'warn' "
                         "for library 'dep', which reads diagnostic "
                         "'bad-procedural-force' as 'Warning', and the build "
                         "reads it as 'Error'"},
            {.stated =
                 {.dependency = "compat = \"all\"", .root = "compat = \"all\""},
             .options = "-Werror=bad-procedural-force",
             .expected = "'[compile] compat' is 'all' for library 'dep', which "
                         "reads diagnostic 'bad-procedural-force' as "
                         "'Warning', and the build reads it as 'Error'"}}}) {
    declare_both(raised.stated);
    const auto refused = check(std::format("check {}", raised.options));
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << raised.stated.dependency << " under " << raised.options;
    EXPECT_NE(refused.stderr_text.find(raised.expected), std::string::npos)
        << raised.stated.dependency << " under " << raised.options << ": "
        << refused.stderr_text;
  }
  struct Unlike {
    Stated stated;
    std::string_view expected;
  };
  for (const Unlike& unlike : std::array<Unlike, 6>{
           {{.stated =
                 {.dependency =
                      R"(ignore_directive = ["celldefine", "resetall"])",
                  .root = R"(ignore_directive = ["celldefine"])"},
             .expected = "'[compile] ignore_directive' is 'celldefine', "
                         "'resetall' for library 'dep', and the build is read "
                         "under 'celldefine'"},
            {.stated =
                 {.dependency = "allow_hierarchical_const = true", .root = ""},
             .expected = "'[compile] allow_hierarchical_const' is 'true' for "
                         "library 'dep', and the build is read under "
                         "'false'"},
            {.stated =
                 {.dependency = "allow_macro_trailing_space = false",
                  .root = "compat = \"vcs\""},
             .expected = "'[compile] allow_macro_trailing_space' is 'false' "
                         "for library 'dep', and the build is read under "
                         "'true'"},
            {.stated =
                 {.dependency = "incdir_first = false",
                  .root = "compat = \"vcs\""},
             .expected = "'[compile] incdir_first' is 'false' for library "
                         "'dep', and the build is read under 'true'"},
            {.stated =
                 {.dependency = "compat = \"default\"",
                  .root = "compat = \"vcs\""},
             .expected = "'[compile] compat' is 'default' for library 'dep', "
                         "which reads '[compile] "
                         "allow_array_concat_assign_pattern' as "
                         "'false', and the build reads it as 'true'"},
            {.stated =
                 {.dependency = "compat = \"all\"",
                  .root = "compat = \"vcs\"\n"
                          "allow_toplevel_iface_ports = true\n"
                          "allow_genblk_reference = true\n"
                          "allow_virtual_iface_with_override = true\n"
                          "allow_virtual_iface_hier_refs = true\n"
                          "allow_dup_initial_drivers = true\n"
                          "allow_macro_trailing_space = false\n"
                          "incdir_first = false"},
             .expected = "'[compile] compat' is 'all' for library 'dep', which "
                         "reads diagnostic 'bad-procedural-force' as "
                         "'Warning', and the build reads it as 'Error'"}}}) {
    declare_both(unlike.stated);
    const auto refused = check("check");
    EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << unlike.stated.dependency;
    EXPECT_NE(refused.stderr_text.find(unlike.expected), std::string::npos)
        << unlike.stated.dependency << ": " << refused.stderr_text;
  }
}

// Writes as `file` a module `Part` forcing a bit of a vector -- in its own
// text, in a header beside it that it includes (LRM 22.4), and in a cell it
// instantiates that only a search of `cells` beside it finds -- which LRM
// 10.6.2 forbids and the front end refuses unless its `bad-procedural-force`
// error is lowered; and reading a bit past the vector's end, which LRM 11.5.1
// gives the value x and Lyra reads with a warning.
auto WriteForcingAPart(const std::filesystem::path& file) -> void {
  WriteFile(
      file,
      "module Part;\n"
      "  logic [3:0] v = 4'h0;\n"
      "  initial begin\n"
      "    force v[1] = 1'b1;\n"
      "    #1 $display(\"Part v=%b past=%b\", v, v[5]);\n"
      "  end\n"
      "  `include \"forcing.svh\"\n"
      "  PartForcing forcing ();\n"
      "endmodule\n");
  WriteFile(
      file.parent_path() / "forcing.svh",
      "  logic [3:0] w = 4'h0;\n  initial force w[2] = 1'b1;\n");
  WriteFile(
      file.parent_path() / "cells" / "PartForcing.sv",
      "module PartForcing;\n"
      "  logic [3:0] u = 4'h0;\n"
      "  initial force u[3] = 1'b1;\n"
      "endmodule\n");
}

// The root declares how its build reads the text, so a build from its
// `lyra.toml` needs nothing on the command line: any option of the front end's
// that says how a text is read, each key the option's name with underscores --
// one relaxing what it accepts, a format of comment that disables text -- and
// the level of a warning. The command line stands over what the file declares,
// as it does over every other field, and a `-W` stands over a level where it
// names that warning, while `-Werror` leaves one the file takes as a warning
// as it is. What the root declares is how the whole build is read, so its
// warning levels reach a dependency's text too: the files it lists, the headers
// they include and the cells it finds by name alike.
// Lyra's own reading of the standard -- a select past a vector's end runs, with
// a warning -- holds whatever other warnings the file or the command line
// names. A warning the command line names that the front end does not know is
// said once.
TEST(LyraManifest, TheRootDeclaresHowTheBuildIsRead) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::string store = "--cache-dir=" + (*tmp_or / "store").string();
  const auto run = [&](std::string_view project, std::string_view options) {
    return RunLyraFrom(
        lyra, *tmp_or / project,
        std::format("run --backend llvm {} {}", store, options));
  };

  std::string every =
      "[library]\nname = \"every\"\nfiles = [\"top.sv\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "\n[compile]\nstd = \"1800-2017\"\ntimescale = \"1ns/1ps\"\n"
      "translate_off_format = [\"lint,translate_off,translate_on\"]\n"
      "ignore_directive = [\"unknown_directive\"]\ncompat = \"vcs\"\n";
  for (const std::string_view flag :
       {"allow_use_before_declare",
        "relax_enum_conversions",
        "relax_string_conversions",
        "allow_hierarchical_const",
        "allow_toplevel_iface_ports",
        "allow_recursive_implicit_call",
        "allow_bare_value_param_assignment",
        "allow_self_determined_stream_concat",
        "allow_merging_ansi_ports",
        "allow_genblk_reference",
        "allow_virtual_iface_with_override",
        "allow_virtual_iface_hier_refs",
        "allow_array_concat_assign_pattern",
        "allow_lib_module_redef",
        "allow_cross_auto_bin_max",
        "infer_input_ports_as_vars",
        "allow_multi_driven_locals",
        "allow_dup_initial_drivers",
        "allow_multi_driven_dynamically_sized_arrays",
        "enable_legacy_protect",
        "allow_macro_trailing_space",
        "allow_missing_protected_scope_end",
        "incdir_first",
        "disable_local_includes"}) {
    every += std::format("{} = true\n", flag);
  }
  WriteFile(*tmp_or / "every" / "lyra.toml", every);
  WriteFile(*tmp_or / "every" / "top.sv", "module Top;\nendmodule\n");
  const auto taken = RunLyraFrom(lyra, *tmp_or / "every", "check");
  EXPECT_THAT(taken, ExitedWithCode(0)) << taken.stderr_text;

  WriteFile(
      *tmp_or / "alone" / "top.sv",
      "module Sub;\n"
      "  localparam int P = 4;\n"
      "endmodule\n"
      "module Top;\n"
      "  Sub sub ();\n"
      "  localparam int W = sub.P;\n"
      "  logic [3:0] v = 4'h0;\n"
      "  initial begin\n"
      "    force v[1] = 1'b1;\n"
      "    #1 $display(\"v=%b W=%0d past=%b\", v, W, v[5]);\n"
      "  end\n"
      "  // lint translate_off\n"
      "  this is no SystemVerilog\n"
      "  // lint translate_on\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "alone" / "lyra.toml",
      "[library]\nname = \"alone\"\nfiles = [\"top.sv\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "\n[compile]\nallow_hierarchical_const = true\n"
      "translate_off_format = [\"lint,translate_off,translate_on\"]\n"
      "\n[compile.warnings]\nbad-procedural-force = \"warn\"\n");
  for (const std::string_view naming_neither :
       {"", "-Wno-width-trunc", "-Werror"}) {
    const auto declared = run("alone", naming_neither);
    ASSERT_THAT(declared, ExitedWithCode(0))
        << naming_neither << ": " << declared.stderr_text;
    EXPECT_NE(declared.stdout_text.find("v=0010 W=4 past=x"), std::string::npos)
        << declared.stdout_text;
    for (const std::string_view warned :
         {"warning: lvalue of force/release",
          "warning: cannot refer to element 5"}) {
      EXPECT_NE(declared.stderr_text.find(warned), std::string::npos)
          << naming_neither << ": no '" << warned
          << "' in: " << declared.stderr_text;
    }
  }
  for (const std::string_view stricter :
       {"-Werror=bad-procedural-force", "-Werror=index-oob",
        "--allow-hierarchical-const=false"}) {
    const auto refused = run("alone", stricter);
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << stricter << ": the command line did not stand over what it names";
  }

  const auto misspelled = run("alone", "-Wno-not-a-warning");
  ASSERT_THAT(misspelled, ExitedWithCode(0)) << misspelled.stderr_text;
  EXPECT_EQ(
      CountOccurrences(
          misspelled.stderr_text,
          "unknown warning option '-Wno-not-a-warning'"),
      1U)
      << misspelled.stderr_text;

  WriteFile(
      *tmp_or / "part" / "lyra.toml",
      "[library]\nname = \"part\"\nfiles = [\"part.sv\"]\n"
      "searchdir = [\"cells\"]\nsearchext = [\".sv\"]\n");
  WriteForcingAPart(*tmp_or / "part" / "part.sv");
  const auto declare_app = [&](std::string_view warnings) {
    WriteFile(
        *tmp_or / "app" / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
            "\n[design]\ntop = [\"Top\"]\n"
            "\n[dependencies]\npart = {{ path = \"../part\" }}\n{}",
            warnings));
  };
  WriteFile(
      *tmp_or / "app" / "top.sv", "module Top;\n  Part p ();\nendmodule\n");
  declare_app("");
  const auto strict = run("app", "");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "a part was forced under the standard's reading";
  EXPECT_EQ(
      CountOccurrences(strict.stderr_text, "error: lvalue of force/release"),
      3U)
      << strict.stderr_text;
  declare_app("\n[compile.warnings]\nbad-procedural-force = \"warn\"\n");
  const auto relaxed = run("app", "");
  ASSERT_THAT(relaxed, ExitedWithCode(0)) << relaxed.stderr_text;
  EXPECT_NE(relaxed.stdout_text.find("Part v=0010 past=x"), std::string::npos)
      << relaxed.stdout_text;
}

// A library is one thing in a build and is found where its dependent says it
// is. Each case is a root declaration beside the chain above.
TEST(LyraManifest, RefusesADependencyThatIsNotOneLibrary) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteLibraryChain(*tmp_or);
  WriteFile(
      *tmp_or / "other" / "lyra.toml",
      "[library]\nname = \"base\"\nfiles = []\n");
  WriteFile(
      *tmp_or / "loop" / "lyra.toml",
      "[library]\nname = \"loop\"\n"
      "\n[dependencies]\napp = { path = \"../app\" }\n");
  WriteFile(
      *tmp_or / "older" / "lyra.toml",
      "[library]\nname = \"older\"\n\n[compile]\nstd = \"1800-2017\"\n");
  WriteFile(*tmp_or / "nameless" / "lyra.toml", "[library]\nfiles = []\n");

  struct Refusal {
    std::string_view dependencies;
    std::string_view expected;
  };
  static constexpr std::array<Refusal, 10> kRefusals = {
      {{.dependencies = "prim = \"../prim\"\n",
        .expected = "is not a table saying where the library is declared"},
       {.dependencies = "prim = { git = \"https://example.com/prim\" }\n",
        .expected = "lyra.toml:5:10: error: '[dependencies.prim] git' is not a "
                    "recognized key"},
       {.dependencies = "prim = {}\n",
        .expected = "has to name either a 'path'"},
       {.dependencies = "prim = { path = \"../prim\", version = \"1.0\" }\n",
        .expected = "has to name either a 'path'"},
       {.dependencies = "prim = { path = \"../nowhere\" }\n",
        .expected = "which does not exist"},
       {.dependencies = "primitives = { path = \"../prim\" }\n",
        .expected = "declares library 'prim'"},
       {.dependencies =
            "prim = { path = \"../prim\" }\nbase = { path = \"../other\" }\n",
        .expected = "the build already holds a library of that name"},
       {.dependencies = "loop = { path = \"../loop\" }\n",
        .expected = "makes a library depend on itself (app -> loop -> app)"},
       {.dependencies = "older = { path = \"../older\" }\n",
        .expected = "'[compile] std' is '1800-2017' for library 'older', and "
                    "the build is read under '1800-2023'"},
       {.dependencies = "nameless = { path = \"../nameless\" }\n",
        .expected = "lyra.toml:5:1: error: '[dependencies] nameless' names "
                    "a library whose declaration gives it no name"}}};

  for (const auto& refusal : kRefusals) {
    WriteFile(
        *tmp_or / "app" / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\n\n[dependencies]\n{}",
            refusal.dependencies));
    const auto checked = RunLyraFrom(lyra, *tmp_or / "app", "check");
    EXPECT_THAT(checked, ExitedWithCode(Ne(0)))
        << refusal.dependencies << ": accepted";
    EXPECT_NE(checked.stderr_text.find(refusal.expected), std::string::npos)
        << refusal.dependencies << ": " << checked.stderr_text;
  }
}

// A text can ask whether the tool reading it is Lyra, and gets the same answer
// wherever it stands in a build: in the library being built, in one that is
// depended on, or in a file named outright. The name is the tool's own, so an
// invocation can take it away and cannot give it another value.
TEST(LyraCommandLine, ATextCanTellItIsReadByLyra) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto asking = [](std::string_view module, std::string_view body) {
    return std::format(
        "module {0};\n"
        "{1}"
        "`ifdef __lyra__\n"
        "  initial $display(\"{0} is read by lyra %0d\", `__lyra__);\n"
        "`else\n"
        "  initial $display(\"{0} is read by another tool\");\n"
        "`endif\n"
        "endmodule\n",
        module, body);
  };
  WriteFile(
      *tmp_or / "part" / "lyra.toml",
      "[library]\nname = \"part\"\nfiles = [\"leaf.sv\"]\n");
  WriteFile(*tmp_or / "part" / "leaf.sv", asking("leaf", ""));
  WriteFile(
      *tmp_or / "app" / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "\n[dependencies]\npart = { path = \"../part\" }\n");
  WriteFile(*tmp_or / "app" / "top.sv", asking("Top", "  leaf l ();\n"));
  WriteFile(*tmp_or / "app" / "alone.sv", asking("Alone", ""));

  const auto declared =
      RunLyraFrom(lyra, *tmp_or / "app", "run --backend llvm");
  ASSERT_THAT(declared, ExitedWithCode(0)) << declared.stderr_text;
  for (const std::string_view line :
       {"Top is read by lyra 1", "leaf is read by lyra 1"}) {
    EXPECT_NE(declared.stdout_text.find(line), std::string::npos)
        << "no '" << line << "' in: " << declared.stdout_text;
  }

  const auto named = RunLyraFrom(
      lyra, *tmp_or / "app", "run --backend llvm --top Alone alone.sv");
  ASSERT_THAT(named, ExitedWithCode(0)) << named.stderr_text;
  EXPECT_NE(
      named.stdout_text.find("Alone is read by lyra 1"), std::string::npos)
      << named.stdout_text;

  const auto given =
      RunLyraFrom(lyra, *tmp_or / "app", "run --backend llvm -D __lyra__=0");
  ASSERT_THAT(given, ExitedWithCode(0)) << given.stderr_text;
  EXPECT_NE(given.stdout_text.find("leaf is read by lyra 1"), std::string::npos)
      << given.stdout_text;

  const auto taken =
      RunLyraFrom(lyra, *tmp_or / "app", "run --backend llvm -U __lyra__");
  ASSERT_THAT(taken, ExitedWithCode(0)) << taken.stderr_text;
  for (const std::string_view line :
       {"Top is read by another tool", "leaf is read by another tool"}) {
    EXPECT_NE(taken.stdout_text.find(line), std::string::npos)
        << "no '" << line << "' in: " << taken.stdout_text;
  }
}

// Text the front end refuses is an error when nothing asks otherwise, whichever
// simulators take it. A caller who knows the design was written against a more
// tolerant tool asks for that reading by name, and the same text then runs with
// a warning.
//
// A module defined twice in one library is among the tolerated forms, and
// there the standard itself says what happens: the last one met is the one the
// library holds, with a warning (LRM 33.3.1).
//
// What the tolerance does not reach is text the front end builds nothing to
// carry out for. Tolerating a text and being able to simulate it are separate,
// so that is refused at its place in Lyra's own words, beside what the front
// end said of it, rather than ending the compile as a defect of the compiler.
TEST(LyraCommandLine, TextTheFrontEndRefusesIsRefusedUnlessToleranceIsAsked) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "tolerated.sv",
      "interface Bus;\n"
      "  logic valid;\n"
      "  task automatic raise();\n"
      "    valid = 1;\n"
      "  endtask\n"
      "endinterface\n"
      "module Test;\n"
      "  function automatic int add(\n"
      "    input int a,\n"
      "    input int b,\n"
      "  );\n"
      "    return a + b;\n"
      "  endfunction\n"
      "  Bus b ();\n"
      "  logic source;\n"
      "  assign b.valid = source;\n"
      "  if (1) begin\n"
      "    logic [3:0] held = 4'd6;\n"
      "  end\n"
      "  initial begin\n"
      "    source = 1;\n"
      "    #1;\n"
      "    $display(\"sum %0d valid %b held %0d\", add(2, 3), b.valid,\n"
      "             genblk1.held);\n"
      "  end\n"
      "endmodule\n");
  const auto strict =
      RunLyraFrom(lyra, *tmp_or, "check --top Test tolerated.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the front end's default reading accepted it";
  EXPECT_NE(
      strict.stderr_text.find("error: misplaced trailing"), std::string::npos)
      << strict.stderr_text;

  const auto tolerated = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --compat all --top Test tolerated.sv");
  ASSERT_THAT(tolerated, ExitedWithCode(0)) << tolerated.stderr_text;
  EXPECT_NE(
      tolerated.stdout_text.find("sum 5 valid 1 held 6"), std::string::npos)
      << tolerated.stdout_text;

  WriteFile(
      *tmp_or / "twice.sv",
      "module Leaf;\n"
      "  initial $display(\"the first definition\");\n"
      "endmodule\n"
      "module Leaf;\n"
      "  initial $display(\"the last definition\");\n"
      "endmodule\n"
      "module Test;\n"
      "  Leaf u ();\n"
      "endmodule\n");
  const auto twice = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --compat all --top Test twice.sv");
  ASSERT_THAT(twice, ExitedWithCode(0)) << twice.stderr_text;
  EXPECT_EQ(twice.stdout_text, "the last definition\n");
  EXPECT_NE(
      twice.stderr_text.find("warning: duplicate definition"),
      std::string::npos)
      << twice.stderr_text;

  // The second and third write the statement through a macro, where the text
  // has no place in any file. Each is shown as the front end shows its own
  // warning about the same text: at a macro's body where the macro was used
  // and with the macro named, at an argument where the argument was written.
  struct Meaningless {
    std::string_view name;
    std::string_view statement;
    int column;
    std::string_view history;
  };
  static constexpr std::array<Meaningless, 3> kMeaningless = {
      {{.name = "written",
        .statement = "$no_such_task(x);",
        .column = 5,
        .history = ""},
       {.name = "expanded",
        .statement = "`CALL",
        .column = 5,
        .history = "note: expanded from macro 'CALL'"},
       {.name = "argument",
        .statement = "`APPLY($no_such_task)",
        .column = 12,
        .history = ""}}};
  for (const auto& meaningless : kMeaningless) {
    const std::string source = std::format("{}.sv", meaningless.name);
    WriteFile(
        *tmp_or / source, std::format(
                              "`define CALL $no_such_task(x);\n"
                              "`define APPLY(t) t(x);\n"
                              "module Test;\n"
                              "  int x;\n"
                              "  initial begin\n"
                              "    {}\n"
                              "  end\n"
                              "endmodule\n",
                              meaningless.statement));
    const auto refused = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend llvm --compat all --top Test {}", source));
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << source << ": " << refused.stdout_text;
    EXPECT_EQ(refused.stderr_text.find("internal error"), std::string::npos)
        << source << ": " << refused.stderr_text;
    const std::string place =
        std::format("{}:6:{}: ", source, meaningless.column);
    const std::size_t refusal = refused.stderr_text.find(
        place + "error: this expression has no behaviour to simulate");
    ASSERT_NE(refusal, std::string::npos)
        << source << ": " << refused.stderr_text;
    EXPECT_NE(
        refused.stderr_text.find(meaningless.history, refusal),
        std::string::npos)
        << source << ": the refusal does not say how the text came to be "
        << "there: " << refused.stderr_text;
    EXPECT_NE(
        refused.stderr_text.find(
            place + "warning: unknown system name '$no_such_task'"),
        std::string::npos)
        << source
        << ": the front end's account of the same text was not printed: "
        << refused.stderr_text;
  }
}

// A text the standard forbids and the front end accepts runs the way the front
// end analyzed it, with whatever warning it gives. `$fatal` with its message
// first is one (LRM 20.10): the front end takes the first argument as the
// finish number and the message from the second on, so the string is not
// printed. What it leaves open is what a level other than 0, 1 or 2 does, and
// Lyra takes level 1, what is printed when no level is given (LRM 20.2). Case
// equality on reals (LRM Table 11-1) and a format string ending in `%` (LRM
// 21.2.1.2) are others: the front end evaluates the first as a comparison of
// values, and the second runs with a `%` printed. The finish number is the
// first argument of a `$fatal`, so it is evaluated before the message's
// arguments. A variable of a static procedural block written with an
// initializer and no `static` is another (LRM 6.21): it is static, initialized
// once, as the front end takes it. What tells its author is the front end's
// warning, so `run` says it as `build` does, before the program's own output;
// a caller who wants the refusal asks for it by name.
TEST(LyraRun, ATextTheFrontEndAcceptsRunsAsItAnalyzedIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "implicit_static.sv",
      "module Test;\n"
      "  bit clk;\n"
      "  initial repeat (6) #1 clk = ~clk;\n"
      "  always @(posedge clk) begin\n"
      "    int count = 0;\n"
      "    count++;\n"
      "    $display(\"count %0d\", count);\n"
      "  end\n"
      "endmodule\n");
  const auto warned = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --top Test implicit_static.sv");
  ASSERT_THAT(warned, ExitedWithCode(0)) << warned.stderr_text;
  EXPECT_EQ(warned.stdout_text, "count 1\ncount 2\ncount 3\n")
      << "the variable was not initialized once";
  EXPECT_NE(
      warned.stderr_text.find(
          "implicit_static.sv:5:9: warning: initializing a static variable in "
          "a procedural context requires an explicit 'static' keyword"),
      std::string::npos)
      << "the run did not print the front end's warning: "
      << warned.stderr_text;
  const auto strict = RunLyraFrom(
      lyra, *tmp_or,
      "check -Werror=explicit-static --top Test implicit_static.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0))) << strict.stderr_text;

  WriteFile(
      *tmp_or / "message_first.sv",
      "module Test;\n"
      "  int n = 7;\n"
      "  initial begin\n"
      "    #3;\n"
      "    $fatal(\"Randomize %0d failed\", n);\n"
      "  end\n"
      "endmodule\n");
  // The run says first what the front end said of the source, which quotes the
  // call; what the program printed is what follows it.
  const auto fatal = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --top Test message_first.sv");
  EXPECT_THAT(fatal, ExitedWithCode(Ne(0))) << fatal.stderr_text;
  const std::size_t report =
      fatal.stderr_text.find("fatal:           7\nnote: in 'Test' at time 3ns");
  ASSERT_NE(report, std::string::npos) << fatal.stderr_text;
  EXPECT_NE(
      fatal.stderr_text.rfind(
          "warning: finish argument must have value of 0, 1, or 2", report),
      std::string::npos)
      << "the run did not print the front end's warning: " << fatal.stderr_text;
  EXPECT_EQ(fatal.stderr_text.find("Randomize", report), std::string::npos)
      << "the text in the level's place was printed: " << fatal.stderr_text;
  EXPECT_NE(
      fatal.stderr_text.find("note: '$finish' at time 3ns"), std::string::npos)
      << "the run did not end at level 1: " << fatal.stderr_text;

  WriteFile(
      *tmp_or / "level_out_of_range.sv",
      "module Test;\n"
      "  initial begin\n"
      "    #4;\n"
      "    $finish(5);\n"
      "  end\n"
      "endmodule\n");
  const auto finished = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --top Test level_out_of_range.sv");
  ASSERT_THAT(finished, ExitedWithCode(0)) << finished.stderr_text;
  EXPECT_NE(
      finished.stderr_text.find("warning: finish argument must have value"),
      std::string::npos)
      << finished.stderr_text;
  EXPECT_NE(
      finished.stderr_text.find("note: '$finish' at time 4ns"),
      std::string::npos)
      << "the run did not end at level 1: " << finished.stderr_text;

  WriteFile(
      *tmp_or / "level_evaluated_first.sv",
      "module Test;\n"
      "  function int level();\n"
      "    $display(\"level\");\n"
      "    return 1;\n"
      "  endfunction\n"
      "  function int count();\n"
      "    $display(\"count\");\n"
      "    return 2;\n"
      "  endfunction\n"
      "  initial $fatal(level(), \"failed %0d\", count());\n"
      "endmodule\n");
  const auto ordered = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --top Test level_evaluated_first.sv");
  EXPECT_THAT(ordered, ExitedWithCode(Ne(0))) << ordered.stderr_text;
  EXPECT_NE(ordered.stdout_text.find("level\ncount\n"), std::string::npos)
      << "the finish number was not evaluated first: " << ordered.stdout_text;

  WriteFile(
      *tmp_or / "read_as_analyzed.sv",
      "module Test;\n"
      "  real a = 1.5, b = 1.5, c = 2.5, zero = 0.0;\n"
      "  initial begin\n"
      "    $display(\"same %0d %0d\", a === b, a !== b);\n"
      "    $display(\"apart %0d %0d\", a === c, a !== c);\n"
      "    $display(\"signed zeros %0d\", zero === -zero);\n"
      "    $display(\"tail %\");\n"
      "    $display(\"[%0t]\", $time);\n"
      "  end\n"
      "endmodule\n");
  const auto analyzed = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --top Test read_as_analyzed.sv");
  ASSERT_THAT(analyzed, ExitedWithCode(0)) << analyzed.stderr_text;
  EXPECT_NE(analyzed.stdout_text.find("same 1 0\n"), std::string::npos)
      << analyzed.stdout_text;
  EXPECT_NE(analyzed.stdout_text.find("apart 0 1\n"), std::string::npos)
      << analyzed.stdout_text;
  EXPECT_NE(analyzed.stdout_text.find("signed zeros 1\n"), std::string::npos)
      << analyzed.stdout_text;
  EXPECT_NE(analyzed.stdout_text.find("tail %\n"), std::string::npos)
      << analyzed.stdout_text;
  EXPECT_NE(analyzed.stdout_text.find("[0]\n"), std::string::npos)
      << analyzed.stdout_text;
}

// An application compiled for no compatibility mode is read in the one the
// run names as its default (LRM 36.12.2.2), and in the latest where it names
// none: a one-dimensional array of `reg` is a memory under 1364-1995 (LRM
// 36.12.1 Table 36-10) and an array variable under 1800-2012 and later.
TEST(LyraRun, TheRunNamesTheDefaultCompatibilityMode) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "memory.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function string type_of_mem();\n"
      "  reg [7:0] mem[0:3];\n"
      "  initial $display(\"type %s\", type_of_mem());\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <vpi_user.h>\n"
      "const char* type_of_mem(void) {\n"
      "  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)\"Test.mem\", NULL);\n"
      "  return h == NULL ? \"none\" : vpi_get_str(vpiType, h);\n"
      "}\n");

  const auto run = [&](std::string_view after) {
    return RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend llvm --dpi-link foreign.c --top Test memory.sv{}",
            after));
  };
  const auto latest = run("");
  ASSERT_THAT(latest, ExitedWithCode(0)) << latest.stderr_text;
  EXPECT_NE(latest.stdout_text.find("type vpiArrayVar"), std::string::npos)
      << latest.stdout_text;
  const auto old = run(" -- +lyra+vpi+compatibility=1364v1995");
  ASSERT_THAT(old, ExitedWithCode(0)) << old.stderr_text;
  EXPECT_NE(old.stdout_text.find("type vpiMemory"), std::string::npos)
      << old.stdout_text;
}

// A port with a `uwire` net on either side is warned of where the nets on its
// two sides are not merged into one (LRM 23.3.3.6): where they are of
// different net types, and where the connection or the port holds a variable
// beside the net; not where both are `uwire` nets of one width. It is told
// where the source writes the connection: at the expression, or where it writes
// none, at the port's name or the `.*` standing for it
// (LRM 23.3.2.3, 23.3.2.4). A warning is told whatever the lowering that found
// it goes on to meet.
TEST(LyraRun, AUwirePortWhoseNetsAreNotMergedIsWarnedOf) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const std::string uwire_out =
      "module UwireOut (output uwire o);\n"
      "  assign o = 1'b1;\n"
      "endmodule\n";
  WriteFile(
      *tmp_or / "uwire_ports.sv",
      uwire_out +
          "module WireOut (output wire p);\n"
          "  assign p = 1'b1;\n"
          "endmodule\n"
          "module PairOut (output wire [1:0] q);\n"
          "  assign q = 2'b11;\n"
          "endmodule\n"
          "module Test;\n"
          "  wire apart, o;\n"
          "  uwire together, to_uwire, beside_variable;\n"
          "  logic variable; wire [1:0] pair = 2'b10;\n"
          "  UwireOut a (.o(apart));\n"
          "  UwireOut b (.o(together));\n"
          "  WireOut c (.p(to_uwire));\n"
          "  PairOut d (.q({beside_variable, variable}));\n"
          "  UwireOut e (.o);\n"
          "  UwireOut f (.*);\n"
          "  JoinedIn g (.j(pair));\n"
          "  initial #1 $display(\"%b %b %b %b\", apart, together, to_uwire,\n"
          "                      beside_variable);\n"
          "endmodule\n"
          "module JoinedIn (input .j({v, u}));\n"
          "  logic v;\n"
          "  uwire u;\n"
          "endmodule\n");
  const auto run = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --top Test uwire_ports.sv");
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  EXPECT_EQ(run.stdout_text, "1 1 1 1\n");
  const auto warned = [](std::string_view at, std::string_view port) {
    return std::format(
        "{}: warning: port '{}' connects a 'uwire' net to a net it is not "
        "merged with",
        at, port);
  };
  EXPECT_EQ(
      CountOccurrences(run.stderr_text, warned("uwire_ports.sv:14:18", "o")),
      1U)
      << run.stderr_text;
  EXPECT_EQ(CountOccurrences(run.stderr_text, "uwire_ports.sv:15:"), 0U)
      << run.stderr_text;
  EXPECT_EQ(
      CountOccurrences(run.stderr_text, warned("uwire_ports.sv:16:17", "p")),
      1U)
      << run.stderr_text;
  EXPECT_EQ(
      CountOccurrences(run.stderr_text, warned("uwire_ports.sv:17:17", "q")),
      1U)
      << run.stderr_text;
  EXPECT_EQ(
      CountOccurrences(run.stderr_text, warned("uwire_ports.sv:18:16", "o")),
      1U)
      << run.stderr_text;
  EXPECT_EQ(
      CountOccurrences(run.stderr_text, warned("uwire_ports.sv:19:15", "o")),
      1U)
      << run.stderr_text;
  EXPECT_EQ(
      CountOccurrences(run.stderr_text, warned("uwire_ports.sv:20:18", "j")),
      1U)
      << run.stderr_text;

  WriteFile(
      *tmp_or / "then_refused.sv", uwire_out +
                                       "`unconnected_drive pull1\n"
                                       "module Pulled (input real r);\n"
                                       "endmodule\n"
                                       "`nounconnected_drive\n"
                                       "module Test;\n"
                                       "  wire apart;\n"
                                       "  UwireOut a (.o(apart));\n"
                                       "  Pulled p ();\n"
                                       "endmodule\n");
  const auto refused = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --top Test then_refused.sv");
  EXPECT_THAT(refused, ExitedWithCode(1)) << refused.stderr_text;
  EXPECT_EQ(
      CountOccurrences(
          refused.stderr_text, warned("then_refused.sv:10:18", "o")),
      1U)
      << refused.stderr_text;
  EXPECT_EQ(
      CountOccurrences(
          refused.stderr_text,
          "error: unconnected input 'r' of type 'real' cannot be pulled"),
      1U)
      << refused.stderr_text;
}

// How a build tells its user of one warning, by the word its line opens with.
enum class ToldAs : std::uint8_t { kNothing, kWarning, kError };

// One warning a design gives cause for: the name its level is set by, the
// file `text` is written to, and the place in it the warning stands at.
struct CausedWarning {
  std::string_view name;
  std::string_view file;
  std::string_view text;
  std::string_view place;
};

// A warning the front end finds as it reads the text, and one found only as
// the design is lowered.
constexpr CausedWarning kFoundReading = {
    .name = "empty-body",
    .file = "reading.sv",
    .text =
        "module Test;\n"
        "  initial while (0);\n"
        "endmodule\n",
    .place = "2:20"};
constexpr CausedWarning kFoundLowering = {
    .name = "uwire-port-not-merged",
    .file = "lowering.sv",
    .text =
        "module Leaf(input uwire a); initial $display(a);\n"
        "endmodule\n"
        "module Test;\n"
        "  wire w = 1'b1;\n"
        "  Leaf leaf(w);\n"
        "endmodule\n",
    .place = "5:13"};
constexpr std::array kCausedWarnings = {kFoundReading, kFoundLowering};

// Builds in `dir` twice into one cache, the second build hitting what the
// first stored where the first succeeded, holds the two to one account, and
// answers with it.
auto BuildTwice(const std::filesystem::path& dir, std::string_view args)
    -> conformance::framework::ProcessOutcome {
  const std::string command = std::format(
      "build --backend llvm --progress none --no-color --cache-dir store -o "
      "built --stats-file stats.json {}",
      args);
  auto first = RunLyraFrom(ResolveLyra(), dir, command);
  const auto again = RunLyraFrom(ResolveLyra(), dir, command);
  EXPECT_EQ(first.stderr_text, again.stderr_text) << args;
  const nlohmann::json cache = DesignCacheOf(dir / "stats.json");
  const bool built = first.stdout_text.contains("built: ");
  EXPECT_EQ(cache.value("hit", false), built) << args << ": " << cache.dump();
  return first;
}

// Holds `built`, a build of a design giving cause for `warning` alone, to
// having told of it as `told`.
void ExpectTold(
    const conformance::framework::ProcessOutcome& built,
    const CausedWarning& warning, ToldAs told, std::string_view under) {
  const std::string place = std::format("{}:{}: ", warning.file, warning.place);
  const std::string option = std::format("[-W{}]", warning.name);
  const std::string context =
      std::format("{} under '{}': {}", warning.name, under, built.stderr_text);
  switch (told) {
    case ToldAs::kNothing:
      EXPECT_THAT(built, ExitedWithCode(0)) << context;
      EXPECT_THAT(built.stderr_text, Not(HasSubstr(place))) << context;
      EXPECT_THAT(built.stderr_text, Not(HasSubstr("generated."))) << context;
      return;
    case ToldAs::kWarning:
      EXPECT_THAT(built, ExitedWithCode(0)) << context;
      EXPECT_THAT(built.stderr_text, HasSubstr(place + "warning: ")) << context;
      EXPECT_THAT(built.stderr_text, HasSubstr(option)) << context;
      EXPECT_THAT(built.stderr_text, HasSubstr("1 warning generated.\n"))
          << context;
      return;
    case ToldAs::kError:
      EXPECT_THAT(built, ExitedWithCode(1)) << context;
      EXPECT_THAT(built.stderr_text, HasSubstr(place + "error: ")) << context;
      EXPECT_THAT(built.stderr_text, HasSubstr(option)) << context;
      EXPECT_THAT(built.stderr_text, HasSubstr("1 error generated.\n"))
          << context;
      return;
  }
}

// Every warning has a name, and the name or a group setting is what turns it
// off, back on, or into an error, whichever part of the tool finds it; an
// option naming it narrowly stands over a broader one. One made an error
// stops the build.
TEST(LyraWarnings, AnOptionLevelsAWarningWhicheverPartFindsIt) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  // `NAME` stands for the warning's name and `FILE` for the file it is in.
  struct Level {
    std::string_view options;
    ToldAs told;
  };
  constexpr std::array<Level, 10> kLevels = {
      {{.options = "", .told = ToldAs::kWarning},
       {.options = "-Wnone", .told = ToldAs::kNothing},
       {.options = "-Wnone -WNAME", .told = ToldAs::kWarning},
       {.options = "-Weverything", .told = ToldAs::kWarning},
       {.options = "-Wno-NAME", .told = ToldAs::kNothing},
       {.options = "-Werror", .told = ToldAs::kError},
       {.options = "-Werror=NAME", .told = ToldAs::kError},
       {.options = "-Werror -Wno-error=NAME", .told = ToldAs::kWarning},
       {.options = "-Werror -Wno-NAME", .told = ToldAs::kNothing},
       {.options = "--suppress-warnings=.../FILE", .told = ToldAs::kNothing}}};
  for (const CausedWarning& warning : kCausedWarnings) {
    WriteFile(*tmp_or / warning.file, warning.text);
    for (const Level& level : kLevels) {
      std::string options(level.options);
      for (const auto& [word, meant] :
           {std::pair{std::string_view("NAME"), warning.name},
            std::pair{std::string_view("FILE"), warning.file}}) {
        if (const auto at = options.find(word); at != std::string::npos) {
          options.replace(at, word.size(), meant);
        }
      }
      ExpectTold(
          BuildTwice(
              *tmp_or, std::format("--top Test {} {}", options, warning.file)),
          warning, level.told, options);
    }

    const std::string misspelled = std::format("-Wno-{}s", warning.name);
    const auto unknown = BuildTwice(
        *tmp_or, std::format("--top Test {} {}", misspelled, warning.file));
    EXPECT_THAT(unknown, ExitedWithCode(0)) << unknown.stderr_text;
    EXPECT_EQ(
        CountOccurrences(
            unknown.stderr_text,
            std::format("unknown warning option '{}'", misspelled)),
        1U)
        << unknown.stderr_text;
    EXPECT_THAT(unknown.stderr_text, HasSubstr("2 warnings generated.\n"));
  }
}

// A text sets a warning's level from the line of a pragma on, a listing for
// the units it lists, and a declaration for the build, each by the name the
// command line uses, whichever part of the tool finds the warning.
TEST(LyraWarnings, ATextAListingAndADeclarationLevelAWarningByItsName) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  for (const CausedWarning& warning : kCausedWarnings) {
    const auto dir = *tmp_or / warning.name;
    WriteFile(dir / warning.file, warning.text);

    for (const auto& [action, told] :
         {std::pair{"ignore", ToldAs::kNothing},
          std::pair{"error", ToldAs::kError}}) {
      // On the first line, so every place in the text stays where it was.
      WriteFile(
          dir / "pragma" / warning.file,
          std::format(
              "`pragma diagnostic {}=\"-W{}\"\n`line 1 \"{}\" 0\n{}", action,
              warning.name, warning.file, warning.text));
      ExpectTold(
          BuildTwice(dir, std::format("--top Test pragma/{}", warning.file)),
          warning, told, action);
    }

    for (const auto& [option, told] :
         {std::pair{"no-", ToldAs::kNothing},
          std::pair{"error=", ToldAs::kError}}) {
      WriteFile(
          dir / "unit.f",
          std::format("-W{}{}\n{}\n", option, warning.name, warning.file));
      ExpectTold(
          BuildTwice(dir, "--top Test -C unit.f"), warning, told,
          std::format("a listing's {}", option));
    }

    const auto project = dir / "project";
    WriteFile(project / warning.file, warning.text);
    for (const auto& [level, options, told] :
         {std::tuple{"ignore", std::string(), ToldAs::kNothing},
          std::tuple{"warn", std::string("-Werror"), ToldAs::kWarning},
          std::tuple{"error", std::string(), ToldAs::kError},
          std::tuple{
              "error", std::format("-Wno-error={}", warning.name),
              ToldAs::kWarning}}) {
      WriteFile(
          project / "lyra.toml",
          std::format(
              "[library]\nname = \"warned\"\nfiles = [\"{}\"]\n"
              "\n[design]\ntop = [\"Test\"]\n"
              "\n[compile.warnings]\n{} = \"{}\"\n",
              warning.file, warning.name, level));
      ExpectTold(
          BuildTwice(project, options), warning, told,
          std::format("declared '{}' {}", level, options));
    }
  }
}

// A dependency stating a warning's level is read as it states only under a
// build giving that warning the same level, a warning found as the design is
// lowered included.
TEST(LyraWarnings, ADependencysLevelIsHeldAgainstTheBuilds) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  constexpr std::string_view kStated =
      "\n[compile.warnings]\nuwire-port-not-merged = \"error\"\n";
  WriteFile(
      *tmp_or / "dep" / "lyra.toml",
      std::format("[library]\nname = \"dep\"\nfiles = []\n{}", kStated));
  WriteFile(*tmp_or / "app" / "top.sv", "module Top;\nendmodule\n");
  const auto check_under = [&](std::string_view root) {
    WriteFile(
        *tmp_or / "app" / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
            "\n[dependencies]\ndep = {{ path = \"../dep\" }}\n{}",
            root));
    return RunLyraFrom(ResolveLyra(), *tmp_or / "app", "check");
  };
  const auto alike = check_under(kStated);
  EXPECT_THAT(alike, ExitedWithCode(0)) << alike.stderr_text;
  const auto unlike = check_under("");
  EXPECT_THAT(unlike, ExitedWithCode(1)) << unlike.stderr_text;
  EXPECT_THAT(
      unlike.stderr_text,
      HasSubstr(
          "'[compile.warnings] uwire-port-not-merged' is 'error' for library "
          "'dep', which reads diagnostic 'uwire-port-not-merged' as 'Error', "
          "and the build reads it as 'Warning'"));
}

// A waiver file hides the warnings its rules match -- by file, by the
// warning's name, by the text of the line -- whichever part of the tool finds
// them, and nothing else; it is an input of the build, so a build after an
// edit to it reads the design again.
TEST(LyraWarnings, AWaiverHidesWhatItsRulesMatch) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  for (const CausedWarning& warning : kCausedWarnings) {
    WriteFile(*tmp_or / warning.file, warning.text);
    const std::string args =
        std::format("--top Test --waiver-file waivers.toml {}", warning.file);
    const std::string by_file =
        std::format("[[waivers]]\nfile = \"**/{}\"\n", warning.file);
    const std::string by_name =
        std::format("{}diagnostic = \"{}\"\n", by_file, warning.name);
    for (const auto& [rules, told] :
         {std::pair{by_file, ToldAs::kNothing},
          std::pair{
              by_file + "diagnostic = \"unused-variable\"\n", ToldAs::kWarning},
          std::pair{by_name, ToldAs::kNothing},
          std::pair{by_name + "regex = 'no such text'\n", ToldAs::kWarning},
          std::pair{by_name + "regex = 'while|leaf'\n", ToldAs::kNothing},
          std::pair{
              std::string("[[waivers]]\nfile = \"**/other.sv\"\n"),
              ToldAs::kWarning}}) {
      WriteFile(*tmp_or / "waivers.toml", rules);
      ExpectTold(BuildTwice(*tmp_or, args), warning, told, rules);
    }
  }

  // One lowering serves every instance of a module, so a warning it finds is
  // about the text and lies in no one instance.
  WriteFile(
      *tmp_or / "waivers.toml",
      "[[waivers]]\nhier = \"**\"\ndiagnostic = \"uwire-port-not-merged\"\n");
  ExpectTold(
      BuildTwice(*tmp_or, "--top Test --waiver-file waivers.toml lowering.sv"),
      kFoundLowering, ToldAs::kWarning, "a rule on the hierarchy");

  // What no option could turn off, no waiver hides, since the design it is
  // about cannot be built.
  WriteFile(
      *tmp_or / "wrong.sv",
      "module Test;\n  initial nothing = 1;\nendmodule\n");
  WriteFile(*tmp_or / "waivers.toml", "[[waivers]]\nfile = \"**/wrong.sv\"\n");
  const auto wrong =
      BuildTwice(*tmp_or, "--top Test --waiver-file waivers.toml wrong.sv");
  EXPECT_THAT(wrong, ExitedWithCode(1)) << wrong.stderr_text;
  EXPECT_THAT(
      wrong.stderr_text,
      HasSubstr("wrong.sv:2:11: error: use of undeclared identifier"));
  EXPECT_THAT(wrong.stderr_text, HasSubstr("1 error generated.\n"));

  // A file that is not one of rules stops the build and says why.
  WriteFile(*tmp_or / "waivers.toml", "[[waivers]]\nfiel = \"**\"\n");
  const auto malformed =
      BuildTwice(*tmp_or, "--top Test --waiver-file waivers.toml lowering.sv");
  EXPECT_THAT(malformed, ExitedWithCode(1)) << malformed.stderr_text;
  EXPECT_THAT(malformed.stderr_text, HasSubstr("waivers.toml:"));
}

// A build asked which waivers matched nothing says so once the whole design
// has been looked at, so one matching a warning found late is not among them.
TEST(LyraWarnings, TheWaiversThatMatchedNothingAreListedWhenAsked) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(*tmp_or / kFoundLowering.file, kFoundLowering.text);
  WriteFile(
      *tmp_or / "waivers.toml",
      "[[waivers]]\nfile = \"**/lowering.sv\"\n"
      "\n[[waivers]]\nfile = \"**/other.sv\"\n");
  const std::string args = "--top Test --waiver-file waivers.toml lowering.sv";
  const auto quiet = BuildTwice(*tmp_or, args);
  EXPECT_THAT(quiet, ExitedWithCode(0)) << quiet.stderr_text;
  EXPECT_EQ(quiet.stderr_text, "");
  const auto listed = BuildTwice(*tmp_or, args + " --print-unused-waivers");
  EXPECT_THAT(listed, ExitedWithCode(0)) << listed.stderr_text;
  EXPECT_THAT(listed.stderr_text, HasSubstr("1 unused waiver"));
  EXPECT_THAT(listed.stderr_text, HasSubstr("**/other.sv"));
  EXPECT_THAT(listed.stderr_text, Not(HasSubstr("**/lowering.sv")));

  // A run that stopped at an error never came to all a waiver may match, so
  // it lists none, whichever part of the tool stopped it.
  WriteFile(
      *tmp_or / "lowering_error.sv",
      "module Test;\n"
      "  initial randsequence(main) main : { ; }; endsequence\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "reading_error.sv",
      "module Test;\n  initial nothing = 1;\nendmodule\n");
  for (const std::string_view command :
       {"dump hir", "build", "emit cpp -o e"}) {
    for (const std::string_view file :
         {"lowering_error.sv", "reading_error.sv"}) {
      const auto stopped = RunLyraFrom(
          ResolveLyra(), *tmp_or,
          std::format(
              "{} --progress none --waiver-file waivers.toml "
              "--print-unused-waivers --top Test {}",
              command, file));
      EXPECT_THAT(stopped, ExitedWithCode(1)) << stopped.stderr_text;
      EXPECT_THAT(stopped.stderr_text, HasSubstr("1 error generated.\n"))
          << command << " " << file;
      EXPECT_THAT(stopped.stderr_text, Not(HasSubstr("unused waiver")))
          << command << " " << file;
    }
  }
}

// A published release is told of nothing its user could not change, a warning
// found as the design is lowered included, nor is the body of a macro it
// defines, wherever the user expands it. A path the user names is treated the
// same.
TEST(LyraWarnings, AWarningInTextItsUserCannotChangeIsNotTold) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  constexpr std::string_view kMacro =
      "`define NAME_A_WIRE(name) wire named; Leaf name(named);\n";
  const auto store = *tmp_or / "store";
  const auto tree = store / "noisy" / "1.0" / "1";
  WriteFile(
      tree / "lyra.toml",
      "[library]\nname = \"noisy\"\nfiles = [\"n.sv\"]\n"
      "export_incdir = [\"inc\"]\n");
  WriteFile(
      tree / "n.sv",
      "module Leaf(input uwire a);\nendmodule\n"
      "module Noisy;\n  wire w = 1'b1;\n  Leaf leaf(w);\nendmodule\n");
  WriteFile(tree / "inc" / "noisy.svh", kMacro);
  const auto version = lyra::ports::ParsePortVersion("1");
  ASSERT_TRUE(version.has_value());
  const auto failed = lyra::test::PreparePort(
      store, {.name = "noisy", .version = "1.0", .port_version = *version});
  ASSERT_FALSE(failed.has_value()) << *failed;
  const auto app = *tmp_or / "app";
  WriteFile(
      app / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "\n[dependencies]\nnoisy = { version = \"1.0\" }\n");
  WriteFile(
      app / "top.sv",
      "`include \"noisy.svh\"\n"
      "module Top;\n  Noisy n();\n  `NAME_A_WIRE(expanded)\nendmodule\n");
  const std::string ports =
      std::format("--ports '{}' -Weverything -Werror", store.string());
  const auto silent = BuildTwice(app, ports);
  EXPECT_THAT(silent, ExitedWithCode(0)) << silent.stderr_text;
  EXPECT_EQ(silent.stderr_text, "");

  const auto own = *tmp_or / "own";
  WriteFile(own / "macros.svh", kMacro);
  WriteFile(
      own / "top.sv",
      "`include \"macros.svh\"\n"
      "module Leaf(input uwire a);\nendmodule\n"
      "module Top;\n  `NAME_A_WIRE(expanded)\nendmodule\n");
  const auto told = BuildTwice(own, "--top Top top.sv");
  EXPECT_THAT(told, ExitedWithCode(0)) << told.stderr_text;
  EXPECT_THAT(told.stderr_text, HasSubstr("1 warning generated.\n"));
  const auto hidden = BuildTwice(
      own, "--top Top --suppress-macro-warnings=.../macros.svh top.sv");
  EXPECT_THAT(hidden, ExitedWithCode(0)) << hidden.stderr_text;
  EXPECT_EQ(hidden.stderr_text, "");
}

// A path the command line or a declaration names that is no directory is
// warned of under the front end's name for it, which levels it as it does any
// other, and a build hitting an earlier one's says it again.
TEST(LyraWarnings, AnIncludeDirectoryThatIsNoneIsLevelledToo) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  constexpr std::string_view kText = "module Test;\nendmodule\n";
  WriteFile(*tmp_or / "line" / "t.sv", kText);
  WriteFile(*tmp_or / "declared" / "t.sv", kText);
  WriteFile(
      *tmp_or / "declared" / "lyra.toml",
      "[library]\nname = \"declared\"\nfiles = [\"t.sv\"]\n"
      "incdir = [\"absent\"]\n");
  for (const auto& [dir, args, said] :
       {std::tuple{"line", "-I absent t.sv", "warning: include directory"},
        std::tuple{
            "declared", "",
            "lyra.toml:4:11: warning: cannot read include directory"}}) {
    const auto told = BuildTwice(*tmp_or / dir, args);
    EXPECT_THAT(told, ExitedWithCode(0)) << told.stderr_text;
    EXPECT_EQ(CountOccurrences(told.stderr_text, said), 1U)
        << dir << ": " << told.stderr_text;
    EXPECT_THAT(told.stderr_text, HasSubstr("1 warning generated.\n")) << dir;
    const auto off =
        BuildTwice(*tmp_or / dir, std::format("-Wno-command-line {}", args));
    EXPECT_THAT(off, ExitedWithCode(0)) << off.stderr_text;
    EXPECT_EQ(off.stderr_text, "") << dir;
    const auto as_error =
        BuildTwice(*tmp_or / dir, std::format("-Werror {}", args));
    EXPECT_THAT(as_error, ExitedWithCode(1)) << as_error.stderr_text;
    EXPECT_THAT(as_error.stderr_text, HasSubstr("1 error generated.\n")) << dir;
  }
}

// Every command that reads a design closes with one count of all it told,
// whichever part of the tool found each, and `run` closes before the program
// says anything. `check` looks no further than whether the text is a design.
TEST(LyraWarnings, EveryCommandCountsAllItTold) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "both.sv",
      "module Leaf(input uwire a);\n"
      "endmodule\n"
      "module Test;\n"
      "  wire w = 1'b1;\n"
      "  Leaf leaf(w);\n"
      "  initial while (0);\n"
      "  initial $display(\"ran\");\n"
      "endmodule\n");
  constexpr std::string_view kReading = "both.sv:6:20: warning: ";
  constexpr std::string_view kLowering = "both.sv:5:13: warning: ";
  for (const std::string_view command :
       {"build --cache-dir store -o both", "run --cache-dir store", "dump hir",
        "emit cpp -o emitted"}) {
    for (const std::string_view attempt : {"first", "again"}) {
      const auto told = RunLyraFrom(
          ResolveLyra(), *tmp_or,
          std::format("{} --progress none --top Test both.sv", command));
      EXPECT_THAT(told, ExitedWithCode(0)) << command << told.stderr_text;
      EXPECT_EQ(CountOccurrences(told.stderr_text, kReading), 1U)
          << command << " " << attempt << ": " << told.stderr_text;
      EXPECT_EQ(CountOccurrences(told.stderr_text, kLowering), 1U)
          << command << " " << attempt << ": " << told.stderr_text;
      EXPECT_TRUE(told.stderr_text.ends_with("2 warnings generated.\n"))
          << command << " " << attempt << ": " << told.stderr_text;
    }
  }
  const auto checked =
      RunLyraFrom(ResolveLyra(), *tmp_or, "check --top Test both.sv");
  EXPECT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;
  EXPECT_THAT(checked.stderr_text, HasSubstr(kReading));
  EXPECT_THAT(checked.stderr_text, Not(HasSubstr(kLowering)));
  EXPECT_TRUE(checked.stderr_text.ends_with("1 warning generated.\n"))
      << checked.stderr_text;

  WriteFile(
      *tmp_or / "wrong.sv",
      "module Test;\n  initial nothing = 1;\n  initial while "
      "(0);\nendmodule\n");
  for (const std::string_view command :
       {"check", "build --cache-dir store", "dump hir"}) {
    const auto refused = RunLyraFrom(
        ResolveLyra(), *tmp_or,
        std::format("{} --progress none --top Test wrong.sv", command));
    EXPECT_THAT(refused, ExitedWithCode(1)) << refused.stderr_text;
    EXPECT_TRUE(
        refused.stderr_text.ends_with("1 warning and 1 error generated.\n"))
        << command << ": " << refused.stderr_text;
  }
}

// A warning made an error counts against the number of errors a build shows,
// and one that is hidden does not.
TEST(LyraWarnings, OnlyAnErrorThatIsToldCountsAgainstTheLimit) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "two.sv",
      "module Leaf(input uwire a);\n"
      "endmodule\n"
      "module Test;\n"
      "  wire w = 1'b1;\n"
      "  Leaf first(w);\n"
      "  Leaf second(w);\n"
      "endmodule\n");
  const std::string args =
      "--top Test --error-limit 1 -Werror=uwire-port-not-merged two.sv";
  const auto limited = BuildTwice(*tmp_or, args);
  EXPECT_THAT(limited, ExitedWithCode(1)) << limited.stderr_text;
  EXPECT_THAT(limited.stderr_text, HasSubstr("two.sv:5:14: error: "));
  EXPECT_THAT(limited.stderr_text, Not(HasSubstr("two.sv:6:")));
  EXPECT_THAT(limited.stderr_text, HasSubstr("error: too many errors"));
  EXPECT_THAT(limited.stderr_text, HasSubstr("1 error generated.\n"));

  WriteFile(
      *tmp_or / "waivers.toml",
      "[[waivers]]\nfile = \"**/two.sv\"\nregex = 'second'\n");
  const auto waived = BuildTwice(*tmp_or, "--waiver-file waivers.toml " + args);
  EXPECT_THAT(waived, ExitedWithCode(1)) << waived.stderr_text;
  EXPECT_THAT(waived.stderr_text, HasSubstr("two.sv:5:14: error: "));
  EXPECT_THAT(waived.stderr_text, Not(HasSubstr("too many errors")));
  EXPECT_THAT(waived.stderr_text, HasSubstr("1 error generated.\n"));
}

// The front end writes its record of what it told, in a form for programs, as
// it closes its own account, which Lyra closes in its place. So none would be
// written, and asking for one is refused.
TEST(LyraWarnings, ARecordOfDiagnosticsForProgramsIsRefused) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteTrivialSource(*tmp_or / "t.sv");
  for (const std::string_view where : {"told.json", "-"}) {
    const auto refused = RunLyraFrom(
        ResolveLyra(), *tmp_or,
        std::format("check --diag-json {} t.sv", where));
    EXPECT_THAT(refused, ExitedWithCode(1)) << where;
    EXPECT_THAT(
        refused.stderr_text,
        HasSubstr("error: '--diag-json' is not yet supported"))
        << where;
    EXPECT_FALSE(std::filesystem::exists(*tmp_or / "told.json"));
  }
}

// The lines of `text` that open a warning of an effect skipped with its
// assertion, without the name that ends each.
auto SkippedEffectsIn(std::string_view text) -> std::vector<std::string> {
  constexpr std::string_view kName = " [-Wassert-side-effect]";
  std::vector<std::string> told;
  for (const auto line : std::views::split(text, '\n')) {
    const std::string_view written(line);
    if (written.ends_with(kName)) {
      told.emplace_back(written.substr(0, written.size() - kName.size()));
    }
  }
  return told;
}

// A build that skips assertions evaluates no part of an immediate assertion's
// condition (LRM 16.3, 20.11), so it warns of each thing there that changes
// the design: an assignment, a call writing an argument or the object it is
// made on, and a call of the language's own that moves on a state the tool
// keeps. What only reads, what is never evaluated, and a function whose
// declaration shows no effect are not warned of, and what stands inside an
// effect already told of is part of it.
TEST(LyraWarnings, AnEffectSkippedWithItsAssertionIsToldWhereItStands) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  constexpr std::string_view kHead =
      "module Test;\n"
      "  typedef enum {A, B} letter_t;\n"
      "  class C;\n"
      "    rand int d;\n"
      "    function int bump(); d++; return d; endfunction\n"
      "    function int store(output int x); x = d; return 1; endfunction\n"
      "  endclass\n"
      "  function automatic int reads(int x); return x; endfunction\n"
      "  function automatic int gives(output int x); x = 1; return 1;\n"
      "  endfunction\n"
      "  function automatic int moves(inout int x); x++; return 1;\n"
      "  endfunction\n"
      "  function automatic int lends(ref int x); x++; return 1;\n"
      "  endfunction\n"
      "  function automatic int views(const ref int x); return x;\n"
      "  endfunction\n"
      "  int a, b, fd;\n"
      "  int q[$];\n"
      "  int m[string];\n"
      "  string s;\n"
      "  letter_t e;\n"
      "  C o = new;\n"
      "  semaphore keys = new(1);\n"
      "  mailbox #(int) box = new;\n"
      "  typedef int sized_t[];\n"
      "  function automatic sized_t makes(output int x);\n"
      "    sized_t made = new[3];\n"
      "    x = 1;\n"
      "    return made;\n"
      "  endfunction\n"
      "  function automatic int fills(output int x = b); x = 1; return 1;\n"
      "  endfunction\n"
      "  covergroup seen;\n"
      "    coverpoint a;\n"
      "  endgroup\n"
      "  seen cover_a = new;\n"
      "  initial begin\n";
  struct Effect {
    // Where in the condition it starts.
    std::string_view at;
    // The call's name, or nothing for an assignment.
    std::string_view call;
  };
  struct Condition {
    std::string_view text;
    std::vector<Effect> effects;
  };
  const std::vector<Condition> conditions = {
      {.text = "(a = 4)", .effects = {{.at = "a = 4", .call = ""}}},
      {.text = "(a += 4)", .effects = {{.at = "a += 4", .call = ""}}},
      {.text = "a++ > 0", .effects = {{.at = "a++", .call = ""}}},
      {.text = "0 < --a", .effects = {{.at = "--a", .call = ""}}},
      {.text = "o.randomize()",
       .effects = {{.at = "o.rand", .call = "randomize"}}},
      {.text = "o.randomize() with { d == reads(a); }",
       .effects = {{.at = "o.rand", .call = "randomize"}}},
      {.text = "o.randomize(d)",
       .effects = {{.at = "o.rand", .call = "randomize"}}},
      {.text = "o.randomize(null)", .effects = {}},
      {.text = "std::randomize(a, b)",
       .effects = {{.at = "std::", .call = "randomize"}}},
      {.text = "std::randomize() with { a == b; }", .effects = {}},
      {.text = "$cast(e, 1)", .effects = {{.at = "$cast", .call = "$cast"}}},
      {.text = "gives(a)", .effects = {{.at = "gives", .call = "gives"}}},
      {.text = "moves(a)", .effects = {{.at = "moves", .call = "moves"}}},
      {.text = "lends(a)", .effects = {{.at = "lends", .call = "lends"}}},
      {.text = "views(a)", .effects = {}},
      {.text = "reads(a)", .effects = {}},
      {.text = "o.bump()", .effects = {}},
      {.text = "o.store(a)", .effects = {{.at = "o.store", .call = "store"}}},
      {.text = "q.pop_front() == 1",
       .effects = {{.at = "q.pop", .call = "pop_front"}}},
      {.text = "q.size() == 0", .effects = {}},
      {.text = "m.exists(\"k\")", .effects = {}},
      {.text = "m.first(s)", .effects = {{.at = "m.first", .call = "first"}}},
      {.text = "$fgets(s, fd)",
       .effects = {{.at = "$fgets", .call = "$fgets"}}},
      {.text = "$sscanf(s, \"%d\", a) == 1",
       .effects = {{.at = "$sscanf", .call = "$sscanf"}}},
      {.text = "$value$plusargs(\"n=%d\", a)",
       .effects = {{.at = "$value", .call = "$value$plusargs"}}},
      {.text = "$test$plusargs(\"n\")", .effects = {}},
      {.text = "$fopen(\"f\") != 0",
       .effects = {{.at = "$fopen", .call = "$fopen"}}},
      {.text = "$fgetc(fd) != 0",
       .effects = {{.at = "$fgetc", .call = "$fgetc"}}},
      {.text = "$ungetc(1, fd) == 0",
       .effects = {{.at = "$ungetc", .call = "$ungetc"}}},
      {.text = "$fseek(fd, 0, 0) == 0",
       .effects = {{.at = "$fseek", .call = "$fseek"}}},
      {.text = "$rewind(fd) == 0",
       .effects = {{.at = "$rewind", .call = "$rewind"}}},
      {.text = "$ftell(fd) == 0", .effects = {}},
      {.text = "$feof(fd) == 0", .effects = {}},
      {.text = "$random != 0",
       .effects = {{.at = "$random", .call = "$random"}}},
      {.text = "$random(a) != 0",
       .effects = {{.at = "$random", .call = "$random"}}},
      {.text = "$urandom() != 0",
       .effects = {{.at = "$urandom", .call = "$urandom"}}},
      {.text = "$urandom_range(9, 1) != 0",
       .effects = {{.at = "$urandom", .call = "$urandom_range"}}},
      {.text = "$system(\"true\") == 0",
       .effects = {{.at = "$system", .call = "$system"}}},
      {.text = "$time >= 0", .effects = {}},
      {.text = "keys.try_get()",
       .effects = {{.at = "keys.", .call = "try_get"}}},
      {.text = "box.try_put(1)",
       .effects = {{.at = "box.", .call = "try_put"}}},
      {.text = "box.try_get(a) > 0",
       .effects = {{.at = "box.", .call = "try_get"}}},
      {.text = "box.num() == 0", .effects = {}},
      {.text = "a == 0 && q.pop_back() == 1 && gives(b)",
       .effects =
           {{.at = "q.pop", .call = "pop_back"},
            {.at = "gives", .call = "gives"}}},
      {.text = "reads(q.pop_front()) == 1",
       .effects = {{.at = "q.pop", .call = "pop_front"}}},
      {.text = "(a = q.pop_front()) == 1",
       .effects = {{.at = "a = q", .call = ""}}},
      {.text = "fills()", .effects = {{.at = "fills", .call = "fills"}}},
      {.text = "cover_a.get_inst_coverage() > 1", .effects = {}},
      {.text = "seen::get_coverage() > 1", .effects = {}},
      {.text = "cover_a.get_inst_coverage(a, b) > 1",
       .effects = {{.at = "cover_a", .call = "get_inst_coverage"}}},
      {.text = "$bits(q.pop_front()) == 32", .effects = {}},
      {.text = "$size(q) == 0", .effects = {}},
      {.text = "$size(makes(a)) == 3",
       .effects = {{.at = "makes", .call = "makes"}}},
      {.text = "q[0] == 0 && e.next() == B", .effects = {}},
  };

  std::string source(kHead);
  std::vector<std::string> expected;
  int line = static_cast<int>(std::ranges::count(kHead, '\n'));
  for (const Condition& condition : conditions) {
    constexpr std::string_view kBefore = "    assert (";
    source += std::format("{}{});\n", kBefore, condition.text);
    ++line;
    for (const Effect& effect : condition.effects) {
      expected.push_back(
          std::format(
              "effects.sv:{}:{}: warning: {} is skipped with its assertion",
              line, kBefore.size() + condition.text.find(effect.at) + 1,
              effect.call.empty()
                  ? std::string("this assignment")
                  : std::format("the call to '{}'", effect.call)));
    }
  }
  source += "  end\nendmodule\n";
  WriteFile(*tmp_or / "effects.sv", source);

  const auto dump = [&](std::string_view options) {
    return RunLyraFrom(
        ResolveLyra(), *tmp_or,
        std::format("dump hir {} --top Test effects.sv", options));
  };
  const auto skipped = dump("--assertions skip");
  EXPECT_THAT(skipped, ExitedWithCode(0)) << skipped.stderr_text;
  EXPECT_EQ(SkippedEffectsIn(skipped.stderr_text), expected)
      << skipped.stderr_text;
  EXPECT_EQ(
      CountOccurrences(
          skipped.stderr_text,
          "note: write it outside the assertion to keep it\n"),
      expected.size());
  const auto silenced = dump("--assertions skip -Wno-assert-side-effect");
  EXPECT_THAT(silenced, ExitedWithCode(0)) << silenced.stderr_text;
  EXPECT_THAT(silenced.stderr_text, Not(HasSubstr("skipped")));
  EXPECT_THAT(silenced.stderr_text, Not(HasSubstr("outside the assertion")));
  const auto checked = dump("--assertions check");
  EXPECT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;
  EXPECT_THAT(checked.stderr_text, Not(HasSubstr("skipped")));
}

// Every form of immediate assertion a build skips tells of what it skips,
// whatever body it stands in, once for its place however many times that text
// is lowered, on a build and on one the cache answers alike. An action block
// is what the user wrote to do about the answer, so it is not told of.
TEST(LyraWarnings, EverySkippedAssertionTellsOfItsEffectsOnce) {
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "forms.sv",
      "`define CHECKED(e) assert (e)\n"
      "class Boxed #(int N = 1);\n"
      "  int q[$];\n"
      "  function void take();\n"
      "    assert (q.pop_front() == N);\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  int q[$];\n"
      "  let popped = q.pop_front() == 6;\n"
      "  Boxed #(1) one = new;\n"
      "  Boxed #(2) two = new;\n"
      "  task drain();\n"
      "    assume (q.pop_front() == 1);\n"
      "  endtask\n"
      "  for (genvar i = 0; i < 3; ++i) begin : g\n"
      "    initial assert (q.pop_front() == i);\n"
      "  end\n"
      "  assert #0 ($urandom() != 1);\n"
      "  initial begin\n"
      "    cover (q.pop_front() == 2);\n"
      "    assert #0 (q.pop_front() == 3);\n"
      "    assert final (q.pop_front() == 4);\n"
      "    `CHECKED(q.pop_front() == 5);\n"
      "    assert (popped);\n"
      "    assert (q.size() == 0) q.push_back(1); else q.push_back(2);\n"
      "    one.take();\n"
      "    two.take();\n"
      "    drain();\n"
      "    $display(\"done\");\n"
      "  end\n"
      "endmodule\n");
  const auto built =
      BuildTwice(*tmp_or, "--assertions skip --top Test forms.sv");
  EXPECT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  auto told = SkippedEffectsIn(built.stderr_text);
  std::ranges::sort(told);
  std::vector<std::string> expected;
  for (const std::string_view place :
       {"5:13", "10:16", "14:13", "17:21", "21:12", "22:16", "23:19",
        "24:14"}) {
    expected.push_back(
        std::format(
            "forms.sv:{}: warning: the call to 'pop_front' is skipped with "
            "its assertion",
            place));
  }
  expected.emplace_back(
      "forms.sv:19:14: warning: the call to '$urandom' is skipped with its "
      "assertion");
  std::ranges::sort(expected);
  EXPECT_EQ(told, expected) << built.stderr_text;
  EXPECT_THAT(built.stderr_text, HasSubstr("9 warnings generated.\n"));

  const auto run = RunLyraFrom(
      ResolveLyra(), *tmp_or,
      "run --backend llvm --assertions skip -Werror=assert-side-effect --top "
      "Test forms.sv");
  EXPECT_THAT(run, ExitedWithCode(1)) << run.stderr_text;
  EXPECT_THAT(run.stderr_text, HasSubstr("9 errors generated.\n"));
  EXPECT_THAT(run.stdout_text, Not(HasSubstr("done")));
}

// A module lowered once for each of two parameter values finds whatever its
// text gives cause for twice, and each report is told once all the same, a
// warning and an error alike, and counted once.
TEST(LyraRun, AReportFoundTwiceInOneTextIsToldOnce) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "twice.sv",
      "module UwireOut (output uwire o);\n"
      "  assign o = 1'b1;\n"
      "endmodule\n"
      "module Warned #(parameter int P = 0);\n"
      "  wire apart;\n"
      "  UwireOut a (.o(apart));\n"
      "  initial $display(\"%0d\", P);\n"
      "endmodule\n"
      "module Refused #(parameter int P = 0);\n"
      "  initial begin\n"
      "    randsequence (main)\n"
      "      main : { $display(\"%0d\", P); };\n"
      "    endsequence\n"
      "  end\n"
      "endmodule\n"
      "module Test;\n"
      "  Warned #(.P(1)) warned_one ();\n"
      "  Warned #(.P(2)) warned_two ();\n"
      "  Refused #(.P(1)) refused_one ();\n"
      "  Refused #(.P(2)) refused_two ();\n"
      "endmodule\n");
  const auto built = RunLyraFrom(
      lyra, *tmp_or, "build --backend llvm -o twice --top Test twice.sv");
  EXPECT_THAT(built, ExitedWithCode(1)) << built.stderr_text;
  EXPECT_EQ(
      CountOccurrences(built.stderr_text, "twice.sv:6:18: warning: port 'o'"),
      1U)
      << built.stderr_text;
  EXPECT_EQ(
      CountOccurrences(
          built.stderr_text, "error: 'randsequence' is not yet supported"),
      1U)
      << built.stderr_text;
  EXPECT_EQ(
      CountOccurrences(built.stderr_text, "1 warning and 1 error generated.\n"),
      1U)
      << built.stderr_text;
}

// An interface port (LRM 23.3.3.4) and a `ref` port (LRM 23.3.3.2) may not be
// left unconnected, and a top's ports are connected to nothing, so a module
// declaring either is a design element and not a design. The front end refuses
// such a top. A tolerant reading lets analysis answer, since every name inside
// still resolves, but a design still cannot be built from it.
TEST(LyraTopSelection, RefusesATopWhosePortNeedsAnInstantiation) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Refusal {
    std::string_view name;
    std::string_view body;
    std::string_view refused_by_the_front_end;
    std::string_view refused_by_the_lowering;
  };
  static constexpr std::array<Refusal, 2> kRefusals = {
      {{.name = "iface.sv",
        .body = "interface Bus;\n"
                "  logic [7:0] data;\n"
                "endinterface\n"
                "module Dut(Bus b);\n"
                "  initial $display(\"%0d\", b.data);\n"
                "endmodule\n",
        .refused_by_the_front_end =
            "error: top-level module 'Dut' has unconnected interface port 'b'",
        .refused_by_the_lowering =
            "an interface port cannot be left unconnected"},
       {.name = "ref.sv",
        .body = "module Dut(ref int x);\n"
                "  initial x = 7;\n"
                "endmodule\n",
        .refused_by_the_front_end =
            "error: top-level module 'Dut' has unconnected 'ref' port 'x'",
        .refused_by_the_lowering = "a 'ref' port cannot be left unconnected"}}};

  for (const auto& refusal : kRefusals) {
    const auto source = *tmp_or / refusal.name;
    std::ofstream(source) << refusal.body;
    const auto args = std::format("'{}'", source.string());

    const auto strict = RunLyraFrom(lyra, *tmp_or, "check " + args);
    EXPECT_THAT(strict, ExitedWithCode(1))
        << refusal.name << ": " << strict.stderr_text;
    EXPECT_NE(
        strict.stderr_text.find(refusal.refused_by_the_front_end),
        std::string::npos)
        << refusal.name << ": " << strict.stderr_text;

    const auto checked =
        RunLyraFrom(lyra, *tmp_or, "check --compat all " + args);
    EXPECT_THAT(checked, ExitedWithCode(0))
        << refusal.name << ": " << checked.stderr_text;

    const auto lowered =
        RunLyraFrom(lyra, *tmp_or, "dump hir --compat all " + args);
    EXPECT_THAT(lowered, ExitedWithCode(1))
        << refusal.name << ": " << lowered.stderr_text;
    EXPECT_NE(
        lowered.stderr_text.find(refusal.refused_by_the_lowering),
        std::string::npos)
        << refusal.name << ": " << lowered.stderr_text;
  }
}

// A call through `super` or a superclass scope runs that class's own body, and
// a pure virtual method has none (LRM 8.21). The front end refuses the call,
// and a tolerant reading that relaxes its error lends the call no body either,
// so the compiler refuses it in its own words rather than failing later.
TEST(LyraCheck, RefusesAPureVirtualMethodCalledWithoutDispatch) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "pure.sv",
      "virtual class Base;\n"
      "  pure virtual function int f();\n"
      "endclass\n"
      "class Leaf extends Base;\n"
      "  virtual function int f();\n"
      "    return super.f() + 1;\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  initial begin\n"
      "    Leaf l = new;\n"
      "    $display(\"%0d\", l.f());\n"
      "  end\n"
      "endmodule\n");

  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test pure.sv");
  EXPECT_THAT(strict, ExitedWithCode(1)) << strict.stderr_text;
  EXPECT_NE(
      strict.stderr_text.find(
          "error: pure virtual method 'f' has no implementation to call "
          "through 'super' or a superclass scope"),
      std::string::npos)
      << strict.stderr_text;

  const auto checked =
      RunLyraFrom(lyra, *tmp_or, "check --compat all --top Test pure.sv");
  EXPECT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;

  const auto lowered =
      RunLyraFrom(lyra, *tmp_or, "dump hir --compat all --top Test pure.sv");
  EXPECT_THAT(lowered, ExitedWithCode(1)) << lowered.stderr_text;
  EXPECT_NE(
      lowered.stderr_text.find(
          "pure.sv:6:12: error: pure virtual method 'f' has no implementation "
          "for a call through 'super' or a superclass scope to run"),
      std::string::npos)
      << lowered.stderr_text;
  EXPECT_EQ(lowered.stderr_text.find("internal error"), std::string::npos)
      << lowered.stderr_text;
}

// A variable a `solve ... before` orders is integral or real (LRM 18.5.9), so a
// whole fixed array, a structure, a handle, an associative array and an array
// of any of these or of arrays name nothing to order; a fixed array's
// elements, or the members, do. The front end refuses each, and a tolerant
// reading that relaxes the error lends the ordering no meaning either, so the
// compiler refuses it in its own words, on either side of `before`. Only a
// whole dynamic array or queue of integral or real values is ordered then.
TEST(LyraCheck, RefusesASolveBeforeItemThatIsNeitherIntegralNorReal) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "after.sv",
      "class Delays;\n"
      "  rand int lo;\n"
      "  rand int mid[2];\n"
      "  constraint c { solve lo before mid; }\n"
      "endclass\n"
      "module Test;\n"
      "  Delays d;\n"
      "  initial begin\n"
      "    d = new;\n"
      "    void'(d.randomize());\n"
      "  end\n"
      "endmodule\n");
  const auto before = [&](std::string_view name, std::string_view type,
                          std::string_view dimensions) {
    WriteFile(
        *tmp_or / name, std::format(
                            "class Item;\n"
                            "  rand int v;\n"
                            "endclass\n"
                            "class Delays;\n"
                            "  typedef struct {{ rand int a; }} pair_t;\n"
                            "  rand int lo;\n"
                            "  rand {} named{};\n"
                            "  constraint c {{ solve named before lo; }}\n"
                            "endclass\n"
                            "module Test;\n"
                            "  Delays d;\n"
                            "  initial begin\n"
                            "    d = new;\n"
                            "    void'(d.randomize());\n"
                            "  end\n"
                            "endmodule\n",
                            type, dimensions));
  };
  before("structure.sv", "pair_t", "");
  before("handle.sv", "Item", "");
  before("by_key.sv", "int", "[int]");
  before("structures.sv", "pair_t", "[]");
  before("handles.sv", "Item", "[$]");
  before("rows.sv", "int", "[][]");

  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test after.sv");
  EXPECT_THAT(strict, ExitedWithCode(1)) << strict.stderr_text;
  EXPECT_NE(strict.stderr_text.find("[-Wsolve-before-type]"), std::string::npos)
      << strict.stderr_text;

  const auto checked =
      RunLyraFrom(lyra, *tmp_or, "check --compat all --top Test after.sv");
  EXPECT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;

  struct Refused {
    std::string_view file;
    std::string_view at;
  };
  for (const Refused& refused : {
           Refused{.file = "after.sv", .at = "after.sv:4:34: "},
           Refused{.file = "structure.sv", .at = "structure.sv:8:24: "},
           Refused{.file = "handle.sv", .at = "handle.sv:8:24: "},
           Refused{.file = "by_key.sv", .at = "by_key.sv:8:24: "},
           Refused{.file = "structures.sv", .at = "structures.sv:8:24: "},
           Refused{.file = "handles.sv", .at = "handles.sv:8:24: "},
           Refused{.file = "rows.sv", .at = "rows.sv:8:24: "},
       }) {
    const auto lowered = RunLyraFrom(
        lyra, *tmp_or,
        std::format("dump hir --compat all --top Test {}", refused.file));
    EXPECT_THAT(lowered, ExitedWithCode(1)) << lowered.stderr_text;
    EXPECT_NE(
        lowered.stderr_text.find(
            std::format(
                "{}error: a 'solve before' constraint cannot order a value "
                "that is neither integral nor real",
                refused.at)),
        std::string::npos)
        << refused.file << ": " << lowered.stderr_text;
    EXPECT_EQ(lowered.stderr_text.find("internal error"), std::string::npos)
        << refused.file << ": " << lowered.stderr_text;
  }
}

// A branch its fork does not wait for can run after the call that passed a
// `ref` argument has returned, when the actual may be storage of the caller's
// that has ended, so it may not name the argument (LRM 9.3.2). The front end
// refuses that, and a tolerant reading that relaxes the error keeps nothing of
// the caller's alive either, so the compiler refuses it in its own words: in a
// `join_none` and a `join_any` branch, read and written, in a declaration of
// the branch's own, inside a fork nested in the branch, as a `const ref`, and
// handed on to another call. A `ref static` argument, passed only storage that
// lasts the whole run, is named there freely.
TEST(LyraCheck, RefusesARefArgumentNamedInABranchThatCanOutliveItsCall) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Refused {
    std::string_view file;
    std::string_view formal;
    std::string_view fork;
    std::string_view at;
  };
  const std::array refusals = {
      Refused{
          .file = "written.sv",
          .formal = "ref int r",
          .fork = "fork begin #1; r = 5; end join_none",
          .at = "written.sv:4:20: "},
      Refused{
          .file = "any.sv",
          .formal = "ref int r",
          .fork = "fork begin #1; $display(r); end join_any",
          .at = "any.sv:4:29: "},
      Refused{
          .file = "declared.sv",
          .formal = "ref int r",
          .fork = "fork begin automatic int m = r; #1 $display(m); end "
                  "join_none",
          .at = "declared.sv:4:34: "},
      Refused{
          .file = "nested.sv",
          .formal = "ref int r",
          .fork = "fork fork #1 r = 5; join join_none",
          .at = "nested.sv:4:18: "},
      Refused{
          .file = "const.sv",
          .formal = "const ref int r",
          .fork = "fork #1 $display(r); join_none",
          .at = "const.sv:4:22: "},
      Refused{
          .file = "handed_on.sv",
          .formal = "ref int r",
          .fork = "fork #1 other(r); join_none",
          .at = "handed_on.sv:4:19: "},
  };
  for (const Refused& refused : refusals) {
    WriteFile(
        *tmp_or / refused.file,
        std::format(
            "module Test;\n"
            "  task automatic other(ref int s); s = 1; endtask\n"
            "  task automatic t({});\n"
            "    {}\n"
            "  endtask\n"
            "  task automatic caller(); int x; t(x); endtask\n"
            "  initial begin caller(); #2 $display(\"done\"); end\n"
            "endmodule\n",
            refused.formal, refused.fork));
  }

  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test written.sv");
  EXPECT_THAT(strict, ExitedWithCode(1)) << strict.stderr_text;
  EXPECT_NE(
      strict.stderr_text.find("[-Wref-arg-in-fork-join]"), std::string::npos)
      << strict.stderr_text;

  const auto checked =
      RunLyraFrom(lyra, *tmp_or, "check --compat all --top Test written.sv");
  EXPECT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;

  WriteFile(
      *tmp_or / "static.sv",
      "module Test;\n"
      "  int counter;\n"
      "  task automatic t(ref static int r);\n"
      "    fork #1 r = 5; join_none\n"
      "  endtask\n"
      "  initial begin t(counter); #2 $display(\"done\"); end\n"
      "endmodule\n");
  const auto lent_for_the_run =
      RunLyraFrom(lyra, *tmp_or, "dump hir --compat all --top Test static.sv");
  EXPECT_THAT(lent_for_the_run, ExitedWithCode(0))
      << lent_for_the_run.stderr_text;

  for (const Refused& refused : refusals) {
    const auto lowered = RunLyraFrom(
        lyra, *tmp_or,
        std::format("dump hir --compat all --top Test {}", refused.file));
    EXPECT_THAT(lowered, ExitedWithCode(1)) << lowered.stderr_text;
    EXPECT_NE(
        lowered.stderr_text.find(
            std::format(
                "{}error: 'ref' argument 'r' cannot be used in a 'join_any' or "
                "'join_none' branch, which can run after the call that passed "
                "it has returned",
                refused.at)),
        std::string::npos)
        << refused.file << ": " << lowered.stderr_text;
    EXPECT_EQ(lowered.stderr_text.find("internal error"), std::string::npos)
        << refused.file << ": " << lowered.stderr_text;
  }
}

// A construct Lyra does not yet carry out is refused by the compiler, in its
// own words and with one answer whichever backend was asked for, and nothing is
// written -- rather than a project written as text another compiler rejects, or
// each backend failing in a vocabulary of its own. Generating a sequence from
// a grammar (LRM 18.17) is such a construct, in a procedure and in a task
// alike.
TEST(LyraEmit, AConstructNotYetSupportedIsRefusedBeforeAnythingIsWritten) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Position {
    std::string_view name;
    std::string_view body;
  };
  static constexpr std::array<Position, 2> kPositions = {
      {{.name = "in-a-procedure",
        .body = "  initial randsequence (main) main : { ; }; endsequence\n"},
       {.name = "in-a-task",
        .body = "  task t();\n"
                "    randsequence (main) main : { ; }; endsequence\n"
                "  endtask\n"
                "  initial t();\n"}}};

  for (const Position& position : kPositions) {
    const std::string source = std::format("{}.sv", position.name);
    std::ofstream(*tmp_or / source) << "module Test;\n"
                                    << position.body << "endmodule\n";
    const std::string out = std::format("out-{}", position.name);

    const auto emitted = RunLyraFrom(
        lyra, *tmp_or,
        std::format("emit cpp --top Test -o {} {}", out, source));
    EXPECT_THAT(emitted, ExitedWithCode(Ne(0))) << position.name;
    EXPECT_NE(
        emitted.stderr_text.find("is not yet supported"), std::string::npos)
        << position.name << ": " << emitted.stderr_text;
    for (const auto& file :
         std::filesystem::directory_iterator(*tmp_or / out)) {
      EXPECT_THAT(
          file.path().filename().string(),
          testing::Not(testing::HasSubstr("Test")))
          << position.name << ": the refused unit was written anyway";
    }

    const auto ran = RunLyraFrom(
        lyra, *tmp_or, std::format("run --backend llvm --top Test {}", source));
    EXPECT_THAT(ran, ExitedWithCode(Ne(0))) << position.name;
    EXPECT_EQ(ran.stderr_text, emitted.stderr_text)
        << position.name << ": the two backends answered differently";
  }
}

// A command that names nothing says so, and says enough to act on. The two
// ways of arriving there look identical without that: nothing declared
// anywhere, or a declaration that itself named no sources -- and the
// declaration that applied may be several directories above the caller.
TEST(LyraManifest, ReportsNoInputAndWhyThereIsNone) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  std::filesystem::create_directory(*tmp_or / ".git");

  const auto searched = RunLyraFrom(lyra, *tmp_or, "check");
  EXPECT_THAT(searched, ExitedWithCode(Ne(0))) << searched.stdout_text;
  EXPECT_NE(searched.stderr_text.find("no input files"), std::string::npos)
      << searched.stderr_text;
  EXPECT_NE(
      searched.stderr_text.find("searched for 'lyra.toml'"), std::string::npos)
      << searched.stderr_text;

  std::ofstream(*tmp_or / "lyra.toml") << "[library]\nname = \"hollow\"\n";
  const auto declared = RunLyraFrom(lyra, *tmp_or, "check");
  EXPECT_THAT(declared, ExitedWithCode(Ne(0))) << declared.stdout_text;
  EXPECT_NE(
      declared.stderr_text.find(
          std::format(
              "'{}' declares no source files",
              (*tmp_or / "lyra.toml").string())),
      std::string::npos)
      << declared.stderr_text;
}

// A unit states another unit's class by its declaration, which has no body to
// show: the class's constructor among its members.
TEST(LyraDump, AUnitStatingAnotherUnitsClassCanBeDumped) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "declared.sv",
      "class C;\n"
      "  int x;\n"
      "endclass\n"
      "module Test;\n"
      "  C c;\n"
      "  initial c.x = 1;\n"
      "endmodule\n");
  const auto run =
      RunLyraFrom(lyra, *tmp_or, "dump mir --top Test declared.sv");
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
}

// A run-time error of the design ends the simulation the way $fatal does (LRM
// 20.10), so the run reaches the end of simulation time and its final
// procedures execute there (LRM 9.2.3). The corpus cannot state this: a case
// passes on a zero exit status, and this run has to fail.
//
// The error is raised inside a task and a block that a `disable` names (LRM
// 9.6.2), so it leaves through the landing of each. Neither may claim it: a
// run-time error is a departure no region lands.
TEST(LyraRun, ADesignErrorEndsTheRunThroughItsFinalProcedures) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  int dyn[];\n"
                     << "  task automatic grows();\n"
                     << "    #5;\n"
                     << "    dyn = new[-1];\n"
                     << "  endtask\n"
                     << "  initial begin : outer\n"
                     << "    grows();\n"
                     << "    $display(\"continued past the region\");\n"
                     << "  end\n"
                     << "  initial begin\n"
                     << "    #100;\n"
                     << "    disable outer;\n"
                     << "    disable grows;\n"
                     << "  end\n"
                     << "  final $display(\"reached the end\");\n"
                     << "endmodule\n";

  const std::vector<std::string> args = {"run",   "--backend", "llvm",
                                         "--top", "Test",      src.string()};
  const auto run = RunChildProcess(lyra, args);
  ASSERT_THAT(run, ExitedWithCode(Ne(0))) << run.stdout_text << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find("a dynamic array's new[] is negative"),
      std::string::npos)
      << run.stderr_text;
  // The error is placed at the `new[]` that failed, inside the task, and not
  // at the procedure that called it.
  EXPECT_NE(
      run.stderr_text.find("test.sv:5:11: error: the size given"),
      std::string::npos)
      << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("reached the end"), std::string::npos)
      << "stdout: " << run.stdout_text;
  EXPECT_EQ(
      run.stdout_text.find("continued past the region"), std::string::npos)
      << "stdout: " << run.stdout_text;
}

// A build checking no assertions leaves out exactly the statements it turns
// off (LRM 20.11), so only a refusal of one of those says the build would get
// past it; an expect, which no assertion control turns off, is refused under
// either build without saying so. A checker instance runs what it holds besides
// its assertions whatever the build checks (LRM 17), so it is refused under
// either, while a checker declared and never instantiated runs nothing.
TEST(LyraDump, ARefusalSaysTheUncheckedBuildGetsPastItOnlyWhereItDoes) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto& dir = *tmp_or;

  constexpr std::string_view kModuleHead =
      "checker only_asserts(logic clk, logic a);\n"
      "  assert property (@(posedge clk) a);\n"
      "endchecker\n"
      "module Test;\n"
      "  logic clk = 0;\n"
      "  logic a = 0;\n"
      "  sequence twice;\n"
      "    @(posedge clk) a ##1 a;\n"
      "  endsequence\n";
  WriteFile(
      dir / "assert.sv",
      std::format(
          "{}  assert property (@(posedge clk) a |=> twice.triggered);\n"
          "endmodule\n",
          kModuleHead));
  WriteFile(
      dir / "expect.sv",
      std::format(
          "{}  initial expect (@(posedge clk) a |=> twice.triggered);\n"
          "endmodule\n",
          kModuleHead));
  WriteFile(
      dir / "instance.sv",
      std::format("{}  only_asserts c (clk, a);\nendmodule\n", kModuleHead));
  WriteFile(
      dir / "procedural.sv", std::format(
                                 "{}  always @(posedge clk) begin\n"
                                 "    only_asserts c (clk, a);\n"
                                 "  end\n"
                                 "endmodule\n",
                                 kModuleHead));
  WriteFile(
      dir / "declared.sv", std::format(
                               "{}  checker declared_here(logic c);\n"
                               "    assert property (@(posedge c) 1);\n"
                               "  endchecker\n"
                               "endmodule\n",
                               kModuleHead));

  const auto dump = [&](std::string_view source, std::string_view policy) {
    return RunLyraFrom(
        lyra, dir,
        std::format("dump hir --assertions {} --top Test {}", policy, source));
  };
  constexpr std::string_view kSequenceEnd =
      "error: a sequence used as an event, or its 'triggered' or 'matched' "
      "method, is not yet supported";
  constexpr std::string_view kNote =
      "note: pass '--assertions skip' to leave the assertion out";

  const auto asserted = dump("assert.sv", "check");
  EXPECT_THAT(asserted, ExitedWithCode(1)) << asserted.stderr_text;
  EXPECT_THAT(asserted.stderr_text, HasSubstr(kSequenceEnd));
  EXPECT_THAT(asserted.stderr_text, HasSubstr(kNote));
  const auto asserted_unchecked = dump("assert.sv", "skip");
  EXPECT_THAT(asserted_unchecked, ExitedWithCode(0))
      << asserted_unchecked.stderr_text;

  for (const std::string_view policy : {"check", "skip"}) {
    SCOPED_TRACE(policy);
    const auto expected = dump("expect.sv", policy);
    EXPECT_THAT(expected, ExitedWithCode(1)) << expected.stderr_text;
    EXPECT_THAT(expected.stderr_text, HasSubstr(kSequenceEnd));
    EXPECT_THAT(expected.stderr_text, Not(HasSubstr("--assertions")));

    for (const std::string_view source : {"instance.sv", "procedural.sv"}) {
      SCOPED_TRACE(source);
      const auto instantiated = dump(source, policy);
      EXPECT_THAT(instantiated, ExitedWithCode(1)) << instantiated.stderr_text;
      EXPECT_THAT(
          instantiated.stderr_text,
          HasSubstr("error: a checker instantiation is not yet supported"));
      EXPECT_THAT(instantiated.stderr_text, Not(HasSubstr("--assertions")));
    }

    const auto declared = dump("declared.sv", policy);
    EXPECT_THAT(declared, ExitedWithCode(0)) << declared.stderr_text;
  }
}

// Variable initialization is simulation activity at time zero (LRM 4), not
// construction, so an error raised by an initializer is a run-time error of the
// design: it is reported, and it ends the simulation the way $fatal does, so
// the final procedures still execute at its end (LRM 9.2.3, 20.10).
TEST(LyraRun, AnErrorInTimeZeroInitializationIsReported) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  typedef union tagged packed {\n"
                     << "    bit [7:0] a;\n"
                     << "    bit [7:0] b;\n"
                     << "  } U;\n"
                     << "  U src;\n"
                     << "  bit [7:0] v = src.b;\n"
                     << "  initial $display(\"v=%0d\", v);\n"
                     << "  final $display(\"reached the end\");\n"
                     << "endmodule\n";

  const std::vector<std::string> args = {"run",   "--backend", "llvm",
                                         "--top", "Test",      src.string()};
  const auto run = RunChildProcess(lyra, args);
  EXPECT_THAT(run, ExitedWithCode(Ne(0))) << run.stdout_text << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find("inconsistent with the current tag"),
      std::string::npos)
      << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("reached the end"), std::string::npos)
      << "stdout: " << run.stdout_text;
  EXPECT_EQ(run.stdout_text.find("v="), std::string::npos)
      << "stdout: " << run.stdout_text;
}

// `$printtimescale` with no argument names the design element it is called in
// by the name that element was declared under (LRM 20.4.2, whose example
// prints `a_dat` for module `a_dat`). Two instances whose parameters make them
// two compiled units are still one design element, so both print one name, and
// nothing a run prints tells which units the compiler made. Called in the
// compilation unit's scope it names that scope as LRM 3.12.1 does, `$unit`.
TEST(LyraRun, PrintTimescaleNamesTheDesignElementAsDeclared) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "function automatic void in_unit();\n"
                     << "  $printtimescale;\n"
                     << "endfunction\n"
                     << "`timescale 1ns / 1ps\n"
                     << "module Halved #(parameter int P = 2);\n"
                     << "  logic [P/2:0] held;\n"
                     << "  initial $printtimescale;\n"
                     << "endmodule\n"
                     << "module Test;\n"
                     << "  Halved #(.P(2)) narrow ();\n"
                     << "  Halved #(.P(4)) wide ();\n"
                     << "  initial in_unit();\n"
                     << "endmodule\n";

  const std::vector<std::string> args = {
      "run",
      "--backend",
      "llvm",
      "--top",
      "Test",
      "--cache-dir",
      (*tmp_or / "cache").string(),
      src.string()};
  const auto run = RunChildProcess(lyra, args);
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  constexpr std::string_view kNamed = "Time scale of (Halved) is 1ns / 1ps\n";
  const std::size_t first = run.stdout_text.find(kNamed);
  ASSERT_NE(first, std::string::npos) << "stdout: " << run.stdout_text;
  EXPECT_NE(
      run.stdout_text.find(kNamed, first + kNamed.size()), std::string::npos)
      << "stdout: " << run.stdout_text;
  EXPECT_NE(
      run.stdout_text.find("Time scale of ($unit) is "), std::string::npos)
      << "stdout: " << run.stdout_text;
}

// `$printtimescale` given an instance prints its time unit and precision under
// the instance's hierarchical name, as the clause's own example prints
// `b_dat.c1`, and `$unit` by that name (LRM 20.4.2). The name is the
// instance's however the call reaches it -- downward, from the calling
// module's own name, or from `$root` -- so every spelling of one instance
// prints alike. `Middle` states none and takes the compilation unit's (LRM
// 3.14.2.3).
TEST(LyraRun, PrintTimescaleOfANamedDesignElement) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "timeunit 100ps / 10fs;\n"
                     << "module Leaf;\n"
                     << "  timeunit 1ns / 1ps;\n"
                     << "endmodule\n"
                     << "module Middle;\n"
                     << "  Leaf leaf ();\n"
                     << "  initial #1 $printtimescale(leaf);\n"
                     << "endmodule\n"
                     << "module Test;\n"
                     << "  timeunit 1ms / 1us;\n"
                     << "  Middle middle ();\n"
                     << "  Middle other ();\n"
                     << "  initial begin\n"
                     << "    $printtimescale($unit);\n"
                     << "    $printtimescale();\n"
                     << "    $printtimescale(middle.leaf);\n"
                     << "    $printtimescale(middle);\n"
                     << "    $printtimescale(Test.middle);\n"
                     << "    $printtimescale($root.Test.middle);\n"
                     << "  end\n"
                     << "endmodule\n";

  const std::vector<std::string> args = {
      "run",
      "--backend",
      "llvm",
      "--top",
      "Test",
      "--cache-dir",
      (*tmp_or / "cache").string(),
      src.string()};
  const auto run = RunChildProcess(lyra, args);
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  constexpr std::string_view kNamedByTest =
      "Time scale of ($unit) is 100ps / 10fs\n"
      "Time scale of (Test) is 1ms / 1us\n"
      "Time scale of (Test.middle.leaf) is 1ns / 1ps\n"
      "Time scale of (Test.middle) is 100ps / 10fs\n"
      "Time scale of (Test.middle) is 100ps / 10fs\n"
      "Time scale of (Test.middle) is 100ps / 10fs\n";
  ASSERT_TRUE(run.stdout_text.starts_with(kNamedByTest))
      << "stdout: " << run.stdout_text;
  // The two instances of `Middle` run one body, each naming its own `leaf`, in
  // an order the standard leaves open (LRM 4.7).
  const std::string rest = run.stdout_text.substr(kNamedByTest.size());
  const std::string middle = "Time scale of (Test.middle.leaf) is 1ns / 1ps\n";
  const std::string other = "Time scale of (Test.other.leaf) is 1ns / 1ps\n";
  EXPECT_TRUE(rest == middle + other || rest == other + middle)
      << "stdout: " << run.stdout_text;
}

// A timescale function or `$printtimescale` answers a name whose path starts
// where no placement of the calling instance can move it: in that instance,
// at the instance itself, or at `$root`. A path that starts with a top-level
// instance's name, or that searches upward by an instance's name or a
// module's, can reach a scope only the placement decides (LRM 23.3.1, 23.8),
// and `$root` alone answers for the whole design; each is refused until the
// run reads it.
TEST(LyraCheck, RefusesATimescaleNameThePlacementDecides) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Refused {
    std::string_view file;
    std::string_view call;
    std::string_view at;
    std::string_view called;
  };
  const std::array refusals = {
      Refused{
          .file = "root.sv",
          .call = "initial $display(\"%0d\", $timeunit($root));",
          .at = "root.sv:7:29: ",
          .called = "$timeunit"},
      Refused{
          .file = "top_name.sv",
          .call = "initial $display(\"%0d\", $timeprecision(Top));",
          .at = "top_name.sv:7:29: ",
          .called = "$timeprecision"},
      Refused{
          .file = "from_top_name.sv",
          .call = "initial $printtimescale(Top.m);",
          .at = "from_top_name.sv:7:13: ",
          .called = "$printtimescale"},
      Refused{
          .file = "upward_instance.sv",
          .call = "initial $display(\"%0d\", $timeunit(m.sib));",
          .at = "upward_instance.sv:7:29: ",
          .called = "$timeunit"},
      Refused{
          .file = "upward_module.sv",
          .call = "initial $display(\"%0d\", $timeunit(Mid.sib));",
          .at = "upward_module.sv:7:29: ",
          .called = "$timeunit"},
  };
  for (const Refused& refused : refusals) {
    WriteFile(
        *tmp_or / refused.file, std::format(
                                    "`timescale 1ms / 1us\n"
                                    "module Leaf;\n"
                                    "endmodule\n"
                                    "module Child;\n"
                                    "  Leaf down ();\n"
                                    "  if (1) begin : nested\n"
                                    "    {}\n"
                                    "  end\n"
                                    "endmodule\n"
                                    "module Mid;\n"
                                    "  Child c ();\n"
                                    "  Leaf sib ();\n"
                                    "endmodule\n"
                                    "module Top;\n"
                                    "  Mid m ();\n"
                                    "endmodule\n",
                                    refused.call));
  }

  for (const Refused& refused : refusals) {
    const auto lowered = RunLyraFrom(
        lyra, *tmp_or, std::format("dump hir --top Top {}", refused.file));
    EXPECT_THAT(lowered, ExitedWithCode(1)) << lowered.stderr_text;
    EXPECT_NE(
        lowered.stderr_text.find(
            std::format(
                "{}error: '{}' naming '$root', or an instance by a path that "
                "starts with a top-level instance's name or searches upward, "
                "is not yet supported",
                refused.at, refused.called)),
        std::string::npos)
        << refused.file << ": " << lowered.stderr_text;
    EXPECT_NE(
        lowered.stderr_text.find(
            "note: name the instance by a path from '$root' or from the "
            "instance the call is in"),
        std::string::npos)
        << refused.file << ": " << lowered.stderr_text;
    EXPECT_EQ(lowered.stderr_text.find("internal error"), std::string::npos)
        << refused.file << ": " << lowered.stderr_text;
  }
}

// A nonblocking update is the design's code run where the update is applied
// (LRM 10.4.2), not where its statement stood, so a run-time error it raises
// there -- a write to a tagged union's member the tag no longer names (LRM
// 11.9) -- is reported from there and ends the simulation the way $fatal does,
// final procedures included (LRM 9.2.3, 20.10).
TEST(LyraRun, AnErrorInANonblockingUpdateIsReportedWhereItLands) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  typedef union tagged { int a; int b; } U;\n"
                     << "  U u;\n"
                     << "  initial begin\n"
                     << "    u = tagged a 1;\n"
                     << "    u.a <= 2;\n"
                     << "    u = tagged b 3;\n"
                     << "  end\n"
                     << "  final $display(\"reached the end\");\n"
                     << "endmodule\n";

  const std::vector<std::string> args = {"run",   "--backend", "llvm",
                                         "--top", "Test",      src.string()};
  const auto run = RunChildProcess(lyra, args);
  EXPECT_THAT(run, ExitedWithCode(Ne(0))) << run.stdout_text << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find(
          "write to a tagged union member inconsistent with the current tag"),
      std::string::npos)
      << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("reached the end"), std::string::npos)
      << "stdout: " << run.stdout_text;
}

// Processes that keep waking each other, or themselves, with no delay between
// them are legal text the standard only warns of (LRM 9.2.2.1, 12.7.6), and a
// tool that stops such a run owes its reader the one thing they cannot find
// alone: which processes, and how they wake one another -- under each one
// named, what wakes it that one named writes, at that writer, as a
// compiler reporting a cycle names each step of it. The corpus cannot state
// this, since the run has to fail.
//
// The procedure that set the pair going ran once and is not among those still
// running when the run is stopped, so it is not named.
TEST(LyraRun, ARunWhoseTimeNeverAdvancesNamesTheProcessesKeepingItThere) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  // The lines naming what wakes a process, under the first one holding
  // `line`; empty where there is none.
  const auto links_under = [](std::string_view text,
                              std::string_view line) -> std::string {
    const std::size_t at = text.find(line);
    std::size_t begin = at == std::string_view::npos ? at : text.find('\n', at);
    std::string links;
    while (begin != std::string_view::npos) {
      const std::size_t end = text.find('\n', begin + 1);
      const std::string_view next = text.substr(begin + 1, end - begin - 1);
      if (!next.contains("note: it is woken by")) {
        break;
      }
      links += next;
      links += '\n';
      begin = end;
    }
    return links;
  };
  // Runs `text`, written as `file`, on the execution backend, where it stops.
  const auto stopped = [&](std::string_view file, std::string_view text) {
    const auto source = *tmp_or / file;
    std::ofstream(source) << text;
    const std::vector<std::string> args = {
        "run", "--backend", "llvm", "--top", "Test", source.string()};
    const auto outcome = RunChildProcess(lyra, args);
    EXPECT_THAT(outcome, ExitedWithCode(Ne(0)))
        << outcome.stdout_text << outcome.stderr_text;
    return outcome;
  };

  const auto run = stopped(
      "test.sv",
      "module Test;\n"
      "  bit a, b;\n"
      "  always @* a = ~b;\n"
      "  always @* b = a;\n"
      "  initial a = 1;\n"
      "  initial #1 $display(\"reached time 1\");\n"
      "endmodule\n");
  EXPECT_NE(
      run.stderr_text.find("the time step has not ended"), std::string::npos)
      << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find("test.sv:3:3: note: this process in 'Test' ran"),
      std::string::npos)
      << run.stderr_text;
  EXPECT_NE(
      run.stderr_text.find("test.sv:4:3: note: this process in 'Test' ran"),
      std::string::npos)
      << run.stderr_text;
  EXPECT_EQ(run.stderr_text.find("test.sv:5:3"), std::string::npos)
      << run.stderr_text;
  EXPECT_EQ(run.stdout_text.find("reached time 1"), std::string::npos)
      << "stdout: " << run.stdout_text;
  EXPECT_EQ(run.stderr_text.find("--coalesce-comb-updates"), std::string::npos)
      << run.stderr_text;
  EXPECT_THAT(
      links_under(run.stderr_text, "test.sv:3:3: note: this process"),
      HasSubstr(
          "test.sv:4:3: note: it is woken by 'Test.b', which the process "
          "in 'Test' writes\n"));
  EXPECT_THAT(
      links_under(run.stderr_text, "test.sv:4:3: note: this process"),
      HasSubstr(
          "test.sv:3:3: note: it is woken by 'Test.a', which the process "
          "in 'Test' writes\n"));

  // A clock whose period is zero, and more registers than a report names.
  // What keeps the slot going is the one generator, which comes back more
  // often than any register, so it is named first and is never among those
  // left out. Each register waits on the clock at its edge, and is woken by
  // the generator's write of it.
  const auto stuck = stopped(
      "clocked.sv",
      "module Register (input bit clk);\n"
      "  int count;\n"
      "  always @(posedge clk) count <= count + 1;\n"
      "endmodule\n"
      "module Test;\n"
      "  bit clk;\n"
      "  Register held [12] (.clk(clk));\n"
      "  always #0 clk = ~clk;\n"
      "endmodule\n");
  const auto generator = stuck.stderr_text.find(
      "clocked.sv:8:3: note: this process in 'Test' ran");
  const auto registers = stuck.stderr_text.find(
      "clocked.sv:3:3: note: this process in 'Test.held[");
  ASSERT_NE(generator, std::string::npos) << stuck.stderr_text;
  ASSERT_NE(registers, std::string::npos) << stuck.stderr_text;
  EXPECT_LT(generator, registers) << stuck.stderr_text;
  EXPECT_NE(stuck.stderr_text.find("and 5 more processes"), std::string::npos)
      << stuck.stderr_text;
  EXPECT_THAT(
      links_under(stuck.stderr_text, "clocked.sv:3:3: note: this process"),
      HasSubstr(
          "clocked.sv:8:3: note: it is woken by 'Test.clk', which the "
          "process in 'Test' writes\n"));

  // A continuous assignment is evaluated again whenever what it reads
  // changes, its own update included (LRM 10.3.2, 4.9.1), so one inverting
  // its own two-state target never settles, and it is the process named, woken
  // by its own write.
  const auto inverted = stopped(
      "inverting.sv",
      "module Test;\n"
      "  bit a;\n"
      "  assign a = ~a;\n"
      "endmodule\n");
  EXPECT_NE(
      inverted.stderr_text.find("the time step has not ended"),
      std::string::npos)
      << inverted.stderr_text;
  EXPECT_NE(
      inverted.stderr_text.find(
          "inverting.sv:3:10: note: this process in 'Test' ran"),
      std::string::npos)
      << inverted.stderr_text;
  EXPECT_THAT(
      links_under(
          inverted.stderr_text, "inverting.sv:3:10: note: this process"),
      HasSubstr(
          "inverting.sv:3:10: note: it is woken by 'Test.a', which it "
          "writes itself\n"));

  // One module bound into two instances by two bind directives (LRM 23.11) is
  // one definition whose two instances differ only in the text that binds
  // them, and each instance's process -- the connection computing what its
  // input is given -- is named where its own directive writes the connection.
  // The probe's assignment
  // copies that input into the variable the output port names, which is what
  // the connection reads, and a copy is no process, so each connection is
  // named as woken by its own write.
  const auto looped = stopped(
      "bound.sv",
      "module Probe (input int a, output int b);\n"
      "  assign b = a;\n"
      "endmodule\n"
      "module M;\n"
      "  int x;\n"
      "endmodule\n"
      "module Test;\n"
      "  M m0 ();\n"
      "  M m1 ();\n"
      "endmodule\n"
      "bind Test.m0 Probe p (.a(x + 1), .b(x));\n"
      "bind Test.m1 Probe p (.a(x + 1), .b(x));\n");
  EXPECT_NE(
      looped.stderr_text.find(
          "bound.sv:11:26: note: this process in 'Test.m0' ran"),
      std::string::npos)
      << looped.stderr_text;
  EXPECT_NE(
      looped.stderr_text.find(
          "bound.sv:12:26: note: this process in 'Test.m1' ran"),
      std::string::npos)
      << looped.stderr_text;
  for (const auto& [instance, at] :
       {std::pair{"m0", "11:26"}, std::pair{"m1", "12:26"}}) {
    EXPECT_THAT(
        links_under(
            looped.stderr_text,
            std::format("bound.sv:{}: note: this process", at)),
        HasSubstr(
            std::format(
                "bound.sv:{}: note: it is woken by 'Test.{}.x', which it "
                "writes itself\n",
                at, instance)));
  }

  // Each `always_comb` is a process of its own (LRM 9.2.2.2), whatever
  // position it reports, so two written by one macro use are counted apart
  // though both are named at the macro's use. Each is told every change of
  // what it reads, a value written and written back included, which is what
  // keeps such a pair going, so the reader is told how to build one told only
  // the net change; the `always @*` pair above is told no such thing, since
  // that option does not reach it.
  const auto twice = stopped(
      "expanded.sv",
      "`define TWO_LOOPING always_comb a = ~b; always_comb b = a;\n"
      "module Test;\n"
      "  logic a = 0;\n"
      "  logic b = 0;\n"
      "  `TWO_LOOPING\n"
      "endmodule\n");
  const std::string each =
      "expanded.sv:5:3: note: this process in 'Test' ran 5000 times in the "
      "last 10000 process runs";
  const auto first = twice.stderr_text.find(each);
  ASSERT_NE(first, std::string::npos) << twice.stderr_text;
  EXPECT_NE(twice.stderr_text.find(each, first + 1), std::string::npos)
      << twice.stderr_text;
  EXPECT_NE(
      twice.stderr_text.find("--coalesce-comb-updates"), std::string::npos)
      << twice.stderr_text;
  for (const std::string_view written : {"a", "b"}) {
    EXPECT_NE(
        twice.stderr_text.find(
            std::format(
                "expanded.sv:5:3: note: it is woken by 'Test.{}', which the "
                "process in 'Test' writes",
                written)),
        std::string::npos)
        << twice.stderr_text;
  }

  // What a procedure starts is that procedure's work: a thread it forks
  // (LRM 9.3.2) and the action block of an assertion its evaluation decides
  // (LRM 16.14) count as it, so neither loop below names more processes than
  // it has. The action waits, since a run it resumes from a wait is one the
  // slot counts. Neither process waits on what it writes, so neither is
  // named as woken by a write.
  const auto forked = stopped(
      "forking.sv",
      "module Test;\n"
      "  bit a;\n"
      "  initial forever fork a = ~a; join\n"
      "endmodule\n");
  EXPECT_NE(
      forked.stderr_text.find(
          "forking.sv:3:3: note: this process in 'Test' ran"),
      std::string::npos)
      << forked.stderr_text;
  EXPECT_EQ(
      forked.stderr_text.find("note: this process"),
      forked.stderr_text.rfind("note: this process"))
      << forked.stderr_text;

  const auto acted = stopped(
      "acting.sv",
      "module Test;\n"
      "  bit c;\n"
      "  initial #1 c = 1;\n"
      "  assert property (@(c) 1) forever #0;\n"
      "endmodule\n");
  EXPECT_NE(
      acted.stderr_text.find("acting.sv:4:3: note: this process in 'Test' ran"),
      std::string::npos)
      << acted.stderr_text;
  EXPECT_EQ(
      acted.stderr_text.find("note: this process"),
      acted.stderr_text.rfind("note: this process"))
      << acted.stderr_text;
  // Of several assertions under one clock, the one whose action loops is named.
  const auto acted_beside_another = stopped(
      "acting_beside.sv",
      "module Test;\n"
      "  bit c;\n"
      "  initial #1 c = 1;\n"
      "  default clocking cb @(c); endclocking\n"
      "  assert property (1);\n"
      "  assert property (1) forever #0;\n"
      "endmodule\n");
  EXPECT_NE(
      acted_beside_another.stderr_text.find(
          "acting_beside.sv:6:3: note: this process in 'Test' ran"),
      std::string::npos)
      << acted_beside_another.stderr_text;
  EXPECT_EQ(
      acted_beside_another.stderr_text.find("note: this process"),
      acted_beside_another.stderr_text.rfind("note: this process"))
      << acted_beside_another.stderr_text;
  for (const auto* outcome : {&forked, &acted, &acted_beside_another}) {
    EXPECT_EQ(outcome->stderr_text.find("it is woken by"), std::string::npos)
        << outcome->stderr_text;
  }

  // A net a continuous assignment drives, read by a procedure that writes what
  // the assignment reads, and a variable of a package in the same loop: each
  // is named as its declaration is (LRM 23.6, 26.3).
  const auto net = stopped(
      "net.sv",
      "package P;\n"
      "  bit p;\n"
      "endpackage\n"
      "module Test;\n"
      "  wire w;\n"
      "  assign w = ~P::p;\n"
      "  always @* P::p = w;\n"
      "endmodule\n");
  EXPECT_THAT(
      links_under(net.stderr_text, "net.sv:6:10: note: this process"),
      HasSubstr(
          "net.sv:7:3: note: it is woken by 'P::p', which the process in "
          "'Test' writes\n"));
  EXPECT_THAT(
      links_under(net.stderr_text, "net.sv:7:3: note: this process"),
      HasSubstr(
          "net.sv:6:10: note: it is woken by 'Test.w', which the process "
          "in 'Test' writes\n"));

  // Two blocks of one generate loop, each writing its own element of one
  // packed array and one reading the other's: each is named in the block it
  // stands in, and the array by its declaration. Each is woken by the other's
  // write and never by its own, though what it writes is in what it reads: a
  // procedure's timing control measures afresh from a change it made as it
  // executed (LRM 9.4.2).
  const auto blocks = stopped(
      "blocks.sv",
      "module Test;\n"
      "  logic [1:0][7:0] acc;\n"
      "  logic [1:0] dup;\n"
      "  logic [7:0] x = 8'h5a;\n"
      "  for (genvar i = 0; i < 2; i++) begin : g\n"
      "    always_comb begin\n"
      "      acc[i] = '0;\n"
      "      acc[i] |= x;\n"
      "      dup[i] = '0;\n"
      "      for (int lo = 0; lo < i; lo++) dup[i] |= (acc[i] == acc[lo]);\n"
      "    end\n"
      "  end\n"
      "endmodule\n");
  for (const auto& [block, other] :
       {std::pair{"0", "1"}, std::pair{"1", "0"}}) {
    const std::string links = links_under(
        blocks.stderr_text,
        std::format(
            "blocks.sv:6:5: note: this process in 'Test.g[{}]'", block));
    EXPECT_THAT(
        links,
        HasSubstr(
            std::format(
                "blocks.sv:6:5: note: it is woken by 'Test.acc', which the "
                "process in 'Test.g[{}]' writes\n",
                other)));
    EXPECT_THAT(links, Not(HasSubstr("which it writes itself")));
  }

  // A procedure writing, as it executes, what its implicit list reads is not
  // woken by that write (LRM 9.4.2), so only the other process of the loop is
  // named as waking it.
  const auto self_written = stopped(
      "selfwrite.sv",
      "module Test;\n"
      "  bit a, b, t;\n"
      "  always @* begin t = b; a = ~t; end\n"
      "  always @* b = a;\n"
      "  initial a = 1;\n"
      "endmodule\n");
  const std::string written_links =
      links_under(self_written.stderr_text, "selfwrite.sv:3:3: note: this");
  EXPECT_THAT(
      written_links,
      HasSubstr(
          "selfwrite.sv:4:3: note: it is woken by 'Test.b', which the process "
          "in 'Test' writes\n"));
  EXPECT_THAT(written_links, Not(HasSubstr("which it writes itself")));

  // A procedural continuous assignment is a continuous process the procedure
  // stating it starts (LRM 10.6.1), so a change it makes to what it reads, as
  // it executes, runs it again (LRM 4.9.1); it is that procedure's work, which
  // has ended.
  const auto assigned = stopped(
      "procassign.sv",
      "module Test;\n"
      "  bit a;\n"
      "  initial assign a = ~a;\n"
      "endmodule\n");
  EXPECT_THAT(
      links_under(assigned.stderr_text, "procassign.sv:3:3: note: this"),
      HasSubstr(
          "procassign.sv:3:3: note: it is woken by 'Test.a', which it writes "
          "itself\n"));

  // A thread a procedure forks goes on writing what the procedure's text
  // states after the procedure itself has ended (LRM 9.3.2), whether the
  // procedure ran straight through or waited first, so the process reading
  // what the thread writes is named as woken by that procedure.
  for (const auto& [file, before_fork, reader_line] :
       {std::tuple{"forkpair.sv", "", 6},
        std::tuple{"forklater.sv", "    #1;\n", 7}}) {
    const auto forking = stopped(
        file, std::format(
                  "module Test;\n"
                  "  bit a, b;\n"
                  "  initial begin\n"
                  "{}"
                  "    fork forever begin b = ~b; @(a); end join_none\n"
                  "  end\n"
                  "  always @(b) a = b;\n"
                  "endmodule\n",
                  before_fork));
    EXPECT_THAT(
        links_under(
            forking.stderr_text,
            std::format("{}:{}:3: note: this", file, reader_line)),
        HasSubstr(
            std::format(
                "{}:3:3: note: it is woken by 'Test.b', which the process in "
                "'Test' writes\n",
                file)));
  }
}

// LRM 8.4 leaves the result of reaching a member through a null object handle
// indeterminate and lets a tool issue an error, so the corpus cannot state
// this: a case is valid under any conforming simulator and this asks for one
// tool's choice. The choice is the error policy's -- the access depends on a
// value the design computed, so it is the design's own failure and owes a
// report. What separates a report from the signal death it replaces is that the
// output the design had already produced survives.
TEST(LyraRun, ReachingThroughANullObjectHandleIsReported) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto user_class = *tmp_or / "user_class.sv";
  std::ofstream(user_class) << "class C;\n"
                            << "  int x;\n"
                            << "endclass\n"
                            << "module Test;\n"
                            << "  initial begin\n"
                            << "    C h;\n"
                            << "    $display(\"reached the access\");\n"
                            << "    h.x = 5;\n"
                            << "  end\n"
                            << "endmodule\n";

  const std::vector<std::string> class_args = {
      "run", "--backend", "llvm", "--top", "Test", user_class.string()};
  const auto through_class = RunChildProcess(lyra, class_args);
  EXPECT_THAT(through_class, ExitedWithCode(Ne(0)))
      << through_class.stdout_text << through_class.stderr_text;
  EXPECT_NE(
      through_class.stderr_text.find("null object handle"), std::string::npos)
      << through_class.stderr_text;
  EXPECT_NE(
      through_class.stdout_text.find("reached the access"), std::string::npos)
      << "stdout: " << through_class.stdout_text;

  // A `process` handle is an object handle of a class the runtime library
  // provides (LRM 9.7), so it answers to the same rule, and it reaches the
  // object by a different operator than a member access does.
  const auto builtin_class = *tmp_or / "builtin_class.sv";
  std::ofstream(builtin_class) << "module Test;\n"
                               << "  initial begin\n"
                               << "    process p;\n"
                               << "    $display(\"reached the access\");\n"
                               << "    p.kill();\n"
                               << "  end\n"
                               << "endmodule\n";

  const std::vector<std::string> process_args = {
      "run", "--backend", "llvm", "--top", "Test", builtin_class.string()};
  const auto through_process = RunChildProcess(lyra, process_args);
  EXPECT_THAT(through_process, ExitedWithCode(Ne(0)))
      << through_process.stdout_text << through_process.stderr_text;
  EXPECT_NE(
      through_process.stderr_text.find("null object handle"), std::string::npos)
      << through_process.stderr_text;
  EXPECT_NE(
      through_process.stdout_text.find("reached the access"), std::string::npos)
      << "stdout: " << through_process.stdout_text;
}

// Lowering several units at once asks where text is written from several
// threads together, and a line worked out wrongly then is a line a run goes on
// to name in its reports. A design of many small units, each holding one
// procedure that reports, has several asking from the first moment, where a
// design of a handful meets it by chance. A build can still miss, so the
// design is built and run several times, and every report has to name the
// line its own unit's procedure is written on.
TEST(LyraBuild, UnitsLoweredAtOnceNameTheirOwnLines) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  constexpr int kUnits = 400;
  constexpr int kBuilds = 4;
  // Each unit is four lines, and its procedure is the third.
  constexpr std::uint64_t kLinesPerUnit = 4;
  constexpr std::uint64_t kProcedureLine = 3;
  {
    std::ofstream out(*tmp_or / "many_units.sv");
    for (int i = 0; i < kUnits; ++i) {
      out << "module M" << i << ";\n"
          << "  logic [7:0] held;\n"
          << "  initial $info(\"held\");\n"
          << "endmodule\n";
    }
    out << "module Top;\n";
    for (int i = 0; i < kUnits; ++i) {
      out << "  M" << i << " m" << i << " ();\n";
    }
    out << "endmodule\n";
  }

  ASSERT_GT(CompilesAtOnce(), 1U) << "one unit at a time lowers none together";
  for (int build = 0; build < kBuilds; ++build) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --rebuild --backend llvm -j {} --cache-dir cache --top Top "
            "many_units.sv",
            CompilesAtOnce()));
    ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
    for (int i = 0; i < kUnits; ++i) {
      const std::string report = std::format(
          "many_units.sv:{}:11: info: held\nnote: in 'Top.m{}' at time 0ns\n",
          (i * kLinesPerUnit) + kProcedureLine, i);
      EXPECT_NE(run.stderr_text.find(report), std::string::npos)
          << "build " << build << ": no '" << report << "'";
    }
  }
}

// What `build` produces on the backend that writes no C++ is a program in its
// own right: moved away from where it was built and run after the compiler has
// exited, it builds a hierarchy spanning units, reads the simulation's
// arguments off its own argv (LRM 21.6), leaves a task through a departure the
// caller lands (LRM 9.6.2), lets foreign code call back into the design
// (LRM 35.6), and answers with the design's exit status. It does all of that
// however hard and however wide it was compiled -- a build optimizing the
// design with the runtime at the link included, where only what machine code
// names may stay reachable from outside.
TEST(LyraBuild, TheLlvmProgramRunsOnItsOwn) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Leaf(input int a, output int y);\n"
      << "  assign y = a + 1;\n"
      << "endmodule\n"
      << "module Test;\n"
      << "  import \"DPI-C\" context function int round_trip(int x);\n"
      << "  export \"DPI-C\" function twice;\n"
      << "  function int twice(int x);\n"
      << "    return 2 * x;\n"
      << "  endfunction\n"
      << "  int src;\n"
      << "  int dst;\n"
      << "  int after_disable;\n"
      << "  Leaf u(.a(src), .y(dst));\n"
      << "  task automatic leaves();\n"
      << "    disable leaves;\n"
      << "    after_disable = 1;\n"
      << "  endtask\n"
      << "  initial begin\n"
      << "    src = 41;\n"
      << "    leaves();\n"
      << "    #1;\n"
      << "    if ($test$plusargs(\"fail\")) $fatal(1, \"asked\");\n"
      << "    $display(\"y=%0d after=%0d back=%0d\", dst, after_disable,\n"
      << "             round_trip(5));\n"
      << "  end\n"
      << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign) << "#include \"dpi.h\"\n"
                         << "int32_t round_trip(int32_t x) {\n"
                         << "  return twice(x) + 1;\n"
                         << "}\n";

  const auto program = *tmp_or / "program";
  const auto moved = *tmp_or / "moved";
  ASSERT_GT(CompilesAtOnce(), 1U) << "a build one unit at a time is not wide";
  const std::string wide = std::to_string(CompilesAtOnce());
  for (const std::vector<std::string>& how :
       {std::vector<std::string>{},
        std::vector<std::string>{"-O2", "--lto", "-j", wide}}) {
    std::vector<std::string> args = {
        "build",          "--backend",     "llvm",
        "--top",          "Test",          "-o",
        program.string(), "--cache-dir",   (*tmp_or / "cache").string(),
        "--dpi-link",     foreign.string()};
    args.insert(args.end(), how.begin(), how.end());
    args.push_back(src.string());
    const std::string label = how.empty() ? "default" : "-O2 --lto -j " + wide;
    const auto built = RunChildProcess(lyra, args);
    ASSERT_THAT(built, ExitedWithCode(0))
        << label << ": " << built.stdout_text << built.stderr_text;

    std::filesystem::rename(program, moved);

    const auto passed = RunChildProcess(moved, {});
    EXPECT_THAT(passed, ExitedWithCode(0))
        << label << ": " << passed.stdout_text << passed.stderr_text;
    EXPECT_NE(
        passed.stdout_text.find("y=42 after=0 back=11"), std::string::npos)
        << label << " stdout: " << passed.stdout_text;

    const std::vector<std::string> failing = {"+fail"};
    const auto failed = RunChildProcess(moved, failing);
    EXPECT_THAT(failed, ExitedWithCode(Ne(0)))
        << label << ": " << failed.stdout_text << failed.stderr_text;
    EXPECT_NE(failed.stderr_text.find("asked"), std::string::npos)
        << label << ": " << failed.stderr_text;
  }
}

// Foreign code handed over compiled is part of the program as a compiled
// source is: an object, an archive and two shared libraries define the imports
// and call the design's export back, named on the command line and by the
// LRM Annex J switches, where a root applies only to the paths after it. The
// program, moved and run from elsewhere, loads each library from where it was
// named, and a library is part of what keeps a program: one changed is linked
// again, and the design, which reading it does not read, is not read again.
TEST(LyraBuild, ForeignCodeHandedOverCompiledJoinsTheProgram) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  lyra::test::WriteForeignCodeDesign(src);
  const auto compiled = lyra::test::CompileForeignCodeInto(*tmp_or);
  ASSERT_THAT(compiled, ExitedWithCode(0))
      << compiled.stdout_text << compiled.stderr_text;

  const auto program = *tmp_or / "program";
  const auto moved = *tmp_or / "elsewhere" / "program";
  std::filesystem::create_directories(moved.parent_path());
  const auto build = [&](const std::vector<std::string>& how) {
    std::vector<std::string> args = {
        "build",          "--backend",    "llvm",
        "--top",          "Test",         "-o",
        program.string(), "--cache-dir",  (*tmp_or / "cache").string(),
        "--dpi-link",     "object.o",     "--dpi-link",
        "libarchive.a",   "-sv_lib",      "shared/libshared",
        "-sv_root",       "plain",        "-sv_liblist",
        "libraries",      "--stats-file", "stats.json"};
    args.insert(args.end(), how.begin(), how.end());
    args.push_back(src.string());
    return RunChildProcess(lyra, args, std::nullopt, *tmp_or);
  };
  const auto run_moved = [&] {
    std::filesystem::rename(program, moved);
    return RunChildProcess(moved, {}, std::nullopt, moved.parent_path());
  };
  for (const std::vector<std::string>& how :
       {std::vector<std::string>{}, std::vector<std::string>{"-O2", "--lto"}}) {
    const std::string label = how.empty() ? "default" : "-O2 --lto";
    const auto built = build(how);
    ASSERT_THAT(built, ExitedWithCode(0))
        << label << ": " << built.stdout_text << built.stderr_text;
    const auto ran = run_moved();
    EXPECT_THAT(ran, ExitedWithCode(0))
        << label << ": " << ran.stdout_text << ran.stderr_text;
    EXPECT_NE(ran.stdout_text.find("foreign 21 22 23 24"), std::string::npos)
        << label << ": " << ran.stdout_text;
  }

  const auto changed = RunShellScript(
      "cd \"$0\" && printf 'int twice(int x);\\nint from_archive(int x) { "
      "return twice(x) + 5; }\\n' > archive.c && cc -c -fPIC archive.c -o "
      "archive.o && rm libarchive.a && ar rcs libarchive.a archive.o",
      std::vector<std::string>{tmp_or->string()});
  ASSERT_THAT(changed, ExitedWithCode(0))
      << changed.stdout_text << changed.stderr_text;
  const auto rebuilt = build({});
  ASSERT_THAT(rebuilt, ExitedWithCode(0))
      << rebuilt.stdout_text << rebuilt.stderr_text;
  const nlohmann::json stats = ReadJson(*tmp_or / "stats.json");
  ASSERT_FALSE(stats.is_discarded()) << "the build wrote no report of itself";
  ASSERT_TRUE(stats.contains("design_cache")) << stats.dump();
  EXPECT_TRUE(stats.at("design_cache").value("hit", false))
      << "an archive changed had the design read again: "
      << stats.at("design_cache").dump();
  const auto ran = run_moved();
  EXPECT_NE(ran.stdout_text.find("foreign 21 25 23 24"), std::string::npos)
      << ran.stdout_text;
}

// The switches of LRM Annex J find a library by a path that a root completes
// where it is relative (J.3): the working directory before any `-sv_root`, and
// after one the last given, which a bootstrap file's entries take too, wherever
// the file lies. An absolute path takes no root. A bootstrap file may hold no
// entry, or several among comments and blanks (J.4.1). What the files name is
// loaded before what `-sv_lib` names, even where `-sv_lib` comes first on the
// command line, and a library named both ways is loaded once, at the earlier
// place (J.4), which shows in whose definition of a name several of them define
// the program takes.
TEST(LyraBuild, SharedLibrariesAreFoundAndOrderedAsTheirSwitchesSay) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "test.sv",
      "module Test;\n"
      "  import \"DPI-C\" function int from_a();\n"
      "  import \"DPI-C\" function int from_b();\n"
      "  import \"DPI-C\" function int from_c();\n"
      "  import \"DPI-C\" function int from_d();\n"
      "  import \"DPI-C\" function int in_all();\n"
      "  import \"DPI-C\" function int in_all_but_b();\n"
      "  import \"DPI-C\" function int in_a_and_d();\n"
      "  initial begin\n"
      "    $display(\"found %0d %0d %0d %0d\", from_a(), from_b(), from_c(),\n"
      "             from_d());\n"
      "    $display(\"first %0d %0d %0d\", in_all(), in_all_but_b(),\n"
      "             in_a_and_d());\n"
      "  end\n"
      "endmodule\n");
  // Each library answers its own number, and each file of a library's name
  // that no switch names answers 9.
  const auto made = RunShellScript(
      R"sh(set -e
cd "$0"
mkdir -p first second apart lists
library() {
  file=$1 number=$2
  shift 2
  for name in "$@"; do
    printf 'int %s(void) { return %s; }\n' "$name" "$number"
  done > source.c
  cc -shared -fPIC source.c -o "$file.so"
}
library a 1 from_a in_all in_all_but_b in_a_and_d
library first/b 2 from_b in_all
library second/c 3 from_c in_all in_all_but_b
library apart/d 4 from_d in_all in_all_but_b in_a_and_d
library first/a 9 from_a
library first/c 9 from_c
library lists/b 9 from_b
library b 9 from_b
printf '#!SV_LIBRARIES\n' > lists/none
printf '#!SV_LIBRARIES\n   # b alone\n   b   \n' > lists/one
printf '#!SV_LIBRARIES\n c\n %s/apart/d\n c\n' "$0" > lists/two
)sh",
      std::vector<std::string>{tmp_or->string()});
  ASSERT_THAT(made, ExitedWithCode(0)) << made.stdout_text << made.stderr_text;

  const auto lists = *tmp_or / "lists";
  const auto run = RunChildProcess(
      lyra,
      std::vector<std::string>{
          "run",
          "--backend",
          "llvm",
          "--top",
          "Test",
          "-sv_lib",
          "a",
          "-sv_root",
          "first",
          "-sv_liblist",
          (lists / "none").string(),
          "-sv_liblist",
          (lists / "one").string(),
          "-sv_root",
          "second",
          "-sv_lib",
          "c",
          "-sv_lib",
          (*tmp_or / "apart" / "d").string(),
          "-sv_liblist",
          (lists / "two").string(),
          "test.sv"},
      std::nullopt, *tmp_or);
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("found 1 2 3 4\n"), std::string::npos)
      << run.stdout_text;
  EXPECT_NE(run.stdout_text.find("first 2 3 4\n"), std::string::npos)
      << run.stdout_text;
}

// A program takes the first file of a library's soname that lies beside the
// libraries it was given, in their order. Where that file is a link to the
// library named, another file of the soname, lying beside the library itself,
// is never reached, so it is no reason to refuse the library.
TEST(LyraBuild, ALibraryFoundThroughAnEarlierLinkIsTheOneLoaded) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "test.sv",
      "module Test;\n"
      "  import \"DPI-C\" function int which();\n"
      "  initial $display(\"loaded %0d\", which());\n"
      "endmodule\n");
  const auto made = RunShellScript(
      R"sh(set -e
cd "$0"
mkdir -p ahead kept
printf 'int which(void) { return 1; }\n' > named.c
printf 'int which(void) { return 2; }\n' > behind.c
printf 'int unrelated(void) { return 0; }\n' > ahead.c
cc -shared -fPIC -Wl,-soname,libahead.so ahead.c -o ahead/libahead.so
cc -shared -fPIC -Wl,-soname,libkept.so.1 named.c -o kept/libkept.so
cc -shared -fPIC -Wl,-soname,libkept.so.1 behind.c -o kept/libkept.so.1
ln -s ../kept/libkept.so ahead/libkept.so.1
)sh",
      std::vector<std::string>{tmp_or->string()});
  ASSERT_THAT(made, ExitedWithCode(0)) << made.stdout_text << made.stderr_text;

  const auto run = RunChildProcess(
      lyra,
      std::vector<std::string>{
          "run", "--backend", "llvm", "--top", "Test", "-sv_lib",
          "ahead/libahead", "-sv_lib", "kept/libkept", "test.sv"},
      std::nullopt, *tmp_or);
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("loaded 1\n"), std::string::npos)
      << run.stdout_text;
}

// What the program could not take as it was named is refused before the
// program is linked: a file the linker would not read as code of its own --
// one it would read as a script, or an archive whose members lie elsewhere --
// two inputs known by one name, a library another file would be loaded in
// place of, whether that one lies beside a library named earlier, beside the
// library itself or beside one named later, a library that lies beside no file
// of the name it is looked for by, so that only another of that name could be
// found, a library recorded by a path that is another file's or whose directory
// the loader reads as something else, a library the switches name that is not
// there, and a bootstrap file that is not one.
TEST(LyraBuild, ForeignCodeThatCannotBeTakenAsNamedIsRefused) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  lyra::test::WriteForeignCodeDesign(src);
  const auto compiled = lyra::test::CompileForeignCodeInto(*tmp_or);
  ASSERT_THAT(compiled, ExitedWithCode(0))
      << compiled.stdout_text << compiled.stderr_text;
  const auto made = RunShellScript(
      R"sh(set -e
cd "$0"
echo 'INPUT(object.o)' > script.ld
ar rcsT libthin.a archive.o
mkdir -p beside stale early later wrong
cc -shared -fPIC -Wl,-soname,libearly.so.1 object.c -o early/libearly.so
cc -shared -fPIC -Wl,-soname,liblater.so object.c -o later/liblater.so
cp plain/libplain.so later/libearly.so.1
cc -shared -fPIC -Wl,-soname,libbeside.so object.c -o beside/libbeside.so
cp plain/libplain.so beside/libshared.so.1
cc -shared -fPIC -Wl,-soname,libstale.so.1 object.c -o stale/libstale.so
cp plain/libplain.so stale/libstale.so.1
mkdir -p split:here '$LIB' '${ORIGIN}' '$LIBRARY'
cc -shared -fPIC -Wl,-soname,libbraced.so object.c -o '${ORIGIN}/libbraced.so'
cc -shared -fPIC -Wl,-soname,libsplit.so object.c -o split:here/libsplit.so
cc -shared -fPIC -Wl,-soname,libtoken.so object.c -o '$LIB/libtoken.so'
cp plain/libplain.so '$LIB/libbare.so'
cc -shared -fPIC -Wl,-soname,beside/libpath.so object.c -o beside/libpath.so
cc -shared -fPIC -Wl,-soname,"$0/plain/libplain.so" object.c -o beside/libfar.so
cc -shared -fPIC -Wl,-soname,"$0/split:here/libself.so" object.c \
    -o split:here/libself.so
cp shared/libshared.so.1 '$LIBRARY/libshared.so.1'
ln -s libshared.so.1 '$LIBRARY/libshared.so'
printf 'SV_LIBRARIES\n  libplain\n' > wrong/no_header
printf '#!SV_LIBRARIES\nlibplain\n' > wrong/no_blank
)sh",
      std::vector<std::string>{tmp_or->string()});
  ASSERT_THAT(made, ExitedWithCode(0)) << made.stdout_text << made.stderr_text;

  const std::vector<std::pair<std::vector<std::string>, std::string>> cases = {
      {{"--dpi-link", "script.ld"},
       "script.ld' is neither a C or C++ source nor an ELF object"},
      {{"--dpi-link", "libthin.a"}, "libthin.a' is a thin archive"},
      {{"--dpi-link", "plain/libplain.so", "--dpi-link", "shared/libplain.so"},
       "two DPI-C link inputs are both known as 'libplain.so'"},
      {{"-sv_lib", "beside/libbeside", "-sv_lib", "shared/libshared"},
       "beside/libshared.so.1' in place of the shared library"},
      {{"-sv_lib", "stale/libstale"},
       "stale/libstale.so.1' in place of the shared library"},
      {{"-sv_lib", "early/libearly", "-sv_lib", "later/liblater"},
       "later/libearly.so.1' in place of the shared library"},
      {{"-sv_lib", "early/libearly"},
       "early/libearly.so', which it looks for as 'libearly.so.1'"},
      {{"-sv_lib", "split:here/libsplit"},
       "split:here/libsplit.so', since the path of its directory holds ':'"},
      {{"-sv_lib", "$LIB/libtoken"},
       "$LIB/libtoken.so', since the path of its directory holds '$LIB'"},
      {{"-sv_lib", "$LIB/libbare"},
       "$LIB/libbare.so', since the path of its directory holds '$LIB'"},
      {{"-sv_lib", "${ORIGIN}/libbraced"},
       "libbraced.so', since the path of its directory holds '${ORIGIN}'"},
      {{"-sv_lib", "beside/libpath"},
       "beside/libpath.so', which it opens as 'beside/libpath.so'"},
      {{"-sv_lib", "beside/libfar"}, "beside/libfar.so', which it opens as '"},
      {{"-sv_lib", "plain/libabsent"}, "'-sv_lib plain/libabsent' names no"},
      {{"-sv_liblist", "wrong/no_header"}, "wrong/no_header' is no bootstrap"},
      {{"-sv_liblist", "wrong/no_blank"},
       "wrong/no_blank' names a library with no blank before it"}};
  for (const auto& [named, refusal] : cases) {
    std::vector<std::string> args = {
        "build",
        "--backend",
        "llvm",
        "--top",
        "Test",
        "-o",
        (*tmp_or / "program").string(),
        "--cache-dir",
        (*tmp_or / "cache").string()};
    args.insert(args.end(), named.begin(), named.end());
    args.push_back(src.string());
    const auto refused = RunChildProcess(lyra, args, std::nullopt, *tmp_or);
    EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << refusal;
    EXPECT_NE(refused.stderr_text.find(refusal), std::string::npos)
        << refused.stderr_text;
  }

  // A library whose soname is its own path is opened there, and no directory is
  // searched for it. A longer word than the loader's own after a '$' is part
  // of a name.
  const auto by_path = RunChildProcess(
      lyra,
      std::vector<std::string>{
          "run", "--backend", "llvm", "--top", "Test", "--dpi-link",
          "libarchive.a", "-sv_lib", "split:here/libself", "-sv_lib",
          "$LIBRARY/libshared", "-sv_lib", "plain/libplain", src.string()},
      std::nullopt, *tmp_or);
  EXPECT_THAT(by_path, ExitedWithCode(0))
      << by_path.stdout_text << by_path.stderr_text;
  EXPECT_NE(by_path.stdout_text.find("foreign 21 22 23 24"), std::string::npos)
      << by_path.stdout_text;

  // An emitted project holds a copy of the library itself under the name the
  // loader looks for, so no file beside the original stands in its way.
  const auto emitted = RunChildProcess(
      lyra,
      std::vector<std::string>{
          "emit", "cpp", "--top", "Test", "-o", (*tmp_or / "project").string(),
          "-sv_lib", "stale/libstale", src.string()},
      std::nullopt, *tmp_or);
  EXPECT_THAT(emitted, ExitedWithCode(0))
      << emitted.stdout_text << emitted.stderr_text;
}

// A shared library built against a newer C++ library than the program's link
// has needs a version that link cannot give it, which no design changes, so
// the build says so before it reads the design: the error in this one is never
// reached.
TEST(LyraBuild, ALibraryNeedingAVersionTheLinkLacksIsRefusedBeforeTheDesign) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(
      *tmp_or / "test.sv",
      "module Test;\n"
      "  import \"DPI-C\" function int which();\n"
      "  initial $display(\"%0d\", which() + not_declared);\n"
      "endmodule\n");
  const auto made = RunShellScript(
      R"sh(set -e
cd "$0"
mkdir -p newer
printf 'void added(void) {}\n' > newer.c
printf 'GLIBCXX_9.9.9 { global: added; };\n' > newer.map
cc -shared -fPIC -Wl,-soname,libstdc++.so.6 -Wl,--version-script=newer.map \
    newer.c -o newer/libstdc++.so.6
printf 'void added(void);\nvoid exported(void);\nint which(void) { added(); exported(); return 1; }\n' > needs.c
cc -shared -fPIC -Wl,-soname,libneeds.so needs.c newer/libstdc++.so.6 \
    -o libneeds.so
)sh",
      std::vector<std::string>{tmp_or->string()});
  ASSERT_THAT(made, ExitedWithCode(0)) << made.stdout_text << made.stderr_text;

  for (const std::string backend : {"llvm", "cpp"}) {
    const auto refused = RunChildProcess(
        lyra,
        std::vector<std::string>{
            "build", "--backend", backend, "--top", "Test", "-o",
            (*tmp_or / "program").string(), "--cache-dir",
            (*tmp_or / "cache").string(), "-sv_lib", "libneeds", "test.sv"},
        std::nullopt, *tmp_or);
    EXPECT_THAT(refused, ExitedWithCode(1)) << backend;
    EXPECT_EQ(
        refused.stderr_text,
        std::format(
            "error: the shared library '{}' needs version 'GLIBCXX_9.9.9', "
            "which no library the program is linked with has\n"
            "note: name with '--cxx' a compiler whose libraries have it, or "
            "build the shared library against this compiler's\n"
            "1 error generated.\n",
            (*tmp_or / "libneeds.so").string()))
        << backend;
  }
}

// A program built to check its memory ends at the first read of storage that
// has ended, and the report names where it was freed and where it was read.
// Here the reader is the runtime, copying text a foreign function returns
// after freeing it. Before that the design waits under a foreign call, which
// runs on a stack of its own; the check stops at its first report, so a switch
// it mistook for a fault would be the report printed instead. Built with line
// tables, the report names the line of each frame. Built without the check, the
// same program runs to its end. Storage the design reads lasts as long as the
// process, so foreign code ending the process while the design runs on leaves
// the check nothing to report.
TEST(LyraBuild, AProgramBuiltToCheckItsMemoryReportsAReadOfFreedStorage) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "package p;\n"
      << "  string s = \"a\";\n"
      << "  class C;\n"
      << "    static string cs = \"c\";\n"
      << "  endclass\n"
      << "  function void grow();\n"
      << "    static string fs = \"f\";\n"
      << "    s = s.len() > 64 ? \"a\" : {s, \"b\"};\n"
      << "    C::cs = C::cs.len() > 64 ? \"c\" : {C::cs, \"d\"};\n"
      << "    fs = fs.len() > 64 ? \"f\" : {fs, \"g\"};\n"
      << "  endfunction\n"
      << "endpackage\n"
      << "module Test;\n"
      << "  import \"DPI-C\" context task pause();\n"
      << "  import \"DPI-C\" function string gone();\n"
      << "  import \"DPI-C\" function void fault();\n"
      << "  import \"DPI-C\" function void exit_elsewhere();\n"
      << "  export \"DPI-C\" task wait_a_step;\n"
      << "  task wait_a_step();\n"
      << "    #1;\n"
      << "  endtask\n"
      << "  int steps;\n"
      << "  initial begin\n"
      << "    string text;\n"
      << "    $dumpfile(\"trace.vcd\");\n"
      << "    $dumpvars;\n"
      << "    steps = 1;\n"
      << "    if ($test$plusargs(\"exit_elsewhere\")) begin\n"
      << "      exit_elsewhere();\n"
      << "      forever p::grow();\n"
      << "    end\n"
      << "    pause();\n"
      << "    $display(\"waited at %0t\", $time);\n"
      << "    if ($test$plusargs(\"fault\")) fault();\n"
      << "    text = gone();\n"
      << "    $display(\"read %0d characters\", text.len());\n"
      << "  end\n"
      << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign)
      << "#include <pthread.h>\n"
      << "#include <stdlib.h>\n"
      << "#include <string.h>\n"
      << "#include <time.h>\n"
      << "#include \"dpi.h\"\n"
      << "int pause(void) {\n"
      << "  return wait_a_step();\n"
      << "}\n"
      << "const char* gone(void) {\n"
      << "  char* text = malloc(64);\n"
      << "  strcpy(text, \"text the foreign side has already freed\");\n"
      << "  free(text);\n"
      << "  return text;\n"
      << "}\n"
      << "void fault(void) {\n"
      << "  *(volatile int*)0 = 0;\n"
      << "}\n"
      << "static void* ExitSoon(void* unused) {\n"
      << "  struct timespec wait = {0, 50 * 1000 * 1000};\n"
      << "  nanosleep(&wait, NULL);\n"
      << "  exit(3);\n"
      << "  return unused;\n"
      << "}\n"
      << "void exit_elsewhere(void) {\n"
      << "  pthread_t elsewhere;\n"
      << "  pthread_create(&elsewhere, NULL, ExitSoon, NULL);\n"
      << "}\n";

  const auto program = *tmp_or / "program";
  const auto build = [&](std::vector<std::string> how) {
    std::vector<std::string> args = {
        "build",          "--backend",     "llvm",
        "--top",          "Test",          "-o",
        program.string(), "--cache-dir",   (*tmp_or / "cache").string(),
        "--dpi-link",     foreign.string()};
    args.insert(args.end(), how.begin(), how.end());
    args.push_back(src.string());
    return RunChildProcess(lyra, args);
  };

  for (const auto& [label, how] :
       {std::pair{"checked", std::vector<std::string>{"--sanitize", "address"}},
        std::pair{
            "checked, -O2 --lto",
            std::vector<std::string>{
                "--sanitize", "address", "-O2", "--lto"}}}) {
    const auto built = build(how);
    ASSERT_THAT(built, ExitedWithCode(0))
        << label << ": " << built.stdout_text << built.stderr_text;
    const auto ran = RunChildProcess(program, {}, std::nullopt, *tmp_or);
    EXPECT_THAT(ran, ExitedWithCode(Ne(0)))
        << label << ": " << ran.stdout_text << ran.stderr_text;
    EXPECT_NE(
        ran.stderr_text.find("ERROR: AddressSanitizer: heap-use-after-free"),
        std::string::npos)
        << label << ": " << ran.stderr_text;
    EXPECT_NE(ran.stderr_text.find("freed by thread"), std::string::npos)
        << label << ": " << ran.stderr_text;
    // What the design printed before the read is delivered, though the
    // sanitizer ends the program where it stands, and its dump is finished
    // where the run stood.
    EXPECT_EQ(ran.stdout_text, "waited at 1\n")
        << label << ": " << ran.stdout_text;
    const std::string trace = ReadWholeFile(*tmp_or / "trace.vcd");
    EXPECT_TRUE(trace.contains("b1 ")) << label << ": " << trace;
    EXPECT_TRUE(trace.ends_with("#1\n")) << label << ": " << trace;

    // A fault is the sanitizer's to report too, once the runtime has delivered
    // what the run finished, and the report ends the program as before.
    const auto faulted = RunChildProcess(
        program, std::vector<std::string>{"+fault"}, std::chrono::seconds{60},
        *tmp_or);
    EXPECT_THAT(faulted, ExitedWithCode(Ne(0)))
        << label << ": " << faulted.stdout_text << faulted.stderr_text;
    EXPECT_NE(
        faulted.stderr_text.find("ERROR: AddressSanitizer: SEGV"),
        std::string::npos)
        << label << ": " << faulted.stderr_text;
    EXPECT_EQ(faulted.stdout_text, "waited at 1\n")
        << label << ": " << faulted.stdout_text;
    const std::string faulted_trace = ReadWholeFile(*tmp_or / "trace.vcd");
    EXPECT_TRUE(faulted_trace.ends_with("#1\n"))
        << label << ": " << faulted_trace;

    // Foreign code's `exit` on a thread of its own ends no storage the
    // design's thread, running on until the process ends, still reads: a
    // package's variable, a class's and a function's static one each last as
    // long as the process.
    const auto exited_elsewhere = RunChildProcess(
        program, std::vector<std::string>{"+exit_elsewhere"},
        std::chrono::seconds{60}, *tmp_or);
    EXPECT_THAT(exited_elsewhere, ExitedWithCode(3))
        << label << ": " << exited_elsewhere.stderr_text;
    EXPECT_FALSE(exited_elsewhere.stderr_text.contains("AddressSanitizer"))
        << label << ": " << exited_elsewhere.stderr_text;
  }

  // A program Lyra starts is told where its sanitizer's symbolizer is, so the
  // report names the function that freed the text and not only its address.
  const std::vector<std::string> run_args = {
      "run",
      "--backend",
      "llvm",
      "--top",
      "Test",
      "--cache-dir",
      (*tmp_or / "cache").string(),
      "--dpi-link",
      foreign.string(),
      "--sanitize",
      "address",
      src.string()};
  const auto run = RunChildProcess(lyra, run_args);
  EXPECT_THAT(run, ExitedWithCode(Ne(0))) << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stderr_text.find(" in gone "), std::string::npos)
      << run.stderr_text;

  // Built with `-g` as well, the report names the line of each frame: the
  // design's statement that called the foreign function, and the line of the
  // foreign code that freed the text.
  std::vector<std::string> debug_args = run_args;
  debug_args.insert(debug_args.end() - 1, "-g");
  const auto debug_run = RunChildProcess(lyra, debug_args);
  EXPECT_THAT(debug_run, ExitedWithCode(Ne(0)))
      << debug_run.stdout_text << debug_run.stderr_text;
  EXPECT_NE(debug_run.stderr_text.find("test.sv:35:"), std::string::npos)
      << debug_run.stderr_text;
  EXPECT_NE(debug_run.stderr_text.find("foreign.c:12:"), std::string::npos)
      << debug_run.stderr_text;

  // One the person running Lyra named stands, here a path with nothing at it.
  std::vector<std::string> named_args = {
      "ASAN_SYMBOLIZER_PATH=" +
          (*tmp_or / "absent" / "llvm-symbolizer").string(),
      lyra.string()};
  named_args.insert(named_args.end(), run_args.begin(), run_args.end());
  const auto named = RunChildProcess("/usr/bin/env", named_args);
  EXPECT_NE(
      named.stderr_text.find("invalid path to external symbolizer"),
      std::string::npos)
      << named.stderr_text;

  const auto built = build({});
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;
  const auto ran = RunChildProcess(program, {});
  EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  EXPECT_NE(ran.stdout_text.find("waited at 1"), std::string::npos)
      << ran.stdout_text;
}

// A value ends with the expression that made it, so what a running program
// holds is bounded by what it can still read and not by how much it has
// computed. A process that never waits makes a million calls here, each
// answering a value; were those values kept until the process next waited, the
// run would need gigabytes, and the cap it runs under is a small fraction of
// that.
TEST(LyraBuild, AValueEndsWithTheExpressionThatMadeIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  function automatic logic [127:0] mix(logic [127:0] x);\n"
      << "    return (x ^ (x << 3)) + 1;\n"
      << "  endfunction\n"
      << "  initial begin\n"
      << "    logic [127:0] acc;\n"
      << "    acc = 0;\n"
      << "    for (int i = 0; i < 1000000; i++) acc = mix(acc);\n"
      << "    $display(\"low=%0d\", acc[7:0]);\n"
      << "  end\n"
      << "endmodule\n";

  const auto program = *tmp_or / "program";
  const std::vector<std::string> args = {
      "build",          "--backend",   "llvm",
      "--top",          "Test",        "-o",
      program.string(), "--cache-dir", (*tmp_or / "cache").string(),
      src.string()};
  const auto built = RunChildProcess(lyra, args);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  const auto ran = RunUnderAddressLimit(program, {}, 524288);
  EXPECT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  EXPECT_NE(ran.stdout_text.find("low=64"), std::string::npos)
      << "stdout: " << ran.stdout_text;
}

// A tool the build runs may print any amount, and the build keeps a bounded
// part of it. A link that fails with a flood of errors is therefore reported as
// a failed build like any other, with the start of what the linker said. The
// host compiler here is a stand-in that only fails loudly, which the backend
// that compiles no C++ reaches at the link.
TEST(LyraBuild, AToolThatFailsLoudlyIsReportedWithinABound) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);

  const auto loud = *tmp_or / "loud-cxx";
  std::ofstream(loud)
      << "#!/bin/sh\n"
      << "echo 'ld: error: the first relocation is out of range' >&2\n"
      << "yes 'ld: error: relocation out of range' | head -c 67108864 >&2\n"
      << "exit 1\n";
  std::filesystem::permissions(
      loud, std::filesystem::perms::owner_all,
      std::filesystem::perm_options::add);

  const std::vector<std::string> args = {
      "build",
      "--backend",
      "llvm",
      "--cxx",
      loud.string(),
      "--top",
      "Test",
      "-o",
      (*tmp_or / "program").string(),
      "--cache-dir",
      (*tmp_or / "cache").string(),
      src.string()};
  const auto built = RunChildProcess(lyra, args);
  EXPECT_THAT(built, ExitedWithCode(1))
      << "the build did not end as a reported failure";

  const std::string& said = built.stderr_text;
  ASSERT_LT(said.size(), 8ULL * 1024 * 1024)
      << "the build passed on " << said.size()
      << " bytes of what the linker said";
  EXPECT_NE(said.find("linking the program failed"), std::string::npos);
  EXPECT_NE(
      said.find("the first relocation is out of range"), std::string::npos);
  EXPECT_NE(said.find("the rest is not shown"), std::string::npos);
}

// A link that finds names nothing defines reports each once, in whichever form
// the linker wrote them, and keeps every other line the linker said. The host
// compiler here is a stand-in printing what gold, mold and lld print, taken
// from those linkers, which the backend that compiles no C++ reaches at the
// link.
TEST(LyraBuild, ALinkReportsEachUndefinedNameOnceWhicheverLinkerSaysIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto linker = *tmp_or / "linker";
  const std::vector<std::string> args = {
      "build",
      "--backend",
      "llvm",
      "--cxx",
      linker.string(),
      "--top",
      "Test",
      "-o",
      (*tmp_or / "program").string(),
      "--cache-dir",
      (*tmp_or / "cache").string(),
      src.string()};
  const auto link_saying = [&](const std::string& script) {
    WriteFile(linker, "#!/bin/sh\n" + script + "exit 1\n");
    std::filesystem::permissions(
        linker, std::filesystem::perms::owner_all,
        std::filesystem::perm_options::add);
    return RunChildProcess(lyra, args);
  };
  const auto report_saying = [&](const std::string& said) {
    WriteFile(*tmp_or / "said", said);
    return link_saying(
        std::format("cat '{}' >&2\n", (*tmp_or / "said").string()));
  };
  const std::string given =
      "note: where a name is the C name of a DPI-C import, give its C code "
      "with '--dpi-link', or under 'dpi' in 'lyra.toml'\n";
  const std::string counted = "1 error generated.\n";

  struct Position {
    std::string_view linker;
    std::string_view said;
    std::string expected;
  };
  const std::array<Position, 3> positions = {
      {{.linker = "gold",
        .said = "/tmp/a.o:main.c:function main:(.text+0x18): error: undefined "
                "reference to 'c_add'\n"
                "/tmp/a.o:main.c:function main:(.text+0x29): error: undefined "
                "reference to 'c_add'\n"
                "collect2: error: ld returned 1 exit status\n",
        .expected =
            "error: nothing the program is linked with defines 'c_add'\n" +
            given + counted},
       // mold runs two reference lines together where a name has two.
       {.linker = "mold",
        .said = "mold: error: undefined symbol: c_add\n"
                ">>> referenced by main.c\n"
                ">>>               /tmp/a.o:(main)>>> referenced by main.c\n"
                ">>>               /tmp/a.o:(main)\n"
                "collect2: error: ld returned 1 exit status\n",
        .expected =
            "error: nothing the program is linked with defines 'c_add'\n" +
            given + counted},
       // lld names a symbol's visibility, and its hints are kept.
       {.linker = "lld",
        .said = "ld.lld: error: undefined symbol: c_add\n"
                ">>> referenced by main.c:2\n"
                ">>>               main.o:(main)\n"
                ">>> referenced 4 more times\n"
                ">>> did you mean to declare c_add(int, int) as extern \"C\"?\n"
                ">>> defined in: add.o\n"
                "ld.lld: error: undefined internal symbol: helper\n"
                ">>> referenced by add.c\n"
                ">>>               add.o:(c_sub)\n"
                "clang: error: linker command failed with exit code 1 (use -v "
                "to see invocation)\n",
        .expected =
            "error: nothing the program is linked with defines 'c_add' or "
            "'helper'\n" +
            given +
            "note: >>> did you mean to declare c_add(int, int) as extern "
            "\"C\"?\n>>> defined in: add.o\n" +
            counted}}};
  for (const auto& position : positions) {
    const auto built = report_saying(std::string(position.said));
    EXPECT_THAT(built, ExitedWithCode(1)) << position.linker;
    EXPECT_EQ(built.stderr_text, position.expected) << position.linker;
  }

  // A version a shared library needs and the link lacks is told as that, in
  // whichever form the linker wrote it, with the names nothing defines beside
  // it. A version an object asks for belongs to no shared library, so its name
  // is one nothing defines.
  struct Said {
    std::string_view linker;
    std::string_view said;
  };
  static constexpr std::array<Said, 4> kVersions = {
      {{.linker = "GNU ld",
        .said = "/usr/bin/ld: /l/libneeds.so: undefined reference to "
                "`added@GLIBCXX_9.9.9'\n"
                "/usr/bin/ld: /l/libneeds.so: undefined reference to `c_add'\n"
                "collect2: error: ld returned 1 exit status\n"},
       {.linker = "gold",
        .said = "/l/libneeds.so: error: undefined reference to 'added', "
                "version 'GLIBCXX_9.9.9'\n"
                "/l/libneeds.so: error: undefined reference to 'c_add'\n"
                "collect2: error: ld returned 1 exit status\n"},
       {.linker = "lld",
        .said = "ld.lld: error: undefined reference: c_add\n"
                ">>> referenced by /l/libneeds.so (disallowed by "
                "--no-allow-shlib-undefined)\n"
                "\n"
                "ld.lld: error: undefined reference: added@GLIBCXX_9.9.9\n"
                ">>> referenced by /l/libneeds.so (disallowed by "
                "--no-allow-shlib-undefined)\n"
                "clang++: error: linker command failed with exit code 1 (use "
                "-v to see invocation)\n"},
       {.linker = "lld through 18",
        .said = "ld.lld: error: undefined reference due to "
                "--no-allow-shlib-undefined: added@GLIBCXX_9.9.9\n"
                ">>> referenced by /l/libneeds.so\n"
                "\n"
                "ld.lld: error: undefined reference due to "
                "--no-allow-shlib-undefined: c_add\n"
                ">>> referenced by /l/libneeds.so\n"
                "clang++: error: linker command failed with exit code 1 (use "
                "-v to see invocation)\n"}}};
  for (const auto& position : kVersions) {
    const auto built = report_saying(std::string(position.said));
    EXPECT_THAT(built, ExitedWithCode(1)) << position.linker;
    EXPECT_EQ(
        built.stderr_text,
        "error: the shared library '/l/libneeds.so' needs version "
        "'GLIBCXX_9.9.9', which no library the program is linked with has\n"
        "note: name with '--cxx' a compiler whose libraries have it, or build "
        "the shared library against this compiler's\n"
        "note: nothing the program is linked with defines 'c_add'\n" +
            given + counted)
        << position.linker;
  }
  const auto several = report_saying(
      "/usr/bin/ld: /l/libtwo.so: undefined reference to `b@CXXABI_9.9'\n"
      "/usr/bin/ld: /l/libone.so: undefined reference to `c@GLIBC_9.9'\n"
      "/usr/bin/ld: /l/libone.so: undefined reference to `a@CXXABI_9.9'\n"
      "/usr/bin/ld: /l/libone.so: undefined reference to `b@CXXABI_9.9'\n"
      "collect2: error: ld returned 1 exit status\n");
  EXPECT_THAT(several, ExitedWithCode(1));
  EXPECT_EQ(
      several.stderr_text,
      "error: the shared library '/l/libone.so' needs versions 'CXXABI_9.9' "
      "and 'GLIBC_9.9', which no library the program is linked with has\n"
      "note: the shared library '/l/libtwo.so' needs version 'CXXABI_9.9' too\n"
      "note: name with '--cxx' a compiler whose libraries have it, or build "
      "the shared library against this compiler's\n" +
          counted);
  const auto from_object = report_saying(
      "/usr/bin/ld: main.o: in function `main':\n"
      "main.c:(.text+0x5): undefined reference to `added@GLIBCXX_9.9.9'\n"
      "collect2: error: ld returned 1 exit status\n");
  EXPECT_THAT(from_object, ExitedWithCode(1));
  EXPECT_EQ(
      from_object.stderr_text,
      "error: nothing the program is linked with defines "
      "'added@GLIBCXX_9.9.9'\n" +
          given + counted);

  // A name the link found defined in a library not on its command line is
  // not a name nothing defines, so the linker's report is shown whole.
  const auto unlisted = report_saying(
      "/usr/bin/ld: main.o: undefined reference to symbol 'b_fn'\n"
      "/usr/bin/ld: libb.so: error adding symbols: DSO missing from command "
      "line\n"
      "collect2: error: ld returned 1 exit status\n");
  EXPECT_THAT(unlisted, ExitedWithCode(1));
  EXPECT_TRUE(
      unlisted.stderr_text.starts_with("error: linking the program failed\n"))
      << unlisted.stderr_text;
  EXPECT_NE(unlisted.stderr_text.find("DSO missing"), std::string::npos)
      << unlisted.stderr_text;

  // A report past the bound is kept to its whole lines, so a name it was cut
  // inside is not read.
  const auto flooded = link_saying(
      "yes 'mold: error: undefined symbol: c_add' | head -c 8388608 >&2\n");
  EXPECT_THAT(flooded, ExitedWithCode(1));
  EXPECT_EQ(
      flooded.stderr_text,
      "error: nothing the program is linked with defines 'c_add'\n" + given +
          "note: ... the rest is not shown ...\n" + counted);
}

// A command's command line holds what the command acts on and nothing else,
// whichever part of the tool defines an option, so anything else is refused as
// an option nobody defines is, and a path it names is never read. What is
// refused is a function of the command alone: an option the command acts on
// stands even where this time it changes nothing, as a precompiled header does
// for the backend that compiles no C++. A command's help lists what its line
// holds, and the help no command is named for lists every option.
TEST(LyraCommandLine, ACommandTakesOnlyWhatItActsOn) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto store = *tmp_or / "store";

  const std::vector<std::string> acted_on = {
      "build",       "--backend",
      "llvm",        "--no-pch",
      "--cache-dir", store.string(),
      "-o",          (*tmp_or / "program").string(),
      "-I",          tmp_or->string(),
      src.string()};
  const auto built = RunChildProcess(lyra, acted_on);
  EXPECT_THAT(built, ExitedWithCode(0)) << built.stderr_text;

  struct Refusal {
    std::vector<std::string> args;
    std::string expected;
  };
  const std::vector<Refusal> refusals = {
      {.args = {"dump", "ast", "--lto", src.string()},
       .expected = "error: unknown command line argument '--lto'"},
      {.args = {"check", "--backend", "llvm", src.string()},
       .expected = "error: unknown command line argument '--backend'"},
      {.args =
           {"emit", "cpp", "--backend", "llvm", "-o",
            (*tmp_or / "out").string(), src.string()},
       .expected = "error: unknown command line argument '--backend'"},
      {.args = {"dump", "hir", "--mir-verify-each", src.string()},
       .expected = "error: unknown command line argument '--mir-verify-each'"},
      {.args =
           {"build", "-o", (*tmp_or / "p").string(), src.string(), "--",
            "+trace"},
       .expected = "error: arguments after '--' mean nothing to 'build'; "
                   "they are taken by 'run'"},
      {.args = {"cache", "clear", "--cache-dir", store.string(), "--rebuild"},
       .expected = "error: unknown command line argument '--rebuild'"},
      {.args =
           {"cache", "clear", "--cache-dir", store.string(), "--top", "Test"},
       .expected = "error: unknown command line argument '--top'"},
      {.args =
           {"cache", "clear", "--cache-dir", store.string(), "-I",
            tmp_or->string()},
       .expected = "error: unknown command line argument '-I'"},
      {.args = {"cache", "clear", "--cache-dir", store.string(), src.string()},
       .expected = std::format(
           "error: positional arguments are not allowed (see e.g. '{}')",
           src.string())},
      {.args = {"update", "--progress", "plain"},
       .expected = "error: unknown command line argument '--progress'"}};
  for (const Refusal& refusal : refusals) {
    const auto refused = RunChildProcess(lyra, refusal.args);
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << refusal.expected << ": accepted";
    EXPECT_NE(refused.stderr_text.find(refusal.expected), std::string::npos)
        << refused.stderr_text;
  }
  // A refused command does nothing, so what the build kept is there to clear.
  const auto cleared = RunChildProcess(
      lyra, std::vector<std::string>{
                "cache", "clear", "--cache-dir", store.string()});
  EXPECT_THAT(cleared, ExitedWithCode(0)) << cleared.stderr_text;
  EXPECT_FALSE(cleared.stdout_text.starts_with("cleared 0 "))
      << cleared.stdout_text;

  // Each option refused is an error of its own.
  const auto both = RunChildProcess(
      lyra, std::vector<std::string>{"cache", "clear", "--rebuild", "-O2"});
  EXPECT_THAT(both, ExitedWithCode(Ne(0)));
  for (const std::string_view option : {"--rebuild", "-O2"}) {
    EXPECT_NE(
        both.stderr_text.find(
            std::format("error: unknown command line argument '{}'", option)),
        std::string::npos)
        << both.stderr_text;
  }

  // Every text a design is read from finds the tool's macros defined, which a
  // command reading one says beside the front end's own `-D`.
  constexpr std::string_view kToolMacros =
      "`__lyra__` and `__slang__` defined as 1";
  // A command making a program says where the program writes, and a command
  // reading a design says how each choice is taken that nobody made.
  constexpr std::string_view kStreams =
      "The simulation writes what `$display`, `$write` and `$strobe` print to "
      "standard output";
  constexpr std::string_view kStandard =
      "The design is read as IEEE 1800-2023 where neither `--std` nor "
      "lyra.toml names another version";
  struct Help {
    std::vector<std::string> args;
    std::vector<std::string_view> listed;
    std::vector<std::string_view> unlisted;
    // Text the help lays out over as many lines as its columns make.
    std::vector<std::string_view> says = {};
  };
  const auto on_one_line = [](std::string_view text) {
    std::string joined;
    for (const char c : text) {
      const bool space = c == ' ' || c == '\n';
      if (!space || !joined.ends_with(' ')) {
        joined += space ? ' ' : c;
      }
    }
    return joined;
  };
  const std::vector<Help> helps = {
      {.args = {"update", "--help"},
       .listed = {"USAGE: lyra update [options] libraries...", "--ports"},
       .unlisted = {"--top", "--lto", "--cache-dir"}},
      {.args = {"cache", "clear", "--help"},
       .listed = {"USAGE: lyra cache clear [options]\n", "--cache-dir"},
       .unlisted = {"--top", "--ports"}},
      {.args = {"cache", "limit", "--help"},
       .listed = {"USAGE: lyra cache limit [options] size...", "--cache-dir"},
       .unlisted = {"--top", "--ports"}},
      {.args = {"check", "--help"},
       .listed =
           {"USAGE: lyra check [options] files...", "--top", "--ports",
            kToolMacros},
       .unlisted = {"--lto", "--cache-dir"},
       .says = {kStandard}},
      {.args = {"build", "--help"},
       .listed = {"USAGE: lyra build [options] files...", "--out"},
       .unlisted = {},
       .says =
           {kStreams, kStandard,
            "`$finish` and `$stop` report to standard error",
            "unevaluated; check unless given here or in lyra.toml",
            "is no change; off unless given here or in lyra.toml",
            "nor from `run` off a terminal (auto)",
            "./<library name or top> when not given",
            "units to build at once; 1 when not given",
            "$XDG_CACHE_HOME/lyra, then ~/.cache/lyra, when not given",
            "past the size `lyra cache limit` sets, 10 GiB unless set",
            "or nothing (none); auto when not given",
            "every one runs when not given"}},
      {.args = {"run", "--help"},
       .listed = {"USAGE: lyra run [options] files..."},
       .unlisted = {"-o,--out"},
       .says = {kStreams, kStandard}},
      {.args = {"--help"},
       .listed =
           {"USAGE: lyra <command>", "--top", "--lto", "--ports", kToolMacros},
       .unlisted = {},
       .says = {kStreams, kStandard}}};
  for (const Help& help : helps) {
    const auto shown = RunChildProcess(lyra, help.args);
    EXPECT_THAT(shown, ExitedWithCode(0)) << shown.stderr_text;
    for (const std::string_view text : help.listed) {
      EXPECT_NE(shown.stdout_text.find(text), std::string::npos)
          << help.args.front() << " lists no '" << text
          << "': " << shown.stdout_text;
    }
    for (const std::string_view text : help.unlisted) {
      EXPECT_EQ(
          shown.stdout_text.find(std::format("  {}", text)), std::string::npos)
          << help.args.front() << " lists '" << text
          << "': " << shown.stdout_text;
    }
    const std::string said = on_one_line(shown.stdout_text);
    for (const std::string_view text : help.says) {
      EXPECT_NE(said.find(text), std::string::npos)
          << help.args.front() << " says no '" << text << "': " << said;
    }
  }
}

// Two always_comb procedures each assigning a default and then a value, each
// reading the other's output.
constexpr std::string_view kDefaultsReadEachOther =
    "module Test;\n"
    "  logic go = 1'b1;\n"
    "  logic x;\n"
    "  logic y;\n"
    "  always_comb begin\n"
    "    x = 1'b0;\n"
    "    if (go || y) x = 1'b1;\n"
    "  end\n"
    "  always_comb begin\n"
    "    y = 1'b0;\n"
    "    if (x) y = 1'b1;\n"
    "  end\n"
    "  initial #1 $display(\"x=%b y=%b\", x, y);\n"
    "endmodule\n";

// Built as the standard reads, the two wake each other for ever, and the run
// says which option makes them settle; built with it, they settle.
TEST(LyraCoalescedCombUpdates, AnUnsettledSlotNamesTheOption) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << kDefaultsReadEachOther;
  const std::string store = "--cache-dir=" + (*tmp_or / "store").string();

  const auto strict = RunChildProcess(
      lyra, std::vector<std::string>{
                "run", "--backend", "llvm", store, src.string()});
  EXPECT_THAT(strict, ExitedWithCode(Ne(0))) << strict.stdout_text;
  EXPECT_NE(
      strict.stderr_text.find("the time step has not ended"), std::string::npos)
      << strict.stderr_text;
  EXPECT_NE(
      strict.stderr_text.find("build with '--coalesce-comb-updates'"),
      std::string::npos)
      << strict.stderr_text;

  const auto coalesced = RunChildProcess(
      lyra, std::vector<std::string>{
                "run", "--backend", "llvm", store, "--coalesce-comb-updates",
                src.string()});
  EXPECT_THAT(coalesced, ExitedWithCode(0)) << coalesced.stderr_text;
  EXPECT_NE(coalesced.stdout_text.find("x=1 y=1"), std::string::npos)
      << coalesced.stdout_text;
}

// Each library is compiled in the dialect it states, one stating nothing in
// the standard's, whatever the library using it states; the command line's
// answer, either way, is every library's.
TEST(LyraCoalescedCombUpdates, EachLibraryIsBuiltAsItStates) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::string store = "--cache-dir=" + (*tmp_or / "store").string();
  WriteFile(
      *tmp_or / "pair" / "pair.sv",
      "module Pair;\n"
      "  logic go = 1'b1;\n"
      "  logic x;\n"
      "  logic y;\n"
      "  always_comb begin\n"
      "    x = 1'b0;\n"
      "    if (go || y) x = 1'b1;\n"
      "  end\n"
      "  always_comb begin\n"
      "    y = 1'b0;\n"
      "    if (x) y = 1'b1;\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "app" / "top.sv",
      "module Top;\n"
      "  Pair p ();\n"
      "  initial #1 $display(\"x=%b y=%b\", p.x, p.y);\n"
      "endmodule\n");
  constexpr std::string_view kCoalesces =
      "\n[compile]\ncoalesce_comb_updates = true\n";

  struct Build {
    std::string_view root;
    std::string_view pair;
    std::string_view option;
    bool settles;
  };
  static constexpr std::array<Build, 4> kBuilds = {
      {{.root = kCoalesces, .pair = "", .option = "", .settles = false},
       {.root = "", .pair = kCoalesces, .option = "", .settles = true},
       {.root = "",
        .pair = kCoalesces,
        .option = "--coalesce-comb-updates=false",
        .settles = false},
       {.root = "",
        .pair = "",
        .option = "--coalesce-comb-updates",
        .settles = true}}};

  for (const Build& build : kBuilds) {
    WriteFile(
        *tmp_or / "pair" / "lyra.toml",
        std::format(
            "[library]\nname = \"pair\"\nfiles = [\"pair.sv\"]\n{}",
            build.pair));
    WriteFile(
        *tmp_or / "app" / "lyra.toml",
        std::format(
            "[library]\nname = \"app\"\nfiles = [\"top.sv\"]\n"
            "\n[design]\ntop = [\"Top\"]\n{}"
            "\n[dependencies]\npair = {{ path = \"../pair\" }}\n",
            build.root));
    const auto ran = RunLyraFrom(
        lyra, *tmp_or / "app",
        std::format("run --backend llvm {} {}", store, build.option));
    const std::string what = std::format(
        "root '{}', pair '{}', '{}'", build.root, build.pair, build.option);
    if (build.settles) {
      EXPECT_THAT(ran, ExitedWithCode(0)) << what << ": " << ran.stderr_text;
      EXPECT_NE(ran.stdout_text.find("x=1 y=1"), std::string::npos)
          << what << ": " << ran.stdout_text;
    } else {
      EXPECT_THAT(ran, ExitedWithCode(Ne(0))) << what << ": settled";
      EXPECT_NE(
          ran.stderr_text.find("the time step has not ended"),
          std::string::npos)
          << what << ": " << ran.stderr_text;
    }
  }

  // The root's own answer reaches its own procedures, whatever its units'
  // library is named where they are compiled.
  WriteFile(
      *tmp_or / "solo" / "lyra.toml",
      std::format(
          "[library]\nname = \"solo\"\nfiles = [\"pair.sv\"]\n"
          "\n[design]\ntop = [\"Pair\"]\n{}",
          kCoalesces));
  std::filesystem::copy_file(
      *tmp_or / "pair" / "pair.sv", *tmp_or / "solo" / "pair.sv");
  for (const std::string_view named : {"", "--defaultLibName=work"}) {
    const auto ran = RunLyraFrom(
        lyra, *tmp_or / "solo",
        std::format("run --backend llvm {} {}", store, named));
    EXPECT_THAT(ran, ExitedWithCode(0))
        << "the root's own procedures, '" << named << "': " << ran.stderr_text;
  }
}

// A command line that names no command Lyra has is refused by what it named,
// and the commands it could have named follow as a note rather than inside the
// error.
TEST(LyraCommandLine, RefusesAWordThatIsNoCommand) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  const auto unknown =
      RunChildProcess(lyra, std::vector<std::string>{"frobnicate"});
  EXPECT_THAT(unknown, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      unknown.stderr_text.find("error: 'frobnicate' is not a command\n"),
      std::string::npos)
      << unknown.stderr_text;
  EXPECT_NE(
      unknown.stderr_text.find(
          "note: start the command line with one of 'check', "),
      std::string::npos)
      << unknown.stderr_text;

  const auto none = RunChildProcess(lyra, std::vector<std::string>{});
  EXPECT_THAT(none, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      none.stderr_text.find("error: no command is given\n"), std::string::npos)
      << none.stderr_text;

  const auto half = RunChildProcess(lyra, std::vector<std::string>{"dump"});
  EXPECT_THAT(half, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      half.stderr_text.find(
          "error: 'dump' requires 'ast', 'hir', 'mir', 'lir' or 'llvm'"),
      std::string::npos)
      << half.stderr_text;
}

// Whether a message is shown in color is the reader's to say, and the run says
// every message the way it was told.
TEST(LyraCommandLine, AMessageIsInColorExactlyWhereItIsAskedFor) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  const auto colored =
      RunChildProcess(lyra, std::vector<std::string>{"check", "--color"});
  EXPECT_THAT(colored, ExitedWithCode(Ne(0)));
  EXPECT_NE(colored.stderr_text.find("\x1b["), std::string::npos)
      << colored.stderr_text;
  EXPECT_NE(colored.stderr_text.find("no input files"), std::string::npos)
      << colored.stderr_text;

  const auto plain =
      RunChildProcess(lyra, std::vector<std::string>{"check", "--no-color"});
  EXPECT_THAT(plain, ExitedWithCode(Ne(0)));
  EXPECT_EQ(plain.stderr_text.find("\x1b["), std::string::npos)
      << plain.stderr_text;
  EXPECT_NE(
      plain.stderr_text.find("error: no input files\n"), std::string::npos)
      << plain.stderr_text;
}

// The actions making the objects of a design of one module on the LLVM backend:
// lowering the module's body to its object and compiling that object and the
// static data its code names -- where its process was written -- lowering
// and compiling the unit `std` every design holds, and compiling the design
// root and the program's entry.
constexpr std::size_t kActionsMakingOneModule = 7;

// Every step making an object is kept under what it read, and so is the link of
// a program that is run, and the whole build under its command line and what
// reading the design read, so building a design again keeps nothing new and
// only links. Building it as though nothing were kept writes
// what it built over what was kept for the same build rather than beside it,
// so a record suspected of being stale is replaced where the next build looks;
// verifying what was kept builds everything again, keeps nothing beside it, and
// stops where a step makes other than what was kept for it, which a store whose
// records were made to name other outputs has it do.
// A command line that differs in any other word is another build:
// building it wider reads the design again and keeps that build, though no
// step reads how wide it was built. Compiling at another level changes what
// every step reads, and changing the module's code changes only what its
// body's lowering and two compiles, the design root, which names the body each
// object runs, and the link read. `build` writes the one file it was asked for
// and `run` writes nothing, and nothing kept can be reached through what a
// command handed back: clearing the store leaves nothing of what it kept, and
// both the built program and a later run whole. A variable of the environment
// the host's linker reads is part of what the link read.
TEST(LyraBuild, KeepsEachStepByWhatItRead) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto work = *tmp_or / "work";
  const auto store = *tmp_or / "store";
  std::filesystem::create_directories(work);
  const auto write_design = [&](int value) {
    std::ofstream(work / "design.sv")
        << "module Test;\n"
        << std::format("  initial $display(\"value=%0d\", {});\n", value)
        << "endmodule\n";
  };
  const std::string common =
      std::format("--backend llvm --cache-dir '{}'", store.string());

  write_design(1);
  auto first = RunLyraFrom(lyra, work, "build " + common + " design.sv");
  ASSERT_THAT(first, ExitedWithCode(0)) << first.stderr_text;
  EXPECT_TRUE(std::filesystem::is_regular_file(work / "Test"))
      << "an anonymous design with one top names its program after the top";
  std::size_t builds = 1;
  EXPECT_EQ(CachedActions(store), kActionsMakingOneModule + builds);

  auto again = RunLyraFrom(lyra, work, "build " + common + " design.sv");
  ASSERT_THAT(again, ExitedWithCode(0)) << again.stderr_text;
  EXPECT_EQ(CachedActions(store), kActionsMakingOneModule + builds)
      << "an unchanged design built again performed a step anew";

  auto rebuilt =
      RunLyraFrom(lyra, work, "build --rebuild " + common + " design.sv");
  ASSERT_THAT(rebuilt, ExitedWithCode(0)) << rebuilt.stderr_text;
  EXPECT_EQ(CachedActions(store), kActionsMakingOneModule + builds)
      << "a build as though nothing were kept kept its record beside the one "
         "it was asked to replace";

  auto verified =
      RunLyraFrom(lyra, work, "build --verify-cache " + common + " design.sv");
  ASSERT_THAT(verified, ExitedWithCode(0)) << verified.stderr_text;
  EXPECT_EQ(CachedActions(store), kActionsMakingOneModule + builds)
      << "a build verifying what was kept kept a record beside the one it "
         "verified";

  ASSERT_GT(CompilesAtOnce(), 1U) << "a build one unit at a time is no wider";
  auto wider = RunLyraFrom(
      lyra, work,
      std::format("build -j {} {} design.sv", CompilesAtOnce(), common));
  ASSERT_THAT(wider, ExitedWithCode(0)) << wider.stderr_text;
  ++builds;
  EXPECT_EQ(CachedActions(store), kActionsMakingOneModule + builds)
      << "a design built wider performed a step anew";

  auto optimized =
      RunLyraFrom(lyra, work, "build -O2 " + common + " design.sv");
  ASSERT_THAT(optimized, ExitedWithCode(0)) << optimized.stderr_text;
  ++builds;
  EXPECT_EQ(CachedActions(store), (2 * kActionsMakingOneModule) + builds)
      << "a design compiled at another level was handed what was kept for the "
         "first";

  write_design(2);
  auto changed = RunLyraFrom(lyra, work, "run " + common + " design.sv");
  ASSERT_THAT(changed, ExitedWithCode(0)) << changed.stderr_text;
  EXPECT_NE(changed.stdout_text.find("value=2"), std::string::npos)
      << "a changed design ran the program kept for the old one: "
      << changed.stdout_text;
  ++builds;
  EXPECT_EQ(CachedActions(store), (2 * kActionsMakingOneModule) + 5 + builds)
      << "a change to the module's text performed anew a step that does not "
         "read it";

  EXPECT_EQ(CountEntries(work), 2U)
      << "the working directory holds the design and the one program built, "
         "and nothing a run wrote";

  const std::size_t before_environment = CachedActions(store);
  const auto elsewhere = RunShellScript(
      std::format(
          "cd '{}' && LIBRARY_PATH=/nonexistent '{}' run {} design.sv",
          work.string(), lyra.string(), common));
  ASSERT_THAT(elsewhere, ExitedWithCode(0)) << elsewhere.stderr_text;
  EXPECT_EQ(CachedActions(store), before_environment + 1)
      << "looking for libraries elsewhere performed anew other than the link";

  std::vector<std::filesystem::path> records;
  for (const auto& entry : std::filesystem::directory_iterator(store / "ac")) {
    records.push_back(entry.path());
  }
  ASSERT_FALSE(records.empty());
  const std::string one_output = ReadWholeFile(records.front());
  for (const std::filesystem::path& record : records) {
    WriteFile(record, one_output);
  }
  const auto misled = RunLyraFrom(
      lyra, work,
      std::format(
          "run --verify-cache {} --stats-file '{}' design.sv", common,
          (*tmp_or / "misled.json").string()));
  EXPECT_THAT(misled, ExitedWithCode(Ne(0)));
  EXPECT_THAT(
      misled.stderr_text, HasSubstr("other than what performing it makes now"));
  // A build that stopped on what it was told to verify stored nothing, and
  // says so as it says of any build that failed.
  const nlohmann::json stopped = DesignCacheOf(*tmp_or / "misled.json");
  EXPECT_EQ(stopped.value("stored", true), false) << stopped.dump();
  EXPECT_EQ(stopped.value("not_stored_reason", ""), "build_failed")
      << stopped.dump();

  auto cleared = RunLyraFrom(
      lyra, work, std::format("cache clear --cache-dir '{}'", store.string()));
  ASSERT_THAT(cleared, ExitedWithCode(0)) << cleared.stderr_text;
  EXPECT_EQ(CachedActions(store), 0U);
  EXPECT_EQ(CountEntries(store / "cas"), 0U);
  EXPECT_EQ(CountEntries(store / "observed"), 0U)
      << "clearing the store left a place for a build's observed inputs";
  const auto held = RunChildProcess(work / "Test", {});
  EXPECT_THAT(held, ExitedWithCode(0)) << held.stderr_text;
  EXPECT_NE(held.stdout_text.find("value=1"), std::string::npos)
      << "stdout: " << held.stdout_text;

  auto after_clear = RunLyraFrom(lyra, work, "run " + common + " design.sv");
  ASSERT_THAT(after_clear, ExitedWithCode(0)) << after_clear.stderr_text;
  EXPECT_NE(after_clear.stdout_text.find("value=2"), std::string::npos)
      << "stdout: " << after_clear.stdout_text;

  const auto into_directory = RunLyraFrom(
      lyra, work,
      std::format("build {} -o '{}' design.sv", common, store.string()));
  EXPECT_THAT(into_directory, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      into_directory.stderr_text.find("is a directory"), std::string::npos)
      << into_directory.stderr_text;
}

// A body's code is compiled under the LIR it was lowered to, and the entry a
// program starts at under what it holds, so a build finds either kept before it
// makes an LLVM module. The identifier of a local or of an argument is read by
// no program, so a body where one is renamed is lowered again to the LIR it
// had, and the build makes no module at all. Where a statement lies is part of
// the code only of a program built for a debugger, and a library's notices are
// part of the entry alone.
TEST(LyraBuild, WhatIsKeptIsFoundBeforeAModuleIsMade) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  lyra::test::WriteNotedProject(*tmp_or);
  const auto project = *tmp_or / "top";
  const auto write_design = [&](std::string_view before, std::string_view local,
                                std::string_view formal = "v") {
    WriteFile(
        project / "top.sv", std::format(
                                "{0}module Top;\n"
                                "  function automatic int f(int {2});\n"
                                "    int {1};\n"
                                "    {1} = {2} + 1;\n"
                                "    return {1} * 2;\n"
                                "  endfunction\n"
                                "  noted_cell n ();\n"
                                "  initial $display(\"%0d\", f(3));\n"
                                "endmodule\n",
                                before, local, formal));
  };
  // How many modules a build made, checking what it took from the cache
  // against making all of it again.
  const auto modules_made = [&](std::string_view how, std::string_view after) {
    const auto stats = *tmp_or / "stats.json";
    const auto ran = RunLyraFrom(
        lyra, project,
        std::format(
            "run --backend llvm --cache-dir ../store --stats-file '{}' {}",
            stats.string(), how));
    EXPECT_THAT(ran, ExitedWithCode(0)) << after << ": " << ran.stderr_text;
    EXPECT_EQ(ran.stdout_text, "8\n") << after;
    const auto made = ReadJson(stats).at("work").value("llvm.modules", 0);
    const auto verified = RunLyraFrom(
        lyra, project,
        std::format(
            "run --verify-cache --backend llvm --cache-dir ../store {}", how));
    EXPECT_THAT(verified, ExitedWithCode(0))
        << after << ": " << verified.stderr_text;
    return made;
  };

  write_design("", "count");
  const int first = modules_made("", "first");
  EXPECT_GT(first, 0);
  EXPECT_EQ(modules_made("--sanitize address", "first sanitized"), first);
  write_design("", "total");
  EXPECT_EQ(modules_made("", "a local renamed"), 0);
  write_design("", "total", "given");
  EXPECT_EQ(modules_made("", "an argument renamed"), 0);
  // The module holding where the body's statements lie.
  write_design("\n", "total");
  EXPECT_EQ(modules_made("", "the text moved"), 1);

  EXPECT_GT(modules_made("-g", "first for a debugger"), 0);
  // The body's code and where its statements lie, and the design root, whose
  // source is where the top is declared.
  write_design("\n\n", "total");
  EXPECT_EQ(modules_made("-g", "the text moved, for a debugger"), 3);
  write_design("\n\n", "count");
  EXPECT_EQ(modules_made("-g", "a local renamed, for a debugger"), 0);

  WriteFile(project / "LICENSE", "another license\n");
  EXPECT_EQ(modules_made("-g", "another notice"), 1);
}

// Bytes a disk lost under the cache fail no build: whatever a build takes from
// the cache is made again where its file no longer holds what was kept, and is
// kept anew, so the build after takes it. A program optimized at the link takes
// each module's compile from there besides.
TEST(LyraBuild, ADamagedCacheIsMadeAnew) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  for (const std::string_view how : {"-O0", "-O2 --lto"}) {
    auto tmp_or = MakeScratchDir();
    ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
    const auto store = *tmp_or / "store";
    WriteTrivialSource(*tmp_or / "design.sv");
    const std::string run = std::format(
        "run --backend llvm {} --cache-dir '{}' design.sv", how,
        store.string());
    const auto first = RunLyraFrom(lyra, *tmp_or, run);
    ASSERT_THAT(first, ExitedWithCode(0)) << how << first.stderr_text;
    const std::size_t actions = CachedActions(store);

    for (const auto& entry :
         std::filesystem::directory_iterator(store / "cas")) {
      WriteFile(entry.path(), std::string(entry.file_size(), '\0'));
    }
    for (const std::string_view build : {"finding it damaged", "after that"}) {
      const auto ran = RunLyraFrom(lyra, *tmp_or, run);
      EXPECT_THAT(ran, ExitedWithCode(0))
          << how << ", " << build << ": " << ran.stderr_text;
      EXPECT_EQ(ran.stdout_text, first.stdout_text) << how << ", " << build;
    }
    EXPECT_EQ(CachedActions(store), actions) << how;
  }
}

// What one build of the compiler made is no answer for another, even one
// embedding the same release of LLVM: each performs every step of its own,
// each module's compile at the link among them.
TEST(LyraBuild, AnotherCompilerTakesNothingOfThisOnes) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto store = *tmp_or / "store";
  WriteTrivialSource(*tmp_or / "design.sv");
  const auto other = *tmp_or / "lyra";
  std::filesystem::copy_file(lyra, other);

  // The copy is started under the first one's name, which is what finds the
  // runtime library shipped beside it.
  const auto build_with = [&](const std::filesystem::path& compiler) {
    const auto ran = RunShellScript(
        std::format(
            "cd '{}' && exec bash -c 'exec -a \"$0\" \"$@\"' '{}' '{}' run "
            "--backend llvm -O2 --lto --cache-dir '{}' design.sv",
            tmp_or->string(), std::filesystem::absolute(lyra).string(),
            compiler.string(), store.string()));
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stderr_text;
  };
  build_with(std::filesystem::absolute(lyra));
  const std::size_t of_the_first = CachedActions(store);
  build_with(other);
  EXPECT_EQ(CachedActions(store), 2 * of_the_first);
}

// How large the cache may grow is the cache's own to hold, so it is one number
// for every project using it: `cache limit` sets it and removes at once what is
// past it, `cache show` says it beside what the cache holds, and clearing the
// cache leaves it set.
TEST(LyraCache, ItsLimitIsSetAndShown) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto store = *tmp_or / "store";
  const auto cache = [&](std::string_view command) {
    return RunLyraFrom(
        lyra, *tmp_or,
        std::format("cache {} --cache-dir '{}'", command, store.string()));
  };
  const auto says = [&](std::string_view command, std::string_view expected) {
    const auto said = cache(command);
    EXPECT_THAT(said, ExitedWithCode(0)) << command << said.stderr_text;
    EXPECT_THAT(said.stdout_text, HasSubstr(std::string(expected))) << command;
  };

  says("show", "holds 0.0 KiB; past 10.0 GiB, ");
  EXPECT_FALSE(std::filesystem::exists(store))
      << "asking what a cache holds made it";

  // A hole of that size, which takes no room on the disk.
  const auto unused = store / "cas" / "unused";
  std::filesystem::create_directories(unused.parent_path());
  WriteFile(unused, "");
  std::filesystem::resize_file(unused, std::uintmax_t{3} << 30);
  std::filesystem::last_write_time(
      unused,
      std::filesystem::file_time_type::clock::now() - std::chrono::hours{3});
  says("limit 50GiB", "holds 3.0 GiB; past 50.0 GiB, ");
  says("show", "holds 3.0 GiB; past 50.0 GiB, ");
  says("limit 1536MiB", "holds 0.0 KiB; past 1.5 GiB, ");
  EXPECT_FALSE(std::filesystem::exists(unused));
  says("clear", "cleared 0 cached files");
  says("show", "; past 1.5 GiB, ");

  for (const std::string_view size :
       {"5", "5GB", "GiB", "0GiB", "1.5GiB", "5GiB5", "99999999999TiB",
        "99999999999999999999GiB"}) {
    const auto refused = cache(std::format("limit {}", size));
    EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << size;
    EXPECT_THAT(
        refused.stderr_text,
        HasSubstr(
            std::format(
                "error: '{}' given to 'cache limit' is not a size", size)));
  }
  for (const std::string_view none_or_two : {"limit", "limit 1GiB 2GiB"}) {
    const auto refused = cache(none_or_two);
    EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << none_or_two;
    EXPECT_THAT(
        refused.stderr_text,
        HasSubstr("error: 'cache limit' takes one size\n"));
  }
  says("show", "; past 1.5 GiB, ");
}

// Building programs pushes no compiled unit out of the cache: one allowed less
// than the size of a single program, but enough for what every design compiles
// to, still holds all of that after a trim, so building each design again
// compiles nothing.
TEST(LyraCache, BuiltProgramsPushOutNoCompiledUnit) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto store = *tmp_or / "store";
  const std::vector<std::string> designs = {"first", "second", "third"};
  const auto hits_when_built = [&](const std::string& design) {
    const auto built = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend llvm --cache-dir store --stats-file stats.json "
            "-o {0} {0}.sv",
            design));
    EXPECT_THAT(built, ExitedWithCode(0)) << design << built.stderr_text;
    return DesignCacheOf(*tmp_or / "stats.json").value("hit", false);
  };
  for (const std::string& design : designs) {
    WriteFile(
        *tmp_or / (design + ".sv"),
        std::format(
            "module Test;\n  initial $display(\"{}\");\nendmodule\n", design));
    EXPECT_FALSE(hits_when_built(design)) << design;
  }

  // Everything was last used hours ago, in the order it was used, so nothing is
  // held back from the trim as being in use.
  for (const auto& entry :
       std::filesystem::recursive_directory_iterator(store)) {
    if (entry.is_regular_file()) {
      std::filesystem::last_write_time(
          entry.path(), entry.last_write_time() - std::chrono::hours{3});
    }
  }
  constexpr std::uintmax_t kLimit = std::uintmax_t{4} << 20;
  EXPECT_GT(std::filesystem::file_size(*tmp_or / "first"), kLimit);
  const auto limited =
      RunLyraFrom(lyra, *tmp_or, "cache limit 4MiB --cache-dir store");
  EXPECT_THAT(limited, ExitedWithCode(0)) << limited.stderr_text;
  for (const std::string& design : designs) {
    EXPECT_TRUE(hits_when_built(design)) << design;
  }
}

// A build that found a cache entry it could not use says so -- the inputs it
// is filed under no longer read back, or the read they name is no longer
// whole in the store -- reads the design again, and stores it whole in its
// place, so the next build hits. A build whose read the store would not take
// says that too, and the next build finds nothing cached for it.
TEST(LyraBuild, ABuildSaysWhyTheDesignCacheMissedOrWasNotStored) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto work = *tmp_or / "work";
  const auto store = *tmp_or / "store";
  const auto stats = *tmp_or / "stats.json";
  const auto write_design = [&](int value) {
    WriteFile(
        work / "design.sv",
        std::format(
            "module Test;\n  initial $display(\"value=%0d\", {});\nendmodule\n",
            value));
  };
  // The design cache record of a run that printed `value=<value>`.
  const auto run = [&](int value, std::string_view after) {
    std::filesystem::remove(stats);
    const auto ran = RunLyraFrom(
        lyra, work,
        std::format(
            "run --backend llvm --cache-dir '{}' --stats-file '{}' design.sv",
            store.string(), stats.string()));
    EXPECT_THAT(ran, ExitedWithCode(0)) << after << ": " << ran.stderr_text;
    EXPECT_THAT(ran.stdout_text, HasSubstr(std::format("value={}", value)))
        << after;
    return DesignCacheOf(stats);
  };
  const auto expect = [](const nlohmann::json& cache, std::string_view key,
                         std::string_view value, std::string_view after) {
    EXPECT_EQ(cache.value(std::string(key), std::string()), value)
        << after << ": " << cache.dump();
  };
  // Every entry of the directory `dir` of the store.
  const auto entries_of = [&](std::string_view dir) {
    std::vector<std::filesystem::path> found;
    for (const auto& entry :
         std::filesystem::recursive_directory_iterator(store / dir)) {
      if (entry.is_regular_file()) {
        found.push_back(entry.path());
      }
    }
    return found;
  };

  write_design(1);
  const nlohmann::json first = run(1, "first");
  expect(first, "miss_reason", "not_cached", "first");
  EXPECT_EQ(first.value("stored", false), true) << first.dump();
  EXPECT_EQ(run(1, "again").value("hit", false), true);

  for (const std::filesystem::path& inputs : entries_of("observed")) {
    WriteFile(inputs, "not a set of inputs");
  }
  const nlohmann::json damaged = run(1, "inputs that do not read back");
  expect(
      damaged, "miss_reason", "corrupted_cache_entry",
      "inputs that do not read back");
  EXPECT_EQ(damaged.value("stored", false), true) << damaged.dump();
  EXPECT_EQ(run(1, "the inputs stored again").value("hit", false), true);

  for (const std::filesystem::path& content : entries_of("cas")) {
    std::filesystem::remove(content);
  }
  expect(
      run(1, "a read no longer whole"), "miss_reason", "corrupted_cache_entry",
      "a read no longer whole");
  EXPECT_EQ(run(1, "whole again").value("hit", false), true);

  // A file where the store keeps a build's sets of inputs refuses every write
  // there, whoever runs the build.
  std::vector<std::filesystem::path> names;
  for (const auto& name :
       std::filesystem::directory_iterator(store / "observed")) {
    names.push_back(name.path());
  }
  for (const std::filesystem::path& name : names) {
    std::filesystem::remove_all(name);
    WriteFile(name, "not a directory");
  }
  write_design(2);
  const nlohmann::json refused = run(2, "a store refusing the inputs");
  EXPECT_EQ(refused.value("stored", true), false) << refused.dump();
  expect(
      refused, "not_stored_reason", "write_failed",
      "a store refusing the inputs");
  EXPECT_EQ(run(2, "after the refusal").value("hit", true), false);
}

// An option that changes which files a build reads names another build, even
// where everything the first build read is unchanged: told to search another
// directory for an included file, the build reads the file found there, never
// what was kept from the file the first found.
TEST(LyraBuild, AnotherIncludeDirectoryIsAnotherBuild) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto work = *tmp_or / "work";
  for (const auto& [directory, width] :
       {std::pair{"a", 4}, std::pair{"b", 8}}) {
    std::filesystem::create_directories(work / directory);
    std::ofstream(work / directory / "defs.svh")
        << std::format("`define WIDTH {}\n", width);
  }
  std::ofstream(work / "design.sv")
      << "`include \"defs.svh\"\n"
      << "module Test;\n"
      << "  initial $display(\"width=%0d\", `WIDTH);\n"
      << "endmodule\n";
  const std::string common = std::format(
      "run --backend llvm --cache-dir '{}'", (*tmp_or / "store").string());

  const auto from_a = RunLyraFrom(lyra, work, common + " -I a design.sv");
  ASSERT_THAT(from_a, ExitedWithCode(0)) << from_a.stderr_text;
  EXPECT_THAT(from_a.stdout_text, HasSubstr("width=4"));

  const auto from_b = RunLyraFrom(lyra, work, common + " -I b design.sv");
  ASSERT_THAT(from_b, ExitedWithCode(0)) << from_b.stderr_text;
  EXPECT_THAT(from_b.stdout_text, HasSubstr("width=8"))
      << "a build searching another directory took what was kept for the "
         "first";
}

// A build names a source inside the project by its path from the directory of
// the manifest declaring the design, and one outside it by its absolute path,
// so the project moved elsewhere whole, with the library it depends on, makes
// again only the unit naming a source outside it: the library's.
TEST(LyraBuild, AProjectMovedWholeMakesAgainOnlyWhatNamesASourceOutsideIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto root = std::filesystem::weakly_canonical(*tmp_or);
  const auto project = root / "project";
  const auto prim = root / "prim";
  WriteProjectNamingItsFiles(project, prim);
  const auto store = root / "store";

  const auto built = RunLyraFrom(
      lyra, project,
      std::format("run --backend llvm --cache-dir '{}'", store.string()));
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;

  const auto moved = root / "moved";
  std::filesystem::create_directories(moved);
  std::filesystem::copy(
      project, moved / "project", std::filesystem::copy_options::recursive);
  std::filesystem::copy(
      prim, moved / "prim", std::filesystem::copy_options::recursive);
  const auto stats = root / "moved.json";
  const auto run = RunLyraFrom(
      lyra, moved / "project",
      std::format(
          "run --backend llvm --cache-dir '{}' --stats-file '{}'",
          store.string(), stats.string()));
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  const nlohmann::json report = ReadJson(stats);
  ASSERT_FALSE(report.is_discarded()) << "the run wrote no report of itself";
  std::set<std::string> made_again;
  for (const nlohmann::json& body : report.at("bodies")) {
    for (const nlohmann::json& artifact : body.at("artifacts")) {
      if (artifact.at("made").get<bool>()) {
        made_again.insert(body.at("definition").get<std::string>());
      }
    }
  }
  EXPECT_EQ(made_again, std::set<std::string>{"stage"})
      << "moving the project with its dependency made again a body of a "
         "definition other than the dependency's, the one definition that "
         "names a source outside the project";
}

// A command leaves behind what it was asked for and nothing else. What a build
// makes on the way to the program goes when the command does, and the store in
// the user's cache directory appears only for a command that builds.
TEST(LyraCommandLine, LeavesBehindOnlyWhatItWasAskedFor) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto work = *tmp_or / "work";
  const auto temporary = *tmp_or / "temporary";
  const auto cache_home = *tmp_or / "cache";
  std::filesystem::create_directories(work);
  std::filesystem::create_directories(temporary);
  std::filesystem::create_directories(cache_home);
  WriteTrivialSource(work / "design.sv");

  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const auto run = [&](std::string_view args) {
    const std::vector<std::string> argv = {
        "-c",
        std::format(
            "cd '{}' && TMPDIR='{}' XDG_CACHE_HOME='{}' '{}' {}", work.string(),
            temporary.string(), cache_home.string(), lyra.string(), args)};
    return RunChildProcess(*sh_or, argv);
  };
  const auto store = cache_home / "lyra";

  const auto checked = run("check design.sv");
  ASSERT_THAT(checked, ExitedWithCode(0)) << checked.stderr_text;
  EXPECT_FALSE(std::filesystem::exists(store))
      << "a command that keeps nothing created the store";

  const auto ran = run("run --backend llvm design.sv");
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stderr_text;
  EXPECT_EQ(CountEntries(temporary), 0U)
      << "a run left what it built in the temporary directory";
  EXPECT_EQ(CachedActions(store), kActionsMakingOneModule + 2)
      << "what the run built, each step, the link and the whole, is kept in "
         "the "
         "user's cache directory";

  const auto built = run("build --backend llvm -o program design.sv");
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  EXPECT_EQ(CountEntries(temporary), 0U)
      << "a build left what it built in the temporary directory";
  EXPECT_TRUE(std::filesystem::is_regular_file(work / "program"));
}

// Every place an invocation names as something to write -- a file, or the store
// a build keeps what it builds in -- is found unwritable before the design is
// read, so the refusal costs nothing. The design here does not elaborate, and
// the place named sits under a regular file, which no permission makes
// writable: a command that read the design first would report the design. A
// directory that is only missing is made.
TEST(LyraCommandLine, RefusesAPlaceItCannotWriteBeforeReadingTheDesign) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto broken = *tmp_or / "broken.sv";
  std::ofstream(broken) << "module Test;\n  Missing u ();\nendmodule\n";
  const auto a_file = *tmp_or / "a_file";
  std::ofstream(a_file) << "held\n";
  const std::string under_a_file = (a_file / "named").string();
  const std::string writable = (*tmp_or / "program").string();

  const std::vector<std::vector<std::string>> named = {
      {"build", "--backend", "llvm", "-o", under_a_file},
      {"emit", "cpp", "-o", under_a_file},
      {"build", "--backend", "llvm", "-o", writable, "--time-trace",
       under_a_file},
      {"build", "--backend", "llvm", "-o", writable, "--stats-file",
       under_a_file},
      {"build", "--backend", "llvm", "-o", writable, "--cache-dir",
       under_a_file},
      {"run", "--backend", "llvm", "--cache-dir", under_a_file},
      {"check", "--time-trace", under_a_file}};
  for (std::vector<std::string> args : named) {
    const std::string label = std::format("{} ... {}", args[0], args.back());
    args.push_back(broken.string());
    const auto refused = RunChildProcess(lyra, args);
    EXPECT_THAT(refused, ExitedWithCode(1)) << label;
    EXPECT_NE(refused.stderr_text.find(under_a_file), std::string::npos)
        << label << ": " << refused.stderr_text;
    EXPECT_EQ(refused.stderr_text.find("Missing"), std::string::npos)
        << label << ": the design was read first: " << refused.stderr_text;
  }
  EXPECT_EQ(ReadWholeFile(a_file), "held\n");

  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto made = *tmp_or / "made" / "on" / "the" / "way";
  const std::vector<std::string> args = {
      "build",
      "--backend",
      "llvm",
      "--top",
      "Test",
      "-o",
      (made / "program").string(),
      "--time-trace",
      (made / "traces" / "trace.json").string(),
      "--stats-file",
      (made / "numbers" / "stats.json").string(),
      "--cache-dir",
      (*tmp_or / "cache").string(),
      src.string()};
  const auto built = RunChildProcess(lyra, args);
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  EXPECT_TRUE(std::filesystem::is_regular_file(made / "program"));
  EXPECT_FALSE(ReadJson(made / "traces" / "trace.json").is_discarded());
  EXPECT_FALSE(ReadJson(made / "numbers" / "stats.json").is_discarded());
  EXPECT_EQ(CountEntries(made), 3U)
      << "something besides the three files named was left beside them";
}

// A command never writes over a file it was given to read, whichever option
// names the file to write, whatever name each is reached by, and whether the
// command line or a `lyra.toml` gave it.
TEST(LyraCommandLine, WritesOverNoInput) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();

  // Each command, and what its refusal says, where `{0}` is the directory the
  // files lie in: an option's file is named by the path it resolves to.
  const std::string build = "build --cache-dir store ";
  const std::vector<std::pair<std::string, std::string>> refused = {
      {build + "--time-trace design.sv", "no input files"},
      {build + "--stats-file design.sv --dpi-link absent.cpp design.sv",
       "absent.cpp"},
      {build + "-o project/lyra.toml --config project/lyra.toml",
       "'-o' would write over '{0}/project/lyra.toml'"},
      {build + "-o design.sv design.sv",
       "'-o' would write over '{0}/design.sv'"},
      {build + "-o link.sv design.sv", "'-o' would write over '{0}/design.sv'"},
      {build + "-o design.sv link.sv", "'-o' would write over '{0}/design.sv'"},
      {build + "-o design.sv -f files.f",
       "'-o' would write over '{0}/design.sv'"},
      {build + "-o main.cpp --dpi-link main.cpp design.sv",
       "'-o' would write over '{0}/main.cpp'"},
      {build + "--config project/lyra.toml -o design.sv",
       "'-o' would write over '{0}/design.sv'"},
      {build + "--stats-file main.cpp --dpi-link main.cpp design.sv",
       "'--stats-file' would write over '{0}/main.cpp'"},
      {"run --cache-dir store --time-trace link.sv design.sv",
       "'--time-trace' would write over '{0}/design.sv'"},
      {"check --time-trace design.sv --config project/lyra.toml",
       "'--time-trace' would write over '{0}/design.sv'"},
      {"dump hir --stats-file design.sv --time-trace trace.json design.sv",
       "'--stats-file' would write over '{0}/design.sv'"},
      {build + "Top",
       "the program, named after the design, would write over 'Top'"},
      {"emit cpp -o . --dpi-link main.cpp design.sv", "over '{0}/main.cpp'"}};
  for (const auto& [command, says] : refused) {
    auto tmp_or = MakeScratchDir();
    ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
    const std::string design = "module Top;\nendmodule\n";
    const std::map<std::string, std::string> files = {
        {"design.sv", design},
        {"Top", design},
        {"files.f", "design.sv\n"},
        {"main.cpp", "extern \"C\" int foreign() { return 7; }\n"},
        {"project/lyra.toml",
         "[library]\nname = \"p\"\nfiles = [\"../design.sv\"]\n"}};
    for (const auto& [name, text] : files) {
      WriteFile(*tmp_or / name, text);
    }
    std::filesystem::create_symlink("design.sv", *tmp_or / "link.sv");
    const std::size_t entries = CountEntries(*tmp_or);

    const auto ran = RunLyraFrom(lyra, *tmp_or, command);
    EXPECT_THAT(ran, ExitedWithCode(1)) << command;
    const std::string dir = tmp_or->string();
    EXPECT_THAT(
        ran.stderr_text,
        testing::HasSubstr(std::vformat(says, std::make_format_args(dir))))
        << command;
    EXPECT_EQ(ran.stdout_text, "") << command;
    // Compared here and not by the matcher, which would print the program
    // written over the file.
    for (const auto& [name, text] : files) {
      EXPECT_TRUE(ReadWholeFile(*tmp_or / name) == text)
          << command << ": '" << name << "' was written over";
    }
    EXPECT_TRUE(std::filesystem::is_symlink(*tmp_or / "link.sv")) << command;
    std::filesystem::remove_all(*tmp_or / "store");
    EXPECT_EQ(CountEntries(*tmp_or), entries)
        << command << ": something was left beside the files";
  }
}

// What an earlier run wrote is written again, by a build that reads the design
// and by one that takes what an earlier build read, and a file that is no input
// is replaced whatever it holds.
TEST(LyraCommandLine, WritesAgainWhatAnEarlierRunWrote) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteTrivialSource(*tmp_or / "test.sv");
  const std::string command =
      "build --cache-dir store --time-trace trace.json --stats-file stats.json "
      "test.sv";
  const auto program = *tmp_or / "Test";
  // The first build finds files that hold something else, the second what the
  // first wrote, its program grown by a byte so that writing it again shows.
  WriteFile(program, "notes\n");
  WriteFile(*tmp_or / "trace.json", "notes\n");
  WriteFile(*tmp_or / "stats.json", "notes\n");
  for (const bool built : {false, true}) {
    const std::string_view build = built ? "second" : "first";
    const std::string held = ReadWholeFile(program) + "\n";
    if (built) {
      WriteFile(program, held);
    }
    const auto ran = RunLyraFrom(lyra, *tmp_or, command);
    EXPECT_THAT(ran, ExitedWithCode(0)) << build << ": " << ran.stderr_text;
    EXPECT_TRUE(ReadJson(*tmp_or / "trace.json").contains("traceEvents"))
        << build;
    EXPECT_EQ(DesignCacheOf(*tmp_or / "stats.json").value("hit", !built), built)
        << build;
    EXPECT_FALSE(ReadWholeFile(program).empty()) << build;
    EXPECT_TRUE(ReadWholeFile(program) != held) << build;
  }
}

// How many operations of arrays the unit `Test` of a design has built for it.
auto ArrayOperationsBuiltFor(const std::string& design) -> std::uint64_t {
  const auto lyra = ResolveLyra();
  auto tmp_or = MakeScratchDir();
  EXPECT_TRUE(tmp_or.has_value());
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << design;
  const auto stats_path = *tmp_or / "stats.json";
  const std::vector<std::string> args = {
      "build",
      "--backend",
      "llvm",
      "--top",
      "Test",
      "-o",
      (*tmp_or / "program").string(),
      "--cache-dir",
      (*tmp_or / "cache").string(),
      "--stats-file",
      stats_path.string(),
      src.string()};
  const auto built = RunChildProcess(lyra, args);
  EXPECT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  std::uint64_t operations = 0;
  for (const nlohmann::json& body : ReadJson(stats_path).at("bodies")) {
    if (body.at("definition") != "Test") continue;
    operations += body.at("counts")
                      .at("lir")
                      .at("type operations of arrays")
                      .get<std::uint64_t>();
  }
  return operations;
}

// An array only held asks whether a write changed it and how one starts, and
// nothing that compares or streams it, whether it lies in a variable's cell or,
// too large for a frame, through an owning pointer. Comparing one is what asks
// for the rest.
TEST(LyraBuild, AnArrayOnlyHeldHasNoComparisonOrStreamBuilt) {
  const std::uint64_t none =
      ArrayOperationsBuiltFor("module Test; initial $display(1); endmodule\n");
  const std::uint64_t held = ArrayOperationsBuiltFor(
      "module Test; int a[4]; initial a[1] = 1; endmodule\n");
  EXPECT_EQ(held, none + 2);
  const std::uint64_t written_whole = ArrayOperationsBuiltFor(
      "module Test; int a[4]; int b[4]; initial a = b; endmodule\n");
  EXPECT_EQ(written_whole, none + 2);
  const std::uint64_t in_a_box = ArrayOperationsBuiltFor(
      "module Test; initial begin int a[1000000]; a[1] = 1; end endmodule\n");
  EXPECT_EQ(in_a_box, none + 2);
  const std::uint64_t compared = ArrayOperationsBuiltFor(
      "module Test; int a[4]; int b[4];\n"
      "  initial if (a == b) $display(1);\n"
      "endmodule\n");
  EXPECT_GT(compared, none + 2);
}

// A host compiler that says it started and then never finishes, so a build
// reaches the tool and stays there.
auto WriteCompilerThatNeverFinishes(
    const std::filesystem::path& path, const std::filesystem::path& started)
    -> void {
  std::ofstream(path) << "#!/bin/sh\n"
                      << "echo $$ > '" << started.string() << "'\n"
                      << "exec sleep 600\n";
  std::filesystem::permissions(
      path, std::filesystem::perms::owner_all,
      std::filesystem::perm_options::add);
}

// What a build that was ended from outside left, and whether the tool it had
// started was still running a few seconds on.
struct EndedBuild {
  conformance::framework::ProcessOutcome outcome;
  std::size_t left_in_temporary = 0;
  std::size_t left_beside_the_program = 0;
};

// Starts a build under `root` whose host compiler never finishes, sends the
// build `signal` once that compiler has started, and reports what is left. The
// shell says `build-ended-before-its-tool` where the build ended without
// starting the compiler, so nothing it left says anything about an ending, and
// `tool-left-running` where the compiler outlived the build by five seconds,
// which it then ends.
auto EndABuildAtItsTool(
    const std::filesystem::path& lyra, const std::filesystem::path& root,
    std::string_view signal) -> EndedBuild {
  const auto temporary = root / "temporary";
  const auto out = root / "out";
  const auto started = root / "started";
  const auto compiler = root / "never-finishes";
  std::filesystem::create_directories(temporary);
  std::filesystem::remove(started);
  WriteTrivialSource(root / "test.sv");
  WriteCompilerThatNeverFinishes(compiler, started);

  const std::string script = std::format(
      "TMPDIR='{0}' '{1}' build --rebuild --backend llvm --cxx '{2}' "
      "--cache-dir '{3}' --top Test -o '{4}' '{5}' &\n"
      "build=$!\n"
      "while [ ! -s '{6}' ] && kill -0 $build 2>/dev/null; do sleep 0.1; done\n"
      "[ -s '{6}' ] || echo build-ended-before-its-tool\n"
      "kill -{7} $build\n"
      "wait $build\n"
      "status=$?\n"
      "tool=$(cat '{6}')\n"
      "n=0\n"
      "while kill -0 $tool 2>/dev/null && [ $n -lt 50 ]; do\n"
      "  sleep 0.1; n=$((n+1))\n"
      "done\n"
      "if kill -0 $tool 2>/dev/null; then\n"
      "  echo tool-left-running; kill -KILL $tool\n"
      "fi\n"
      "exit $status\n",
      temporary.string(), lyra.string(), compiler.string(),
      (root / "cache").string(), (out / "program").string(),
      (root / "test.sv").string(), started.string(), signal);
  EndedBuild ended{
      .outcome = RunShellScript(script),
      .left_in_temporary = 0,
      .left_beside_the_program = 0};
  ended.left_in_temporary = CountEntries(temporary);
  ended.left_beside_the_program = CountEntries(out);
  return ended;
}

// A build asked to end takes what it made with it: the directory it built in,
// the file it had begun at the place named, and the tool it was waiting on. One
// that is killed outright has no turn to do so, and the next build removes the
// directory it left.
TEST(LyraBuild, ABuildThatIsEndedLeavesNothingItStarted) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  for (const std::string_view signal : {"TERM", "HUP"}) {
    SCOPED_TRACE(signal);
    const auto ended = EndABuildAtItsTool(lyra, *tmp_or / signal, signal);
    EXPECT_EQ(
        ended.outcome.stdout_text.find("build-ended-before-its-tool"),
        std::string::npos)
        << ended.outcome.stderr_text;
    EXPECT_THAT(ended.outcome, ExitedWithCode(Ne(0)))
        << ended.outcome.stderr_text;
    EXPECT_EQ(ended.left_in_temporary, 0U);
    EXPECT_EQ(ended.left_beside_the_program, 0U);
    EXPECT_EQ(
        ended.outcome.stdout_text.find("tool-left-running"), std::string::npos);
  }

  const auto root = *tmp_or / "KILL";
  const auto killed = EndABuildAtItsTool(lyra, root, "KILL");
  EXPECT_EQ(
      killed.outcome.stdout_text.find("build-ended-before-its-tool"),
      std::string::npos)
      << killed.outcome.stderr_text;
  EXPECT_EQ(killed.left_in_temporary, 1U)
      << "a build killed outright is expected to leave the directory it built "
         "in, which is what the next build is then seen to remove";

  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::vector<std::string> next = {
      "-c", std::format(
                "TMPDIR='{}' '{}' build --backend llvm --cache-dir '{}' --top "
                "Test -o '{}' '{}'",
                (root / "temporary").string(), lyra.string(),
                (root / "cache").string(), (root / "next").string(),
                (root / "test.sv").string())};
  const auto built = RunChildProcess(*sh_or, next);
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  EXPECT_EQ(CountEntries(root / "temporary"), 0U)
      << "the next build left the killed one's directory where it was";
}

// Foreign code may call an exported subroutine only from inside a call of a
// `context` import (LRM 35.5.3), and not once its execution thread is in the
// disabled state (LRM 35.9 item d); a call breaking either is an error the
// simulator reports, and the call runs nothing of the design. The thread is put
// in that state by a disable the export makes of the procedure the import call
// stands in. A call from a plain import is made to an export of a package and
// to one of a module; the foreign caller catches everything around each, so a
// report that left by unwinding through it would land there instead. The corpus
// cannot state this: the report ends the run in failure, and a case passes only
// on a zero exit status.
TEST(LyraRun, CallingInWhereNoExportMayBeReachedIsReportedAndRunsNothing) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "package P;\n"
      << "  export \"DPI-C\" function remembered;\n"
      << "  int remembered_calls;\n"
      << "  function int remembered();\n"
      << "    remembered_calls = remembered_calls + 1;\n"
      << "    return 4;\n"
      << "  endfunction\n"
      << "endpackage\n"
      << "module Test;\n"
      << "  import \"DPI-C\" context function int ask();\n"
      << "  import \"DPI-C\" function int ask_package_plainly();\n"
      << "  import \"DPI-C\" function int ask_module_plainly();\n"
      << "  export \"DPI-C\" function answer;\n"
      << "  export \"DPI-C\" function instance_answer;\n"
      << "  int entered;\n"
      << "  int instance_calls;\n"
      << "  function int answer();\n"
      << "    entered = entered + 1;\n"
      << "    disable asking;\n"
      << "    return 2;\n"
      << "  endfunction\n"
      << "  function int instance_answer();\n"
      << "    instance_calls = instance_calls + 1;\n"
      << "    return 5;\n"
      << "  endfunction\n"
      << "  initial begin : asking\n"
      << "    entered = 0;\n"
      << "    if ($test$plusargs(\"package\")) void'(ask_package_plainly());\n"
      << "    else if ($test$plusargs(\"module\")) "
         "void'(ask_module_plainly());\n"
      << "    else void'(ask());\n"
      << "  end\n"
      << "  final $display(\"entered=%0d remembered=%0d instance=%0d\",\n"
      << "                 entered, P::remembered_calls, instance_calls);\n"
      << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.cpp";
  std::ofstream(foreign)
      << "#include <cstdio>\n"
      << "#include \"dpi.h\"\n"
      << "extern \"C\" int32_t ask(void) {\n"
      << "  return answer() + answer();\n"
      << "}\n"
      << "template <class F> int32_t Guarded(F call) {\n"
      << "  try {\n"
      << "    return call();\n"
      << "  } catch (...) {\n"
      << "    std::printf(\"caught by the foreign caller\\n\");\n"
      << "    return -1;\n"
      << "  }\n"
      << "}\n"
      << "extern \"C\" int32_t ask_package_plainly(void) {\n"
      << "  return Guarded([] { return remembered(); });\n"
      << "}\n"
      << "extern \"C\" int32_t ask_module_plainly(void) {\n"
      << "  return Guarded([] { return instance_answer(); });\n"
      << "}\n";

  const std::vector<std::string> args = {
      "run",  "--backend",  "llvm",           "--top",
      "Test", "--dpi-link", foreign.string(), src.string()};
  {
    SCOPED_TRACE("after a disable");
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find("entered the disabled state"), std::string::npos)
        << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("entered=1"), std::string::npos)
        << "stdout: " << run.stdout_text;
  }
  for (const auto& [plusarg, ran_nothing] :
       {std::pair{"+package", "remembered=0"},
        std::pair{"+module", "instance=0"}}) {
    SCOPED_TRACE(plusarg);
    std::vector<std::string> plainly = args;
    plainly.insert(plainly.end(), {"--", plusarg});
    const auto run = RunChildProcess(lyra, plainly);
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << run.stdout_text << run.stderr_text;
    EXPECT_NE(run.stderr_text.find("not declared 'context'"), std::string::npos)
        << run.stderr_text;
    EXPECT_NE(run.stdout_text.find(ran_nothing), std::string::npos)
        << "stdout: " << run.stdout_text;
    EXPECT_EQ(
        run.stdout_text.find("caught by the foreign caller"), std::string::npos)
        << "stdout: " << run.stdout_text;
  }
}

// A frame of another language ends only by returning (LRM 35.9), so a design's
// run-time error raised below one stops where the foreign caller entered the
// design: it is reported once and ends the run. Nothing disabled the foreign
// caller, so it is not told it was and owes the protocol nothing: an exported
// function hands it back control, and an exported task does not hand it back
// at all, since the run ends around it. A foreign C++ caller that catches
// everything around the call is the sharpest witness, since anything that
// crossed would land in its handler instead of being reported. The error is
// raised at each depth an exported subroutine can hold it -- in its own body,
// in a function it calls, inside a named block that a `disable` names, in an
// export reached through a second foreign frame, and in an exported task --
// and a `$fatal`, which ends the run the same way, stands in the exported
// function itself. The corpus cannot state this: which way a run-time error
// ends the run is the tool's to choose, and the run has to fail.
TEST(LyraRun, AnErrorBelowAForeignCallerStopsWhereItEnteredTheDesign) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  import \"DPI-C\" context function int ask(input int depth);\n"
      << "  import \"DPI-C\" context function int relay();\n"
      << "  import \"DPI-C\" context task ask_task();\n"
      << "  export \"DPI-C\" function answer;\n"
      << "  export \"DPI-C\" function deeper;\n"
      << "  export \"DPI-C\" task work;\n"
      << "  int dyn[];\n"
      << "  int after;\n"
      << "  function automatic int grow(input int n);\n"
      << "    dyn = new[n];\n"
      << "    return dyn.size();\n"
      << "  endfunction\n"
      << "  function int deeper();\n"
      << "    dyn = new[-1];\n"
      << "    return 3;\n"
      << "  endfunction\n"
      << "  function int answer(input int depth);\n"
      << "    case (depth)\n"
      << "      1: dyn = new[-1];\n"
      << "      2: void'(grow(-1));\n"
      << "      3: begin : blk\n"
      << "        if (depth == 99) disable blk;\n"
      << "        dyn = new[-1];\n"
      << "      end\n"
      << "      4: void'(relay());\n"
      << "      6: $fatal(1, \"the export gives up\");\n"
      << "    endcase\n"
      << "    return 7;\n"
      << "  endfunction\n"
      << "  task work();\n"
      << "    dyn = new[-1];\n"
      << "  endtask\n"
      << "  initial begin\n"
      << "    int depth;\n"
      << "    after = 0;\n"
      << "    void'($value$plusargs(\"depth=%d\", depth));\n"
      << "    if (depth == 5) ask_task();\n"
      << "    else void'(ask(depth));\n"
      << "    after = 1;\n"
      << "  end\n"
      << "  final $display(\"after=%0d\", after);\n"
      << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.cpp";
  std::ofstream(foreign)
      << "#include <cstdio>\n"
      << "#include <svdpi.h>\n"
      << "#include \"dpi.h\"\n"
      << "static void settle(const char* who) {\n"
      << "  std::printf(\"%s regained control\\n\", who);\n"
      << "  if (svIsDisabledState() != 0) {\n"
      << "    std::printf(\"%s saw the disabled state\\n\", who);\n"
      << "    svAckDisabledState();\n"
      << "  }\n"
      << "}\n"
      << "extern \"C\" int32_t ask(int32_t depth) {\n"
      << "  int32_t got = -1;\n"
      << "  try {\n"
      << "    got = answer(depth);\n"
      << "  } catch (...) {\n"
      << "    std::printf(\"the foreign caller caught something\\n\");\n"
      << "  }\n"
      << "  settle(\"ask\");\n"
      << "  return got;\n"
      << "}\n"
      << "extern \"C\" int32_t relay(void) {\n"
      << "  int32_t got = -1;\n"
      << "  try {\n"
      << "    got = deeper();\n"
      << "  } catch (...) {\n"
      << "    std::printf(\"the foreign caller caught something\\n\");\n"
      << "  }\n"
      << "  settle(\"relay\");\n"
      << "  return got;\n"
      << "}\n"
      << "extern \"C\" int32_t ask_task(void) {\n"
      << "  int32_t answered = -1;\n"
      << "  try {\n"
      << "    answered = work();\n"
      << "  } catch (...) {\n"
      << "    std::printf(\"the foreign caller caught something\\n\");\n"
      << "  }\n"
      << "  std::printf(\"work answered %d\\n\", answered);\n"
      << "  settle(\"ask_task\");\n"
      << "  return 1;\n"
      << "}\n";

  for (const int depth : {1, 2, 3, 4, 5, 6}) {
    SCOPED_TRACE(std::format("+depth={}", depth));
    const std::vector<std::string> args = {
        "run",
        "--backend",
        "llvm",
        "--top",
        "Test",
        "--dpi-link",
        foreign.string(),
        src.string(),
        "--",
        std::format("+depth={}", depth)};
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << run.stdout_text << run.stderr_text;
    const std::string_view reported =
        depth == 6 ? "the export gives up"
                   : "a dynamic array's new[] is negative";
    EXPECT_EQ(CountOccurrences(run.stderr_text, reported), 1U)
        << run.stderr_text;
    EXPECT_EQ(run.stderr_text.find("disabled state"), std::string::npos)
        << run.stderr_text;
    EXPECT_EQ(
        run.stdout_text.find("the foreign caller caught something"),
        std::string::npos)
        << run.stdout_text;
    EXPECT_EQ(run.stdout_text.find("saw the disabled state"), std::string::npos)
        << run.stdout_text;
    if (depth == 5) {
      EXPECT_EQ(run.stdout_text.find("regained control"), std::string::npos)
          << run.stdout_text;
      EXPECT_EQ(run.stdout_text.find("work answered"), std::string::npos)
          << run.stdout_text;
    } else {
      EXPECT_NE(run.stdout_text.find("ask regained control"), std::string::npos)
          << run.stdout_text;
    }
    if (depth == 4) {
      EXPECT_NE(
          run.stdout_text.find("relay regained control"), std::string::npos)
          << run.stdout_text;
    }
    EXPECT_NE(run.stdout_text.find("after=0"), std::string::npos)
        << run.stdout_text;
  }
}

// LRM 35.9 names the disabled state for a `disable`, and LRM 9.7 counts a
// `kill` with a disable: both forcibly terminate the process while the run goes
// on, so the foreign frames beneath it have to return for the run to go on
// past it. So Lyra tells the foreign side the same thing: the exported task it
// was inside answers 1. A conforming tool may answer 0, which is why this is
// Lyra's own answer and not the corpus's.
TEST(LyraRun, AKilledProcessTellsItsForeignFramesTheyWereDisabled) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  import \"DPI-C\" context task advance();\n"
                     << "  export \"DPI-C\" task step;\n"
                     << "  task step();\n"
                     << "    #10;\n"
                     << "  endtask\n"
                     << "  initial begin\n"
                     << "    process branch;\n"
                     << "    fork\n"
                     << "      begin\n"
                     << "        branch = process::self();\n"
                     << "        advance();\n"
                     << "      end\n"
                     << "    join_none\n"
                     << "    #5;\n"
                     << "    branch.kill();\n"
                     << "  end\n"
                     << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign) << "#include <stdio.h>\n"
                         << "#include \"dpi.h\"\n"
                         << "int32_t advance(void) {\n"
                         << "  int32_t answered = step();\n"
                         << "  printf(\"step answered %d\\n\", answered);\n"
                         << "  return answered;\n"
                         << "}\n";

  const std::vector<std::string> args = {
      "run",  "--backend",  "llvm",           "--top",
      "Test", "--dpi-link", foreign.string(), src.string()};
  const auto run = RunChildProcess(lyra, args);
  EXPECT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("step answered 1"), std::string::npos)
      << run.stdout_text;
}

// Every detail the trace's spans of one name carry, for each name.
auto SpanDetails(const nlohmann::json& trace)
    -> std::map<std::string, std::set<std::string>> {
  std::map<std::string, std::set<std::string>> details;
  for (const nlohmann::json& event : trace.at("traceEvents")) {
    if (event.value("ph", "") != "X") {
      continue;
    }
    std::set<std::string>& of_name = details[event.at("name")];
    if (event.contains("args") && event.at("args").contains("detail")) {
      of_name.insert(event.at("args").at("detail").get<std::string>());
    }
  }
  return details;
}

// The units `bodies` belong to. A body is named by its unit and the digest of
// its code, joined by a character no simple identifier holds (LRM 5.6), so the
// last one ends the unit's name even where an escaped identifier holds it; the
// design root's one body is named by its unit alone.
auto UnitsOfBodies(const std::set<std::string>& bodies)
    -> std::set<std::string> {
  std::set<std::string> units;
  for (const std::string& body : bodies) {
    units.insert(body.substr(0, body.rfind('#')));
  }
  return units;
}

// A design of two units, one of which a generate loop instantiates twice.
auto WriteTwoUnitDesign(const std::filesystem::path& path) -> void {
  std::ofstream(path) << "module Leaf (input logic a, output logic y);\n"
                      << "  assign y = ~a;\n"
                      << "endmodule\n"
                      << "module Test;\n"
                      << "  logic [1:0] a;\n"
                      << "  logic [1:0] y;\n"
                      << "  for (genvar i = 0; i < 2; i++) begin : g\n"
                      << "    Leaf u (.a(a[i]), .y(y[i]));\n"
                      << "  end\n"
                      << "  initial begin\n"
                      << "    a = 2'b01;\n"
                      << "    #1 $display(\"y=%b\", y);\n"
                      << "  end\n"
                      << "endmodule\n";
}

// A run asked to report on itself writes two files. The trace says where the
// time went: a span per stage, per unit within each stage a unit passes
// through, and per scope a unit lowers. The statistics hold what a span
// cannot: each stage's peak memory, what each unit left behind and whether
// this run made it or took it from the store, how often each kind of work
// ran, and how long each tool the build ran took. Building the design again
// after a comment is added at its end reads the design, and takes every
// body's lowering and every object from the store, so no body is lowered past
// HIR, no unit is made and only the link is spawned. Building it a third time
// unchanged takes what reading the design made too, and the reports it writes
// over the second's are of that run, which only linked.
TEST(LyraBuild, ARunReportsWhereItsCostWent) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTwoUnitDesign(src);

  const auto build_args = [&](std::string_view build) {
    return std::vector<std::string>{
        "build",
        "--backend",
        "llvm",
        "--top",
        "Test",
        "-o",
        (*tmp_or / "program").string(),
        "--cache-dir",
        (*tmp_or / "cache").string(),
        "--time-trace",
        (*tmp_or / std::format("{}-trace.json", build)).string(),
        "--time-trace-granularity",
        "0",
        "--stats-file",
        (*tmp_or / std::format("{}-stats.json", build)).string(),
        src.string()};
  };

  for (const bool first : {true, false}) {
    SCOPED_TRACE(first ? "first build" : "second build");
    const std::string_view build = first ? "first" : "second";
    const auto trace_path = *tmp_or / std::format("{}-trace.json", build);
    const auto stats_path = *tmp_or / std::format("{}-stats.json", build);
    if (!first) {
      std::ofstream(src, std::ios::app) << "// read again\n";
    }
    const auto built = RunChildProcess(lyra, build_args(build));
    ASSERT_THAT(built, ExitedWithCode(0))
        << built.stdout_text << built.stderr_text;

    const nlohmann::json stats = ReadJson(stats_path);
    ASSERT_FALSE(stats.is_discarded());
    EXPECT_EQ(stats.at("width"), 1);
    std::set<std::string> stages;
    for (const nlohmann::json& stage : stats.at("stages")) {
      stages.insert(stage.at("name").get<std::string>());
      EXPECT_GT(stage.at("peak_rss_bytes").get<std::uint64_t>(), 0U)
          << stage.at("name");
    }
    for (const std::string_view stage :
         {"front end", "declare units", "lower units", "design root"}) {
      EXPECT_TRUE(stages.contains(std::string(stage))) << stage;
    }

    const nlohmann::json trace = ReadJson(trace_path);
    ASSERT_FALSE(trace.is_discarded());
    const auto spans = SpanDetails(trace);
    for (const std::string_view stage :
         {"front end", "declare units", "lower units", "design root"}) {
      EXPECT_TRUE(spans.contains(std::string(stage))) << stage;
    }

    // The design's own units, and the unit `std` every design holds, are the
    // ones the front end declared, a unit of the design named by its
    // definition; the design root is composed from them afterwards and reaches
    // only the stages below MIR, where the work is per body.
    ASSERT_TRUE(spans.contains("declare unit"));
    const std::set<std::string> declared = spans.at("declare unit");
    EXPECT_EQ(declared.size(), 3U);
    EXPECT_TRUE(std::ranges::any_of(declared, [](const std::string& unit) {
      return unit.starts_with("Test__");
    }));
    EXPECT_TRUE(declared.contains("std"));
    // Past HIR the work is per body, and the second build takes each body's
    // lowering from what the first kept.
    ASSERT_TRUE(spans.contains("lower to HIR"));
    EXPECT_EQ(spans.at("lower to HIR"), declared);
    // What is compiled is every body, the design root's among them, and the
    // entry the program starts at.
    EXPECT_EQ(spans.contains("lower to MIR"), first);
    EXPECT_EQ(spans.contains("generate object"), first);
    if (first) {
      EXPECT_EQ(UnitsOfBodies(spans.at("lower to MIR")), declared);
      const std::set<std::string> compiled =
          UnitsOfBodies(spans.at("generate object"));
      EXPECT_EQ(compiled.size(), declared.size() + 2);
      EXPECT_TRUE(std::ranges::includes(compiled, declared));
      EXPECT_TRUE(compiled.contains("main"));
    }

    // Every body left objects behind, the design root's among them -- its
    // code, and the static data that code names, where it names any -- and
    // each was made by the first build and taken from the store by the second.
    const std::set<std::string> objects = {"object", "static data object"};
    std::set<std::string> bodies;
    for (const nlohmann::json& body : stats.at("bodies")) {
      bodies.insert(body.at("name").get<std::string>());
      EXPECT_FALSE(body.at("artifacts").empty()) << body.at("name");
      for (const nlohmann::json& object : body.at("artifacts")) {
        EXPECT_TRUE(objects.contains(object.at("kind").get<std::string>()))
            << body.at("name") << ": " << object.at("kind");
        EXPECT_GT(object.at("bytes").get<std::uint64_t>(), 0U);
        EXPECT_EQ(object.at("made").get<bool>(), first) << body.at("name");
      }
    }
    const std::set<std::string> units = UnitsOfBodies(bodies);
    EXPECT_EQ(units.size(), declared.size() + 1);
    EXPECT_TRUE(std::ranges::includes(units, declared));

    // The link is the one child a build on this backend spawns, and every build
    // links, whatever it took from the store.
    EXPECT_EQ(stats.at("children").size(), 1U);
    for (const nlohmann::json& child : stats.at("children")) {
      EXPECT_GT(child.at("wall_us").get<std::uint64_t>(), 0U);
      EXPECT_GT(child.at("cpu_us").get<std::uint64_t>(), 0U);
    }

    // A lowering is counted where it is lowered, under the stage making HIR,
    // once for each time the trace times it.
    const auto lowered = std::ranges::count_if(
        trace.at("traceEvents"), [](const nlohmann::json& event) {
          return event.value("name", "") == "lower to HIR";
        });
    EXPECT_GT(lowered, 0);
    EXPECT_EQ(
        stats.at("work").at("hir.lowerings").get<std::int64_t>(), lowered);

    ASSERT_TRUE(spans.contains("lower scope"));
    EXPECT_TRUE(
        std::ranges::any_of(
            spans.at("lower scope"),
            [](const std::string& scope) { return scope.contains("g["); }))
        << "no span names a generate block";
  }

  const auto taken = RunChildProcess(lyra, build_args("second"));
  ASSERT_THAT(taken, ExitedWithCode(0))
      << taken.stdout_text << taken.stderr_text;
  const nlohmann::json stats = ReadJson(*tmp_or / "second-stats.json");
  ASSERT_FALSE(stats.is_discarded()) << "a build taking what was kept wrote "
                                        "no numbers of its own run";
  for (const nlohmann::json& stage : stats.value("stages", nlohmann::json())) {
    EXPECT_NE(stage.at("name").get<std::string>(), "front end")
        << "a build taking what reading the design made reports reading it";
  }
  EXPECT_EQ(stats.at("children").size(), 1U);
  const nlohmann::json trace = ReadJson(*tmp_or / "second-trace.json");
  ASSERT_FALSE(trace.is_discarded());
  EXPECT_FALSE(SpanDetails(trace).contains("front end"));
}

// A build that names no backend is a build on the LLVM backend: every unit
// leaves objects behind -- its code, and the static data that code names,
// where it names any -- and none of it is C++ text for a host compiler.
TEST(LyraBuild, ABuildNamingNoBackendIsOnTheLlvmBackend) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);
  const auto stats_path = *tmp_or / "stats.json";

  const std::vector<std::string> args = {
      "build",
      "--top",
      "Test",
      "-o",
      (*tmp_or / "program").string(),
      "--cache-dir",
      (*tmp_or / "cache").string(),
      "--stats-file",
      stats_path.string(),
      src.string()};
  const auto built = RunChildProcess(lyra, args);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;

  const nlohmann::json stats = ReadJson(stats_path);
  ASSERT_FALSE(stats.is_discarded());
  ASSERT_FALSE(stats.at("bodies").empty());
  const std::set<std::string> objects = {"object", "static data object"};
  for (const nlohmann::json& unit : stats.at("bodies")) {
    EXPECT_FALSE(unit.at("artifacts").empty()) << unit.at("name");
    for (const nlohmann::json& artifact : unit.at("artifacts")) {
      EXPECT_TRUE(objects.contains(artifact.at("kind").get<std::string>()))
          << unit.at("name") << ": " << artifact.at("kind");
    }
  }
}

// What each unit wrote, on the backend that writes source: every file named
// for the unit, at the size it has on disk, so a unit writing more files than
// it has classes is read off one run.
TEST(LyraEmit, TheStatisticsNameEveryFileAUnitWrote) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTwoUnitDesign(src);
  const auto out_dir = *tmp_or / "out";
  const auto stats_path = *tmp_or / "stats.json";

  const std::vector<std::string> args = {"emit",         "cpp",
                                         "--top",        "Test",
                                         "-o",           out_dir.string(),
                                         "--stats-file", stats_path.string(),
                                         src.string()};
  const auto emit = RunChildProcess(lyra, args);
  ASSERT_THAT(emit, ExitedWithCode(0)) << emit.stdout_text << emit.stderr_text;

  const nlohmann::json stats = ReadJson(stats_path);
  ASSERT_FALSE(stats.is_discarded());
  // The bodies of the design's two units, of the unit `std` every design
  // holds, and of the design root composed from them.
  EXPECT_EQ(stats.at("bodies").size(), 4U);
  for (const nlohmann::json& unit : stats.at("bodies")) {
    const std::string name = unit.at("name");
    EXPECT_FALSE(unit.at("artifacts").empty()) << name;
    for (const nlohmann::json& file : unit.at("artifacts")) {
      const std::filesystem::path written = out_dir / file.at("name");
      ASSERT_TRUE(std::filesystem::exists(written)) << written.string();
      EXPECT_EQ(
          file.at("bytes").get<std::uintmax_t>(),
          std::filesystem::file_size(written))
          << written.string();
      EXPECT_TRUE(file.at("made").get<bool>());
    }
  }
}

// A command that is over in seconds says nothing of where it was, whatever its
// error stream is, so whoever reads that stream reads diagnostics and nothing
// else; and how it shows where it is takes one of three values.
TEST(LyraBuild, ACommandThatIsSoonOverShowsNoStatus) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTwoUnitDesign(src);
  const std::string design = std::format("--top Test '{}'", src.string());
  const std::string store =
      std::format("--cache-dir '{}'", (*tmp_or / "cache").string());

  for (const std::string& command :
       {std::format("build --backend llvm -o program {}", store),
        std::format("build --progress=plain --backend llvm -o again {}", store),
        std::format("run --backend llvm {}", store), std::string("check"),
        std::string("emit cpp -o project"), std::string("dump mir")}) {
    const auto ran =
        RunLyraFrom(lyra, *tmp_or, std::format("{} {}", command, design));
    ASSERT_THAT(ran, ExitedWithCode(0)) << command << ": " << ran.stderr_text;
    EXPECT_EQ(ran.stderr_text, "") << command;
  }

  const auto refused = RunLyraFrom(
      lyra, *tmp_or, std::format("check --progress=loud {}", design));
  EXPECT_THAT(refused, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      refused.stderr_text.find(
          "'loud' given to '--progress' is not one of 'auto', 'plain' or "
          "'none'"),
      std::string::npos)
      << refused.stderr_text;
}

// What a build does with its assertions and its covergroups is one of two named
// values, and any other is refused by the names there are.
TEST(LyraCommandLine, RefusesAPolicyNoBuildHas) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteFile(*tmp_or / "t.sv", "module t;\nendmodule\n");

  struct Refusal {
    std::string_view option;
    std::string_view expected;
  };
  for (const Refusal& refusal :
       {Refusal{
            .option = "--assertions",
            .expected = "'loud' given to '--assertions' is neither 'check' nor "
                        "'skip'"},
        Refusal{
            .option = "--covergroups",
            .expected = "'loud' given to '--covergroups' is neither 'sample' "
                        "nor 'skip'"}}) {
    const auto refused = RunLyraFrom(
        lyra, *tmp_or,
        std::format("dump hir {} loud --top t t.sv", refusal.option));
    EXPECT_THAT(refused, ExitedWithCode(Ne(0))) << refusal.option;
    EXPECT_NE(refused.stderr_text.find(refusal.expected), std::string::npos)
        << refusal.option << ": " << refused.stderr_text;
  }
}

// A build that is still going after ten seconds says which phase it is in, on
// a line of its own where its error stream is not a terminal, so whoever
// watches that stream can tell a slow build from one that has stopped.
TEST(LyraBuild, ALongBuildSaysWhichPhaseItIsIn) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto root = *tmp_or;
  const auto said = root / "said";
  const auto compiler = root / "never-finishes";
  std::filesystem::create_directories(root / "temporary");
  WriteTrivialSource(root / "test.sv");
  WriteCompilerThatNeverFinishes(compiler, root / "started");

  auto sh_or = conformance::framework::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << "no sh on PATH";
  const std::string script = std::format(
      "TMPDIR='{0}' '{1}' build --rebuild --backend llvm --cxx '{2}' "
      "--cache-dir '{3}' --top Test -o '{4}' '{5}' 2> '{6}' &\n"
      "build=$!\n"
      "n=0\n"
      "while [ ! -s '{6}' ] && [ $n -lt 300 ]; do sleep 0.1; n=$((n+1)); done\n"
      "kill -TERM $build\n"
      "wait $build\n"
      "cat '{6}'\n",
      (root / "temporary").string(), lyra.string(), compiler.string(),
      (root / "cache").string(), (root / "program").string(),
      (root / "test.sv").string(), said.string());
  const std::vector<std::string> argv = {"-c", script};
  const auto ended = RunChildProcess(*sh_or, argv);
  EXPECT_EQ(ended.stdout_text, "[10s] Linking\n");
}

}  // namespace
