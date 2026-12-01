// What the command line itself decides: what a `lyra.toml` declares, what an
// invocation adds to or replaces in that declaration, which top a
// design element may be, what a unit publishes to whoever reads it, how a
// design that fails at run time is reported, and what a build owes whoever
// started it besides the program: a refusal before the work, nothing left
// behind, and a word on where it is.
//
// None of it is a statement about what a backend emits, so a case that has to
// run a design asks for the one that compiles no C++ unless what it states
// holds of both, and each case costs a few small builds and gates.
// What an emitted C++ project is worth once built is a different question with
// a different price, and lives in `emitted_project_test.cpp`.

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <filesystem>
#include <format>
#include <fstapi.h>
#include <fstream>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <iterator>
#include <map>
#include <nlohmann/json.hpp>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/driver/subprocess.hpp"
#include "lyra/ports/port.hpp"
#include "tests/framework/cli_fixture.hpp"

namespace {

using conformance::framework::Describe;
using conformance::framework::ExitedWithCode;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcess;
using conformance::framework::RunChildProcessUntilItWrites;
using conformance::framework::RunShellScript;
using conformance::framework::RunUnderAddressLimit;
using conformance::framework::StoppedOnCue;
using lyra::test::ReadJson;
using lyra::test::ResolveDeclaredInput;
using lyra::test::ResolveLyra;
using lyra::test::RunLyraFrom;
using lyra::test::WriteTrivialSource;
using testing::Ne;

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

auto ReadWholeFile(const std::filesystem::path& path) -> std::string {
  std::ifstream in(path, std::ios::binary);
  return std::string{
      std::istreambuf_iterator<char>(in), std::istreambuf_iterator<char>()};
}

// Everything a referrer of `unit` compiles against, read out of `dir` as one
// text. A unit's declarations are spread over several headers and which of them
// a piece of text sits in is the backend's own business, so the claim below is
// made against the whole of what a referrer reads.
auto ReadDeclarationsOf(const std::filesystem::path& dir, std::string_view unit)
    -> std::string {
  std::vector<std::filesystem::path> files;
  for (const auto& entry : std::filesystem::directory_iterator(dir)) {
    const std::string name = entry.path().filename().string();
    if (entry.path().extension() == ".hpp" &&
        (name == std::format("{}.hpp", unit) ||
         name.starts_with(std::format("{}.", unit)))) {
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
// directory. The tell is that the design's other half is missing.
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
  };
  static constexpr std::array<Refusal, 8> kRefusals = {
      {{.name = "unknown-key.toml",
        .body = "[design]\ntops = [\"a\"]\n",
        .expected = "unknown-key.toml:2:1: error: '[design] tops' is not a "
                    "recognized key"},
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
       {.name = "pattern.toml",
        .body = "[library]\nfiles = [\"rtl/*.sv\"]\n",
        .expected = "is a pattern"},
       {.name = "bad-policy.toml",
        .body = "[compile]\nassertions = \"loud\"\n",
        .expected = "bad-policy.toml:2:14: error: 'loud' given to '[compile] "
                    "assertions' is neither 'check' nor 'skip'"},
       {.name = "no-name.toml",
        .body = "[design]\ntop = [\"a\"]\n",
        .expected = "a library has to say what it is called"},
       {.name = "name-not-an-identifier.toml",
        .body = "[library]\nname = \"riscv-cpu\"\n",
        .expected = "is not an identifier"}}};

  for (const auto& refusal : kRefusals) {
    const auto path = *tmp_or / refusal.name;
    std::ofstream(path) << refusal.body;
    const auto checked = RunLyraFrom(
        lyra, *tmp_or, std::format("check --config '{}'", path.string()));
    EXPECT_THAT(checked, ExitedWithCode(Ne(0))) << refusal.name << ": accepted";
    EXPECT_NE(checked.stderr_text.find(refusal.expected), std::string::npos)
        << refusal.name << ": " << checked.stderr_text;
  }
}

auto WriteFile(const std::filesystem::path& path, std::string_view text)
    -> void {
  std::filesystem::create_directories(path.parent_path());
  std::ofstream(path) << text;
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
// `<name>er` printing `greeting`, prepared as Lyra prepares the ports it ships.
auto WritePort(
    const std::filesystem::path& store, std::string_view name,
    std::string_view version, std::string_view port_version,
    std::string_view greeting) -> void {
  const std::filesystem::path tree = store / name / version / port_version;
  WriteFile(
      tree / "lyra.toml",
      std::format("[library]\nname = \"{}\"\nfiles = [\"g.sv\"]\n", name));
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
  ASSERT_TRUE(store.has_value()) << store.error().primary.message;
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

// A port is taken only as it was prepared and as the lock recorded it, a lock
// is read only as Lyra writes one, and a build that cannot resolve every
// dependency, or would change a lock it was told not to, leaves the lock as it
// was.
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
// the port does not.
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
    const std::string lock = ReadWholeFile(*tmp_or / "lyra.lock");
    EXPECT_NE(lock.find("name = \"uvm\""), std::string::npos) << lock;
    EXPECT_NE(
        lock.find(std::format("version = \"{}\"", version)), std::string::npos)
        << lock;
    EXPECT_NE(lock.find("port_version = 1"), std::string::npos) << lock;
  }
}

// One build is read under one language version and one default time scale,
// the command line's where it gives one, else the root's, and for the language
// version else the one Lyra reads by default. A dependency stating one is read
// only where it is the build's, and one stating none takes the build's.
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
          "is '1ns/1ns' for library 'dep', and the build is read under "
          "'1ps/1ps'"),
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
}

// Three libraries in a chain, `soc` on `prim` on `base`, written so that each
// thing one library could leak into another is observable: `soc` and `prim`
// each hold a cell `fifo`, a header `who.svh` and a define `FLAVOUR`, `soc`
// is one compilation unit that defines a macro before `prim` is read, and only
// `prim` declares that it uses `base`. `base` and `soc`'s design each call a
// foreign function only their own source set supplies, compiled under macros
// of its own, and `soc` and `base` each find a cell `found_cell` by searching a
// directory of their own.
auto WriteLibraryChain(const std::filesystem::path& root) -> void {
  WriteFile(
      root / "base" / "lyra.toml",
      "[library]\nname = \"base\"\nfiles = [\"base_cell.sv\"]\n"
      "dpi = [\"base_answer.c\"]\n"
      "dpi_defines = [\"TENS=4\"]\n"
      "dpi_incdir = [\"c_include\"]\n"
      "defines = [\"FLAVOUR=7\"]\n"
      "searchdir = [\"found\"]\nsearchext = [\".sv\"]\n");
  WriteFile(
      root / "base" / "base_cell.sv",
      "module base_cell;\n"
      "  import \"DPI-C\" function int base_answer();\n"
      "  found_cell f ();\n"
      "  initial $display(\"base cell %0d\", base_answer());\n"
      "endmodule\n");
  WriteFile(
      root / "base" / "found" / "found_cell.sv",
      "module found_cell;\n"
      "  initial $display(\"base found flavour %0d\", `FLAVOUR);\n"
      "endmodule\n");
  // The foreign code is read under the macros and include directories its own
  // library states for it, and under neither the macros its SystemVerilog is
  // read with nor another library's; it finds the header of the TF routines
  // as foreign code written for older tools expects to.
  WriteFile(
      root / "base" / "base_answer.c",
      "#include <veriuser.h>\n"
      "#include \"units.h\"\n"
      "#if defined(FLAVOUR) || defined(DESIGN_ONES)\n"
      "#error \"another set's macro reached the library's foreign code\"\n"
      "#endif\n"
      "int base_answer(void) { return TENS * 10 + UNITS; }\n");
  WriteFile(root / "base" / "c_include" / "units.h", "#define UNITS 2\n");

  WriteFile(
      root / "prim" / "lyra.toml",
      "[library]\n"
      "name = \"prim\"\n"
      "files = [\"fifo.sv\", \"prim_user.sv\"]\n"
      "incdir = [\"inc\"]\n"
      "export_incdir = [\"include\"]\n"
      "defines = [\"FLAVOUR=1\"]\n"
      "\n[dependencies]\nbase = { path = \"../base\" }\n");
  WriteFile(root / "prim" / "inc" / "who.svh", "`define WHO \"prim\"\n");
  WriteFile(
      root / "prim" / "include" / "prim_macros.svh",
      "`define PRIM_GREETING \"from prim\"\n");
  WriteFile(
      root / "prim" / "fifo.sv",
      "`include \"who.svh\"\n"
      "module fifo;\n"
      "  initial $display(\"prim fifo: who %s flavour %0d soc macro %0d\",\n"
      "                   `WHO, `FLAVOUR,\n"
      "`ifdef SOC_MACRO\n"
      "                   1\n"
      "`else\n"
      "                   0\n"
      "`endif\n"
      "  );\n"
      "endmodule\n");
  WriteFile(
      root / "prim" / "prim_user.sv",
      "module prim_user;\n  fifo f ();\n  base_cell b ();\nendmodule\n");

  WriteFile(
      root / "soc" / "lyra.toml",
      "[library]\n"
      "name = \"soc\"\n"
      "files = [\"top.sv\", \"fifo.sv\"]\n"
      "incdir = [\"inc\"]\n"
      "defines = [\"FLAVOUR=2\"]\n"
      "searchdir = [\"found\"]\nsearchext = [\".sv\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "dpi = [\"design_answer.cc\"]\n"
      "dpi_defines = [\"DESIGN_ONES=5\"]\n"
      "\n[dependencies]\nprim = { path = \"../prim\" }\n"
      "\n[compile]\nsingle_unit = true\n");
  WriteFile(
      root / "soc" / "design_answer.cc",
      "#if defined(TENS) || defined(FLAVOUR)\n"
      "#error \"another set's macro reached the design's foreign code\"\n"
      "#endif\n"
      "extern \"C\" int design_answer() { return DESIGN_ONES; }\n");
  WriteFile(root / "soc" / "inc" / "who.svh", "`define WHO \"soc\"\n");
  WriteFile(
      root / "soc" / "top.sv",
      "`define SOC_MACRO\n"
      "`include \"prim_macros.svh\"\n"
      "module Top;\n"
      "  import \"DPI-C\" function int design_answer();\n"
      "  prim_user u ();\n"
      "  fifo f ();\n"
      "  found_cell c ();\n"
      "  initial $display(\"top: %s\", `PRIM_GREETING);\n"
      "  initial $display(\"design answer %0d\", design_answer());\n"
      "endmodule\n");
  WriteFile(
      root / "soc" / "found" / "found_cell.sv",
      "module found_cell;\n"
      "  initial $display(\"soc found flavour %0d\", `FLAVOUR);\n"
      "endmodule\n");
  WriteFile(
      root / "soc" / "fifo.sv",
      "module fifo;\n  initial $display(\"soc fifo\");\nendmodule\n");

  // The same library with a root that names a cell of `base`, which `soc`
  // never declared it uses.
  WriteFile(
      root / "soc" / "reach.toml",
      "[library]\n"
      "name = \"soc\"\n"
      "files = [\"reach.sv\"]\n"
      "\n[design]\ntop = [\"Reach\"]\n"
      "\n[dependencies]\nprim = { path = \"../prim\" }\n");
  WriteFile(
      root / "soc" / "reach.sv",
      "module Reach;\n  prim_user u ();\n  base_cell b ();\nendmodule\n");
}

// What a library's cells are is decided by its own declaration, whoever uses
// it. A cell it instantiates is its own before anyone else's of that name
// (LRM 33.4.1.5 names the parent cell's library for the same reason), and its
// text is read under its own defines and include directories and no other
// compilation unit's macros (LRM 3.12.1), and its foreign code under the ones
// it states for that code. What crosses to a dependent is what the library
// exports, and what the command line says reaches everything.
TEST(LyraManifest, ALibraryIsReadAsItDeclaresItselfWhoeverUsesIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  WriteLibraryChain(*tmp_or);

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or / "soc", std::format("run --backend {}", backend));
    ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    for (const std::string_view line :
         {"prim fifo: who prim flavour 1 soc macro 0", "soc fifo",
          "base cell 42", "base found flavour 7", "soc found flavour 2",
          "top: from prim", "design answer 5"}) {
      EXPECT_NE(run.stdout_text.find(line), std::string::npos)
          << backend << ": no '" << line << "' in: " << run.stdout_text;
    }
  }

  const auto told =
      RunLyraFrom(lyra, *tmp_or / "soc", "run --backend llvm -D FLAVOUR=3");
  ASSERT_THAT(told, ExitedWithCode(0)) << told.stderr_text;
  EXPECT_NE(told.stdout_text.find("flavour 3"), std::string::npos)
      << told.stdout_text;

  // The library alone is the same library: nothing above was supplied by the
  // one that used it.
  const auto alone =
      RunLyraFrom(lyra, *tmp_or / "prim", "run --backend llvm --top fifo");
  ASSERT_THAT(alone, ExitedWithCode(0)) << alone.stderr_text;
  EXPECT_NE(
      alone.stdout_text.find("prim fifo: who prim flavour 1 soc macro 0"),
      std::string::npos)
      << alone.stdout_text;

  const auto reached =
      RunLyraFrom(lyra, *tmp_or / "soc", "check --config reach.toml");
  EXPECT_THAT(reached, ExitedWithCode(Ne(0))) << reached.stdout_text;
  EXPECT_NE(
      reached.stderr_text.find("unknown module 'base_cell'"), std::string::npos)
      << reached.stderr_text;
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

  struct Refusal {
    std::string_view dependencies;
    std::string_view expected;
  };
  static constexpr std::array<Refusal, 9> kRefusals = {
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
        .expected = "different language versions is not yet supported"}}};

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
      fatal.stderr_text.find("fatal:           7\nnote: in 'Test' at time 3");
  ASSERT_NE(report, std::string::npos) << fatal.stderr_text;
  EXPECT_NE(
      fatal.stderr_text.rfind(
          "warning: finish argument must have value of 0, 1, or 2", report),
      std::string::npos)
      << "the run did not print the front end's warning: " << fatal.stderr_text;
  EXPECT_EQ(fatal.stderr_text.find("Randomize", report), std::string::npos)
      << "the text in the level's place was printed: " << fatal.stderr_text;
  EXPECT_NE(
      fatal.stderr_text.find("note: '$finish' at time 3"), std::string::npos)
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
      finished.stderr_text.find("note: '$finish' at time 4"), std::string::npos)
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

// A force on a whole unpacked variable or on part of one is forbidden (LRM
// 10.6.2, 6.4) and refused unless the caller asks for it. Asked for, a force
// on part of a variable reaches a member of an unpacked structure and an
// element of a fixed-size unpacked array, and bits within either, since a
// value's type numbers its positions part by part: the rest of the variable
// goes on taking its own writes -- whole, through a member, through a `ref`
// argument -- and what drives it continuously. A port standing for what its
// connection drives, a net one driver decides and a net its drivers resolve
// each go on showing their source wherever no force holds a position, and show
// it again once released. A force on a whole structure, union or array of any
// kind -- named directly, a fixed-size array through an instance, a container
// through a `ref` port -- holds all of it at what its source evaluates to as
// the source changes, and a release leaves it there, or shows again what drives
// it continuously. A member of a union and a part of a value of a dynamic type
// lie at no fixed position, and are refused.
TEST(LyraRun, AForceOnAnUnpackedVariableHoldsWhatItNames) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "aggregate.sv",
      "module Child(input logic [7:0] p, input wire [7:0] n);\n"
      "endmodule\n"
      "\n"
      "module Holder;\n"
      "  int arr [2];\n"
      "endmodule\n"
      "\n"
      "module RefChild(ref int r [$]);\n"
      "endmodule\n"
      "\n"
      "module RefDyn(ref int r []);\n"
      "endmodule\n"
      "\n"
      "module RefAssoc(ref int r [int]);\n"
      "endmodule\n"
      "\n"
      "module Test;\n"
      "  typedef struct { logic we; logic [7:0] next; string name; } field_t;\n"
      "  field_t s;\n"
      "  int a [4];\n"
      "  typedef struct { logic [99:0] big; logic we; } wide_t;\n"
      "  wide_t w;\n"
      "  int r [3:0];\n"
      "  field_t ctrl [4];\n"
      "  logic [7:0] d;\n"
      "  Child c(.p(d), .n(d));\n"
      "  wire [7:0] one;\n"
      "  assign one = d + 8'h01;\n"
      "  logic [7:0] e;\n"
      "  wire [7:0] both;\n"
      "  assign both = d;\n"
      "  assign both = e;\n"
      "  field_t src;\n"
      "  field_t driven;\n"
      "  assign driven = src;\n"
      "  typedef struct { logic we; logic [7:0] next; } pins_t;\n"
      "  wire pins_t snet;\n"
      "  assign snet = '{we: src.we, next: src.next};\n"
      "  pins_t pins;\n"
      "  wire pins_t shown;\n"
      "  assign shown = pins;\n"
      "  int changes = 0;\n"
      "  always @(driven.we) changes++;\n"
      "  typedef union { int i; logic [31:0] v; } word_t;\n"
      "  field_t whole_s, fs;\n"
      "  word_t whole_u, fu;\n"
      "  int whole_f [2], ff [2];\n"
      "  int whole_d [], fd [];\n"
      "  int whole_q [$], fq [$];\n"
      "  int whole_a [int], fa [int];\n"
      "  int ref_q [$];\n"
      "  int ref_d [];\n"
      "  int ref_a [int];\n"
      "  Holder h();\n"
      "  RefChild rc(.r(ref_q));\n"
      "  RefDyn rd(.r(ref_d));\n"
      "  RefAssoc ra(.r(ref_a));\n"
      "  field_t driven_whole;\n"
      "  assign driven_whole = src;\n"
      "  int driven_arr [2], arr_src [2];\n"
      "  assign driven_arr = arr_src;\n"
      "\n"
      "  task automatic poke(ref logic [7:0] n);\n"
      "    n = 8'h77;\n"
      "  endtask\n"
      "\n"
      "  initial begin\n"
      "    s = '{we: 0, next: 8'h11, name: \"x\"};\n"
      "    a = '{1, 2, 3, 4};\n"
      "    w = '{big: '0, we: 0};\n"
      "    r = '{1, 2, 3, 4};\n"
      "    foreach (ctrl[i]) ctrl[i] = '{we: 0, next: 8'h22, name: \"y\"};\n"
      "    d = 8'h10;\n"
      "    e = 8'h10;\n"
      "    src = '{we: 0, next: 8'h11, name: \"s\"};\n"
      "    pins = '{we: 0, next: 8'h11};\n"
      "    whole_s = '{we: 0, next: 8'h01, name: \"a\"};\n"
      "    whole_u.i = 1;\n"
      "    whole_f = '{1, 1};\n"
      "    whole_d = '{1};\n"
      "    whole_q = {1};\n"
      "    whole_a = '{0: 1};\n"
      "    h.arr = '{1, 1};\n"
      "    ref_q = {1};\n"
      "    ref_d = '{1};\n"
      "    ref_a = '{0: 1};\n"
      "    arr_src = '{1, 1};\n"
      "    fs = '{we: 1, next: 8'h05, name: \"f\"};\n"
      "    fu.i = 5;\n"
      "    ff = '{5, 5};\n"
      "    fd = '{5, 5};\n"
      "    fq = {5, 5};\n"
      "    fa = '{1: 5};\n"
      "    #1;\n"
      "    force whole_s = fs;\n"
      "    force whole_u = fu;\n"
      "    force whole_f = ff;\n"
      "    force whole_d = fd;\n"
      "    force whole_q = fq;\n"
      "    force whole_a = fa;\n"
      "    force h.arr = ff;\n"
      "    force rc.r = fq;\n"
      "    force rd.r = fd;\n"
      "    force ra.r = fa;\n"
      "    force driven_whole = fs;\n"
      "    force driven_arr = ff;\n"
      "    force s.we = 1'b1;\n"
      "    force w.big[70:60] = '1;\n"
      "    force r[2] = 50;\n"
      "    force a[1:2] = '{40, 42};\n"
      "    force ctrl[1].next[3:0] = 4'hf;\n"
      "    force c.p[3:0] = 4'ha;\n"
      "    force c.n[7:4] = 4'hb;\n"
      "    force one[3:0] = 4'hf;\n"
      "    force both[0] = 1'b1;\n"
      "    force driven.we = 1'b1;\n"
      "    force snet.next = 8'hee;\n"
      "    force shown.we = 1'b1;\n"
      "    #1;\n"
      "    s = '{we: 0, next: 8'h33, name: \"z\"};\n"
      "    a = '{9, 9, 9, 9};\n"
      "    w = '{big: '0, we: 1};\n"
      "    r = '{9, 9, 9, 9};\n"
      "    ctrl[1].next = 8'h00;\n"
      "    poke(s.next);\n"
      "    d = 8'h20;\n"
      "    e = 8'h20;\n"
      "    src = '{we: 0, next: 8'h22, name: \"t\"};\n"
      "    pins = '{we: 0, next: 8'h22};\n"
      "    whole_s = '{we: 0, next: 8'h99, name: \"w\"};\n"
      "    whole_u.i = 9;\n"
      "    whole_f = '{9, 9};\n"
      "    whole_d = '{9};\n"
      "    whole_q = {9};\n"
      "    whole_a = '{9: 9};\n"
      "    h.arr = '{9, 9};\n"
      "    ref_q = {9};\n"
      "    ref_d = '{9};\n"
      "    ref_a = '{9: 9};\n"
      "    arr_src = '{9, 9};\n"
      "    fs.next = 8'h06;\n"
      "    fu.i = 6;\n"
      "    ff[0] = 6;\n"
      "    fd = '{6, 6, 6};\n"
      "    fq.push_back(6);\n"
      "    fa[2] = 6;\n"
      "    #1;\n"
      "    if (whole_s.next !== 8'h06 || whole_s.name != \"f\" || whole_u.i "
      "!== 6)\n"
      "      $fatal(1, \"a forced whole structure or union read %p %p\", "
      "whole_s, whole_u);\n"
      "    if (whole_f[0] !== 6 || whole_f[1] !== 5 || h.arr[0] !== 6)\n"
      "      $fatal(1, \"a forced whole array read %p %p\", whole_f, h.arr);\n"
      "    if (whole_d.size() !== 3 || whole_q.size() !== 3 || "
      "!whole_a.exists(2) ||\n"
      "        whole_a.num() !== 2)\n"
      "      $fatal(1, \"a forced whole container read %p %p %p\", whole_d, "
      "whole_q,\n"
      "             whole_a);\n"
      "    if (ref_q.size() !== 3 || ref_d.size() !== 3 || ref_a.num() !== 2)\n"
      "      $fatal(1, \"a container forced through a ref port read %p %p "
      "%p\",\n"
      "             ref_q, ref_d, ref_a);\n"
      "    if (driven_whole.next !== 8'h06 || driven_arr[0] !== 6)\n"
      "      $fatal(1, \"a forced whole driven variable read %p %p\", "
      "driven_whole,\n"
      "             driven_arr);\n"
      "    if (s.we !== 1'b1 || s.next !== 8'h77 || s.name != \"z\")\n"
      "      $fatal(1, \"a member read %p\", s);\n"
      "    if (a[0] !== 9 || a[1] !== 40 || a[2] !== 42 || a[3] !== 9)\n"
      "      $fatal(1, \"a slice read %p\", a);\n"
      "    if (w.big[70:60] !== '1 || w.big[59] !== 1'b0 || w.big[71] !== 1'b0 "
      "||\n"
      "        w.we !== 1'b1)\n"
      "      $fatal(1, \"bits of a wide member read %h\", w.big);\n"
      "    if (r[2] !== 50 || r[3] !== 9 || r[1] !== 9)\n"
      "      $fatal(1, \"an element of a descending array read %p\", r);\n"
      "    if (ctrl[1].next !== 8'h0f || ctrl[0].next !== 8'h22)\n"
      "      $fatal(1, \"bits of a member of an element read %p\", ctrl);\n"
      "    if (c.p !== 8'h2a || c.n !== 8'hb0)\n"
      "      $fatal(1, \"a port read %h %h\", c.p, c.n);\n"
      "    if (one !== 8'h2f || both !== 8'h21)\n"
      "      $fatal(1, \"a net read %h %h\", one, both);\n"
      "    if (driven.we !== 1'b1 || driven.next !== 8'h22 || driven.name != "
      "\"t\")\n"
      "      $fatal(1, \"a driven variable read %p\", driven);\n"
      "    if (snet.next !== 8'hee || snet.we !== 1'b0)\n"
      "      $fatal(1, \"a net of a structure read %p\", snet);\n"
      "    if (shown.we !== 1'b1 || shown.next !== 8'h22)\n"
      "      $fatal(1, \"a net showing a structure read %p\", shown);\n"
      "    release s.we;\n"
      "    release w.big[70:60];\n"
      "    release r[2];\n"
      "    release a[1:2];\n"
      "    release ctrl[1].next[3:0];\n"
      "    release c.p[3:0];\n"
      "    release c.n[7:4];\n"
      "    release one[3:0];\n"
      "    release both[0];\n"
      "    release driven.we;\n"
      "    release snet.next;\n"
      "    release shown.we;\n"
      "    release whole_s;\n"
      "    release whole_u;\n"
      "    release whole_f;\n"
      "    release whole_d;\n"
      "    release whole_q;\n"
      "    release whole_a;\n"
      "    release h.arr;\n"
      "    release rc.r;\n"
      "    release rd.r;\n"
      "    release ra.r;\n"
      "    release driven_whole;\n"
      "    release driven_arr;\n"
      "    if (c.p !== 8'h2a || c.n !== 8'h20)\n"
      "      $fatal(1, \"a release showed a port's source when it should "
      "not: %h %h\", c.p, c.n);\n"
      "    #1;\n"
      "    if (s.we !== 1'b1 || a[2] !== 42 || ctrl[1].next !== 8'h0f)\n"
      "      $fatal(1, \"a released part did not keep its value: %p %p\", s, "
      "a);\n"
      "    if (c.p !== 8'h20 || c.n !== 8'h20 || one !== 8'h21 || both !== "
      "8'h20)\n"
      "      $fatal(1, \"a release did not show the source: %h %h %h %h\", "
      "c.p, c.n, one, both);\n"
      "    if (driven.we !== 1'b0 || snet.next !== 8'h22 || shown.we !== 1'b0 "
      "||\n"
      "        changes !== 3)\n"
      "      $fatal(1, \"a release did not reestablish: %p %p %0d\", driven, "
      "snet, changes);\n"
      "    if (w.big[70:60] !== '1 || r[2] !== 50)\n"
      "      $fatal(1, \"a released wide or descending part read %h %p\", "
      "w.big, r);\n"
      "    if (whole_s.next !== 8'h06 || whole_u.i !== 6 || whole_f[0] !== 6 "
      "||\n"
      "        h.arr[0] !== 6)\n"
      "      $fatal(1, \"a released whole did not keep its value: %p %p %p "
      "%p\",\n"
      "             whole_s, whole_u, whole_f, h.arr);\n"
      "    if (whole_d.size() !== 3 || whole_q.size() !== 3 || whole_a.num() "
      "!== 2 ||\n"
      "        ref_q.size() !== 3 || ref_d.size() !== 3 || ref_a.num() !== 2)\n"
      "      $fatal(1, \"a released whole container did not keep its "
      "value\");\n"
      "    if (driven_whole.next !== 8'h22 || driven_whole.name != \"t\" ||\n"
      "        driven_arr[0] !== 9)\n"
      "      $fatal(1, \"a release did not reestablish the driver of a whole: "
      "%p %p\",\n"
      "             driven_whole, driven_arr);\n"
      "    a[2] = 5;\n"
      "    whole_q = {};\n"
      "    #1;\n"
      "    if (a[2] !== 5) $fatal(1, \"a write after release read %p\", a);\n"
      "    if (whole_q.size() !== 0)\n"
      "      $fatal(1, \"a write after release read %p\", whole_q);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  for (const char* backend : {"llvm", "cpp"}) {
    const auto forced = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --compat all --top Test aggregate.sv", backend));
    ASSERT_THAT(forced, ExitedWithCode(0)) << backend << "\n"
                                           << forced.stderr_text;
    EXPECT_NE(forced.stdout_text.find("All checks passed"), std::string::npos)
        << backend << "\n"
        << forced.stdout_text;
  }

  const auto refused = [&](std::string_view declared, std::string_view target,
                           std::string_view message) {
    WriteFile(
        *tmp_or / "refused.sv", std::format(
                                    "module Test;\n"
                                    "  {}\n"
                                    "  initial force {} = 0;\n"
                                    "endmodule\n",
                                    declared, target));
    const auto run = RunLyraFrom(
        lyra, *tmp_or, "run --backend llvm --compat all --top Test refused.sv");
    EXPECT_THAT(run, ExitedWithCode(Ne(0))) << target;
    EXPECT_NE(run.stderr_text.find(message), std::string::npos)
        << target << "\n"
        << run.stderr_text;
  };
  refused(
      "union tagged { int i; logic [31:0] v; } u;", "u.i",
      "error: a force on a member of a tagged union is not yet supported");
  constexpr std::string_view kDynamic =
      "error: a force on part of a string, a queue, a dynamic array or an "
      "associative array is not yet supported";
  refused("int q[$];", "q[0]", kDynamic);
  refused("int da[];", "da[1]", kDynamic);
  refused("int aa[int];", "aa[3]", kDynamic);
  refused("string s;", "s[0]", kDynamic);

  WriteFile(
      *tmp_or / "whole.sv",
      "module Test;\n"
      "  int q [$], src [$];\n"
      "  initial force q = src;\n"
      "endmodule\n");
  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test whole.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the default reading accepted it";
  EXPECT_NE(
      strict.stderr_text.find("must be a net, a singular variable"),
      std::string::npos)
      << strict.stderr_text;
}

// A force on part of a variable is forbidden (LRM 10.6.2), and run when the
// caller asks for it, as an extension whose meaning is the rules for forcing a
// whole variable applied to each forced bit: a procedural write leaves
// them as they are while the force is in effect, whatever else of the variable
// it writes, at any width and by either kind of assignment; a release keeps
// their value until the next procedural write, unless a continuous assignment
// drives the variable, which is then shown again; a later force of the whole
// replaces a force of a part, as a release of a part ends only that part of a
// force of the whole; and the bits a force has not yet evaluated show what
// they held, so a wait on them sees no change that did not happen (LRM 4.3).
TEST(LyraRun, AForceOnPartOfAVariableHoldsOnlyThatPart) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "part.sv",
      "module Test;\n"
      "  typedef struct packed { logic [3:0] next; logic we; } ctrl_t;\n"
      "  typedef struct packed { ctrl_t [3:0] ctrl; } hwif_t;\n"
      "  hwif_t h;\n"
      "  logic [3:0] sel = 4'h0;\n"
      "  always_comb begin\n"
      "    h = '0;\n"
      "    h.ctrl[1].next = sel;\n"
      "  end\n"
      "  for (genvar slot = 0; slot < 4; slot++) begin : g\n"
      "    initial if (slot == 2) begin\n"
      "      #1 force h.ctrl[slot].we = 1'b1;\n"
      "      #4 release h.ctrl[slot].we;\n"
      "    end\n"
      "  end\n"
      "\n"
      "  logic [7:0] v = 8'h00;\n"
      "  int seen = 0;\n"
      "  always @(v[3]) seen++;\n"
      "\n"
      "  logic [7:0] c = 8'h00;\n"
      "  int c5 = 0;\n"
      "  always @(c[5]) c5++;\n"
      "\n"
      "  logic [99:0] w = '0;\n"
      "\n"
      "  logic [7:0] source = 8'h00;\n"
      "  logic [7:0] driven;\n"
      "  assign driven = source;\n"
      "\n"
      "  initial begin\n"
      "    #2;\n"
      "    if (h.ctrl[2].we !== 1'b1) $fatal(1, \"forced member read %b\", "
      "h.ctrl[2].we);\n"
      "    sel = 4'h3;\n"
      "    #1;\n"
      "    if (h.ctrl[2].we !== 1'b1 || h.ctrl[1].next !== 4'h3)\n"
      "      $fatal(1, \"a write of the rest disturbed the forced member: "
      "%h\", h);\n"
      "    #3;\n"
      "    if (h.ctrl[2].we !== 1'b1)\n"
      "      $fatal(1, \"the released member did not keep its value: %h\", "
      "h);\n"
      "    sel = 4'h5;\n"
      "    #1;\n"
      "    if (h.ctrl[2].we !== 1'b0 || h.ctrl[1].next !== 4'h5)\n"
      "      $fatal(1, \"the next write did not land on the released member: "
      "%h\", h);\n"
      "\n"
      "    force v[3] = 1'b1;\n"
      "    #1;\n"
      "    if (v !== 8'h08 || seen !== 1) $fatal(1, \"forced bit %h %0d\", v, "
      "seen);\n"
      "    v = 8'hf0;\n"
      "    #1;\n"
      "    if (v !== 8'hf8 || seen !== 1)\n"
      "      $fatal(1, \"a whole write moved the forced bit: %h %0d\", v, "
      "seen);\n"
      "    v[0] = 1'b1;\n"
      "    #1;\n"
      "    if (v !== 8'hf9) $fatal(1, \"a write of another bit read %h\", v);\n"
      "    release v[3];\n"
      "    #1;\n"
      "    if (v !== 8'hf9) $fatal(1, \"a released bit did not keep its value: "
      "%h\", v);\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'h00 || seen !== 2) $fatal(1, \"write after release %h "
      "%0d\", v, seen);\n"
      "\n"
      "    force v = 8'hff;\n"
      "    release v[0];\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'hfe) $fatal(1, \"release of part of a whole force read "
      "%h\", v);\n"
      "    release v;\n"
      "    v = 8'h00;\n"
      "    force v[0] = 1'b1;\n"
      "    force v = 8'h0e;\n"
      "    release v;\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'h00) $fatal(1, \"a whole force did not replace a part: "
      "%h\", v);\n"
      "\n"
      "    force driven[7:4] = 4'ha;\n"
      "    source = 8'hff;\n"
      "    #1;\n"
      "    if (driven !== 8'haf) $fatal(1, \"a driven variable read %h\", "
      "driven);\n"
      "    release driven[7:4];\n"
      "    #1;\n"
      "    if (driven !== 8'hff) $fatal(1, \"a release did not reestablish "
      "%h\", driven);\n"
      "\n"
      "    force v = 8'hff;\n"
      "    release v[3];\n"
      "    v = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'hf7) $fatal(1, \"a release inside a forced run read "
      "%h\", v);\n"
      "    release v;\n"
      "    v <= 8'h0f;\n"
      "    force v[7] = 1'b1;\n"
      "    #1;\n"
      "    if (v !== 8'h8f) $fatal(1, \"a nonblocking write read %h\", v);\n"
      "    release v;\n"
      "\n"
      "    c = 8'h20;\n"
      "    #1;\n"
      "    force {c[3], c[5]} = 2'b11;\n"
      "    #1;\n"
      "    if (c !== 8'h28 || c5 !== 1)\n"
      "      $fatal(1, \"a concatenation of two bits read %h after %0d "
      "changes\", c, c5);\n"
      "    release {c[3], c[5]};\n"
      "\n"
      "    force w[70] = 1'b0;\n"
      "    w = '1;\n"
      "    #1;\n"
      "    if (w !== ~(100'b1 << 70)) $fatal(1, \"a wide whole write read "
      "%h\", w);\n"
      "    w[3] = 1'b0;\n"
      "    #1;\n"
      "    if (w !== ~((100'b1 << 70) | 100'b1000))\n"
      "      $fatal(1, \"a wide part write read %h\", w);\n"
      "    release w[70];\n"
      "    w = '0;\n"
      "    #1;\n"
      "    if (w !== '0) $fatal(1, \"a write after a wide release read %h\", "
      "w);\n"
      "\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test part.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the default reading accepted it";

  const auto forced = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --compat all --top Test part.sv");
  ASSERT_THAT(forced, ExitedWithCode(0)) << forced.stderr_text;
  EXPECT_NE(forced.stdout_text.find("All checks passed"), std::string::npos)
      << forced.stdout_text;

  const auto forced_cpp = RunLyraFrom(
      lyra, *tmp_or, "run --backend cpp --compat all --top Test part.sv");
  ASSERT_THAT(forced_cpp, ExitedWithCode(0)) << forced_cpp.stderr_text;
  EXPECT_NE(forced_cpp.stdout_text.find("All checks passed"), std::string::npos)
      << forced_cpp.stdout_text;

  // A target that is no net, variable or select of one is a force the front
  // end builds nothing for even under the reading that takes bits of a
  // variable, so it is refused where it is written rather than run.
  WriteFile(
      *tmp_or / "stream.sv",
      "module Test;\n"
      "  logic [3:0] b, c;\n"
      "  initial begin\n"
      "    force {>>{b, c}} = 8'h5a;\n"
      "  end\n"
      "endmodule\n");
  const auto stream = RunLyraFrom(
      lyra, *tmp_or, "run --backend llvm --compat all --top Test stream.sv");
  EXPECT_THAT(stream, ExitedWithCode(Ne(0))) << stream.stdout_text;
  EXPECT_NE(
      stream.stderr_text.find(
          "error: this statement has no behaviour to simulate"),
      std::string::npos)
      << stream.stderr_text;
}

// A force from foreign code is a procedural force (LRM 38.34), so under the
// reading that takes a part of a variable it takes one too: a bit, a member of
// a packed structure, an element of an array, a member of an unpacked
// structure and a member of an unpacked union, which every member reads (LRM
// 7.3), each held against the design's own writes as a part the design forced
// is, and each released with the value it holds after. The standard reading
// forbids every one of them (LRM 10.6.2), which is a refusal of what the
// standard forbids and not of something not yet carried out.
TEST(LyraRun, AForeignForceTakesAPartAsTheBuildReadsTheStandard) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "parts.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function int force_parts();\n"
      "  import \"DPI-C\" context function int release_parts();\n"
      "  typedef struct packed { bit [3:0] hi; bit [3:0] lo; } nibbles_t;\n"
      "  typedef struct { int a; int b; } pair_t;\n"
      "  typedef union { int a; int b; } overlay_t;\n"
      "  logic [7:0] v = 8'h00;\n"
      "  nibbles_t ps = 8'h35;\n"
      "  int arr[0:3];\n"
      "  pair_t us;\n"
      "  overlay_t un;\n"
      "  initial begin\n"
      "    #1 if (force_parts() != 0) $fatal(1, \"a part's force failed\");\n"
      "    v = 8'h00;\n"
      "    ps = 8'h00;\n"
      "    arr[2] = 0;\n"
      "    arr[1] = 5;\n"
      "    us = '{1, 0};\n"
      "    un.b = 0;\n"
      "    #1;\n"
      "    if (v !== 8'h08) $fatal(1, \"v reads %h\", v);\n"
      "    if (ps !== 8'hc0) $fatal(1, \"ps reads %h\", ps);\n"
      "    if (arr[2] !== 9 || arr[1] !== 5)\n"
      "      $fatal(1, \"arr reads %0d and %0d\", arr[2], arr[1]);\n"
      "    if (us.a !== 1 || us.b !== 7)\n"
      "      $fatal(1, \"us reads %0d and %0d\", us.a, us.b);\n"
      "    if (un.a !== 4 || un.b !== 4) $fatal(1, \"un reads %0d\", un.b);\n"
      "    if (release_parts() != 0) $fatal(1, \"a part's release failed\");\n"
      "    v = 8'h00;\n"
      "    ps = 8'h00;\n"
      "    #1;\n"
      "    if (v !== 8'h00 || ps !== 8'h00)\n"
      "      $fatal(1, \"a write after the release read %h, %h\", v, ps);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <sv_vpi_user.h>\n"
      "static int Put(const char* name, PLI_INT32 flags, int value) {\n"
      "  vpiHandle h = vpi_handle_by_name((PLI_BYTE8*)name, NULL);\n"
      "  s_vpi_value v = {\n"
      "      .format = vpiIntVal,\n"
      "      .value.integer = flags == vpiReleaseFlag ? -1 : value};\n"
      "  s_vpi_error_info info;\n"
      "  if (h == NULL) return 1;\n"
      "  vpi_put_value(h, &v, NULL, flags);\n"
      "  if (vpi_chk_error(&info) != 0) {\n"
      "    vpi_printf(\"refused: %s\\n\", info.message);\n"
      "    return 1;\n"
      "  }\n"
      "  return flags == vpiReleaseFlag && v.value.integer != value;\n"
      "}\n"
      "int force_parts(void) {\n"
      "  return Put(\"Test.v[3]\", vpiForceFlag, 1) +\n"
      "         Put(\"Test.ps.hi\", vpiForceFlag, 12) +\n"
      "         Put(\"Test.arr[2]\", vpiForceFlag, 9) +\n"
      "         Put(\"Test.us.b\", vpiForceFlag, 7) +\n"
      "         Put(\"Test.un.a\", vpiForceFlag, 4);\n"
      "}\n"
      "int release_parts(void) {\n"
      "  return Put(\"Test.v[3]\", vpiReleaseFlag, 1) +\n"
      "         Put(\"Test.ps.hi\", vpiReleaseFlag, 12) +\n"
      "         Put(\"Test.arr[2]\", vpiReleaseFlag, 9) +\n"
      "         Put(\"Test.us.b\", vpiReleaseFlag, 7) +\n"
      "         Put(\"Test.un.a\", vpiReleaseFlag, 4);\n"
      "}\n");

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --mir-verify-each --compat all --dpi-link "
            "foreign.c --top Test parts.sv",
            backend));
    EXPECT_THAT(run, ExitedWithCode(0))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
        << backend << ": " << run.stdout_text;

    const auto strict = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --mir-verify-each --dpi-link foreign.c --top "
            "Test parts.sv",
            backend));
    std::size_t forbidden = 0;
    for (std::size_t at =
             strict.stdout_text.find("takes no part of a variable");
         at != std::string::npos;
         at = strict.stdout_text.find("takes no part of a variable", at + 1)) {
      ++forbidden;
    }
    EXPECT_EQ(forbidden, 5U) << backend << ": " << strict.stdout_text;
    EXPECT_EQ(strict.stdout_text.find("not yet supported"), std::string::npos)
        << backend << ": " << strict.stdout_text;
  }
}

// What a routine reaching a variable meets is never raised into foreign code.
// A read the design cannot do -- a member of a tagged union other than the one
// its tag names (LRM 7.3.2), here asked for by a string member's size -- is
// that read's error (LRM 38.2), and the run goes on, foreign code writing the
// design after it; listing the entries of an associative array with a
// wildcard index, naming an entry keyed by a class handle and reaching a
// named event, by name or by listing an array's elements, an element of an
// associative array among them, are refused as not yet supported.
TEST(LyraRun, AForeignRoutineRaisesNothingIntoForeignCode) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "boundary.sv",
      "module Test;\n"
      "  import \"DPI-C\" context function void look();\n"
      "  class Key; endclass\n"
      "  typedef union tagged { int a; string s; } either_t;\n"
      "  either_t either = tagged a 5;\n"
      "  int by_object[Key];\n"
      "  int wild[*];\n"
      "  event flags[2];\n"
      "  event by_key[int];\n"
      "  int counter;\n"
      "  initial begin\n"
      "    static Key key = new;\n"
      "    by_object[key] = 3;\n"
      "    wild[300] = 1;\n"
      "    look();\n"
      "    $display(\"the run went on with %0d\", counter);\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <sv_vpi_user.h>\n"
      "static void Report(void) {\n"
      "  s_vpi_error_info info;\n"
      "  if (vpi_chk_error(&info) != 0) vpi_printf(\"refused: %s\\n\",\n"
      "                                        info.message);\n"
      "}\n"
      "void look(void) {\n"
      "  vpiHandle keyed = vpi_handle_by_name(\"Test.by_object\", NULL);\n"
      "  vpiHandle entries = vpi_iterate(vpiVarSelect, keyed);\n"
      "  vpi_get_str(vpiName, vpi_scan(entries));\n"
      "  Report();\n"
      "  vpiHandle wild = vpi_handle_by_name(\"Test.wild\", NULL);\n"
      "  vpi_iterate(vpiVarSelect, wild);\n"
      "  Report();\n"
      "  vpi_handle_by_name(\"Test.flags[0]\", NULL);\n"
      "  Report();\n"
      "  vpi_iterate(vpiVarSelect, vpi_handle_by_name(\"Test.flags\", NULL));\n"
      "  Report();\n"
      "  vpi_handle_by_name(\"Test.by_key[3]\", NULL);\n"
      "  Report();\n"
      "  vpiHandle text = vpi_handle_by_name(\"Test.either.s\", NULL);\n"
      "  vpi_get(vpiSize, text);\n"
      "  Report();\n"
      "  char letter[] = \"x\";\n"
      "  s_vpi_value word = {.format = vpiStringVal, .value.str = letter};\n"
      "  vpi_put_value(text, &word, NULL, vpiNoDelay);\n"
      "  Report();\n"
      "  s_vpi_value one = {.format = vpiIntVal, .value.integer = 1};\n"
      "  vpi_put_value(vpi_handle_by_name(\"Test.counter\", NULL), &one,\n"
      "                NULL, vpiNoDelay);\n"
      "  Report();\n"
      "}\n");

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --dpi-link foreign.c --top Test boundary.sv",
            backend));
    const std::string output = run.stdout_text + run.stderr_text;
    EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << output;
    std::size_t refused = 0;
    for (std::size_t at = output.find("not yet supported");
         at != std::string::npos;
         at = output.find("not yet supported", at + 1)) {
      ++refused;
    }
    EXPECT_EQ(refused, 5U) << backend << ": " << output;
    EXPECT_NE(
        output.find(
            "refused: read of a tagged union member inconsistent "
            "with the current tag"),
        std::string::npos)
        << backend << ": " << output;
    EXPECT_NE(
        output.find(
            "refused: write to a tagged union member inconsistent "
            "with the current tag"),
        std::string::npos)
        << backend << ": " << output;
    EXPECT_NE(output.find("the run went on with 1"), std::string::npos)
        << backend << ": " << output;
    EXPECT_EQ(output.find("internal error"), std::string::npos)
        << backend << ": " << output;
    EXPECT_EQ(output.find("terminate"), std::string::npos)
        << backend << ": " << output;
  }
}

// Foreign code calling into the design after the process that called it was
// disabled runs nothing of the design (LRM 35.9): a read through VPI is
// refused as an export's call would be, while a handle made before it is
// still named by the key it reached (LRM 7.8.4), and the disable takes the
// process out of its block as the import returns.
TEST(LyraRun, AForeignReadAfterItsCallerWasDisabledRunsNothing) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "disabled.sv",
      "module Test;\n"
      "  import \"DPI-C\" context task look();\n"
      "  export \"DPI-C\" task stop;\n"
      "  int counter = 5;\n"
      "  int by_byte[byte];\n"
      "  initial by_byte[44] = 1;\n"
      "  task stop;\n"
      "    disable blk;\n"
      "  endtask\n"
      "  initial begin\n"
      "    begin : blk\n"
      "      look();\n"
      "      $display(\"after the call\");\n"
      "    end\n"
      "    $display(\"after the block\");\n"
      "  end\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "foreign.c",
      "#include <stddef.h>\n"
      "#include <svdpi.h>\n"
      "#include <sv_vpi_user.h>\n"
      "extern int stop(void);\n"
      "int look(void) {\n"
      "  vpiHandle by_byte = vpi_handle_by_name(\"Test.by_byte\", NULL);\n"
      "  vpiHandle cast = vpi_handle_by_index(by_byte, 300);\n"
      "  stop();\n"
      "  vpi_printf(\"named %s\\n\", vpi_get_str(vpiName, cast));\n"
      "  s_vpi_value v = {.format = vpiIntVal, .value.integer = -1};\n"
      "  vpi_get_value(vpi_handle_by_name(\"Test.counter\", NULL), &v);\n"
      "  s_vpi_error_info info;\n"
      "  if (vpi_chk_error(&info) != 0)\n"
      "    vpi_printf(\"refused: %s\\n\", info.message);\n"
      "  else\n"
      "    vpi_printf(\"read %d\\n\", v.value.integer);\n"
      "  svAckDisabledState();\n"
      "  return 1;\n"
      "}\n");

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --dpi-link foreign.c --top Test disabled.sv",
            backend));
    EXPECT_THAT(run, ExitedWithCode(0))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stdout_text.find(
            "refused: what called into foreign code has ended"),
        std::string::npos)
        << backend << ": " << run.stdout_text;
    EXPECT_NE(run.stdout_text.find("named by_byte[44]"), std::string::npos)
        << backend << ": " << run.stdout_text;
    EXPECT_EQ(run.stdout_text.find("after the call"), std::string::npos)
        << backend << ": " << run.stdout_text;
    EXPECT_NE(run.stdout_text.find("after the block"), std::string::npos)
        << backend << ": " << run.stdout_text;
  }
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

// A `ref` formal is allowed only in an automatic subroutine (LRM 13.5.2), and
// run when the caller asks for it in a static one. A formal bound by reference
// stands for the actual each call binds and holds no storage of its own, so it
// writes that actual whatever lifetime the subroutine gives its other items, a
// package's task as much as a module's.
TEST(LyraRun, AReferenceFormalOfAStaticSubroutineWritesItsActual) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "ref.sv",
      "package P;\n"
      "  task bump(ref int r);\n"
      "    r = r + 1;\n"
      "  endtask\n"
      "endpackage\n"
      "module Test;\n"
      "  int x = 1;\n"
      "  int y = 10;\n"
      "  task add_two(ref int r);\n"
      "    r = r + 2;\n"
      "  endtask\n"
      "  initial begin\n"
      "    P::bump(x);\n"
      "    P::bump(y);\n"
      "    add_two(x);\n"
      "    if (x !== 4 || y !== 11)\n"
      "      $fatal(1, \"the actuals read %0d and %0d, expected 4 and 11\", x, "
      "y);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  const auto strict = RunLyraFrom(lyra, *tmp_or, "check --top Test ref.sv");
  EXPECT_THAT(strict, ExitedWithCode(Ne(0)))
      << "the default reading accepted it";

  for (const char* backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "run --backend {} --compat all --top Test ref.sv", backend));
    ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
        << backend << ": " << run.stdout_text;
  }
}

// Data is declared before it is used (LRM 6.5), and the front end still takes a
// package variable whose initializer names, through a subroutine declared
// after it, that subroutine's static. A namespace's every variable is one cell
// before anything of the namespace is evaluated, so the name reaches that
// cell, which holds its type's default until something writes it.
TEST(LyraRun, APackageInitializerNamesALaterSubroutinesStatic) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "ahead.sv",
      "package P;\n"
      "  int ahead = stash.kept + 1;\n"
      "  function automatic void stash(int v);\n"
      "    static int kept;\n"
      "    kept = v;\n"
      "  endfunction\n"
      "endpackage\n"
      "module Test;\n"
      "  initial begin\n"
      "    P::stash(7);\n"
      "    if (P::ahead !== 1 || P::stash.kept !== 7)\n"
      "      $fatal(1, \"read %0d and %0d, expected 1 and 7\", P::ahead,\n"
      "             P::stash.kept);\n"
      "    $display(\"All checks passed\");\n"
      "  end\n"
      "endmodule\n");
  for (const char* backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test ahead.sv", backend));
    ASSERT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    EXPECT_NE(run.stdout_text.find("All checks passed"), std::string::npos)
        << backend << ": " << run.stdout_text;
  }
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
// whole array names nothing to order; its elements, or a queue's size, do. The
// front end refuses it, and a tolerant reading that relaxes the error lends the
// ordering no meaning either, so the compiler refuses it in its own words, on
// either side of `before`.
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
  WriteFile(
      *tmp_or / "before.sv",
      "class Delays;\n"
      "  rand int lo;\n"
      "  rand int q[$];\n"
      "  constraint c { solve q before lo; }\n"
      "endclass\n"
      "module Test;\n"
      "  Delays d;\n"
      "  initial begin\n"
      "    d = new;\n"
      "    void'(d.randomize());\n"
      "  end\n"
      "endmodule\n");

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
           Refused{.file = "before.sv", .at = "before.sv:4:24: "},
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
// each backend failing in a vocabulary of its own. Waiting for events in a
// given order (LRM 15.5.4) is such a construct, in a procedure and in a task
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
        .body = "  event a, b;\n  initial wait_order(a, b);\n"},
       {.name = "in-a-task",
        .body = "  event a, b;\n  task t(); wait_order(a, b); endtask\n"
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
    EXPECT_FALSE(std::filesystem::exists(*tmp_or / out / "Test.cpp"))
        << position.name << ": the refused unit was written anyway";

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
  EXPECT_NE(declared.stderr_text.find("library 'hollow'"), std::string::npos)
      << declared.stderr_text;
  EXPECT_NE(
      declared.stderr_text.find("declares no source files"), std::string::npos)
      << declared.stderr_text;
}

// A report a running design makes is placed at the statement that failed (LRM
// 20.10 asks this of a severity task, and a run-time error of the design is
// reported the same way): a null handle reached inside a constructor or after
// a wait, and a severity task, each name their own line, and a report raised
// inside the tool's own text -- the library classes of LRM 15 -- names the
// design's call that reached it, since the library's lines mean nothing to
// whoever wrote the call. A report the design's code makes names the scope
// that code is written in, a named block here (LRM 20.10), and a failure the
// tool raises names the procedure that was running. Both backends place every
// report alike.
TEST(LyraRun, AReportIsPlacedAtTheStatementThatMadeIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // Each report placed at the statement that made it, however deep in the
  // library it is raised -- a growth of a bounded queue, a write through an
  // index naming no element of a queue held by a variable or by a local, a
  // load that cannot open its file -- or however late, as a `unique` violation
  // reported where the time step's checks mature (LRM 12.4.2.1).
  WriteFile(
      *tmp_or / "placed.sv",
      "class D;\n"
      "  int v;\n"
      "  virtual function int vf();\n"
      "    return v;\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  typedef enum {A, B} e_t;\n"
      "  semaphore s = new(1);\n"
      "  int q[$:1];\n"
      "  int m[2];\n"
      "  int x = 2;\n"
      "  e_t e;\n"
      "  D d;\n"
      "  initial begin : b\n"
      "    $info(\"first\");\n"
      "    $warning(\"second\");\n"
      "    s.get(-1);\n"
      "    q.push_back(1);\n"
      "    q.push_back(2);\n"
      "    q.push_back(3);\n"
      "    q[5] = 1;\n"
      "    begin automatic int local_q[$]; local_q[-1] = 1; end\n"
      "    $readmemh(\"no_such_file.mem\", m);\n"
      "    unique case (x)\n"
      "      0: ;\n"
      "      1: ;\n"
      "    endcase\n"
      "    assert (x == 0);\n"
      "    $cast(e, 5);\n"
      "    #1;\n"
      "    $display(\"%0d\", d.vf());\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test placed.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stderr_text;
    for (const std::string_view placed :
         {"placed.sv:16:5: info: first\nnote: in 'Test.b' at time 0",
          "placed.sv:17:5: warning: second\nnote: in 'Test.b' at time 0",
          "placed.sv:18:5: error: a 'semaphore' cannot be asked for a negative "
          "number of keys\nnote: in 'Test' at time 0",
          "placed.sv:21:5: warning: a bounded queue grew past its declared "
          "bound, and the elements past it were dropped\nnote: in 'Test' at "
          "time 0",
          "placed.sv:22:5: warning: a queue was written at an invalid index, "
          "and the write was ignored\nnote: in 'Test' at time 0",
          "placed.sv:23:37: warning: a queue was written at an invalid index, "
          "and the write was ignored\nnote: in 'Test' at time 0",
          "placed.sv:24:5: error: '$readmemh' cannot open the file "
          "'no_such_file.mem'\nnote: in 'Test' at time 0",
          "placed.sv:25:5: warning: 'unique' violation; no case item "
          "matched\nnote: in 'Test.b' at time 0",
          "placed.sv:29:5: error: assertion failed\nnote: in 'Test.b' at time "
          "0",
          "placed.sv:30:5: error: the '$cast' assignment is invalid, so the "
          "destination is left unchanged\nnote: in 'Test.b' at time 0",
          "placed.sv:32:21: error: a member reached through a null object "
          "handle\nnote: in 'Test' at time 1"}) {
      EXPECT_NE(run.stderr_text.find(placed), std::string::npos)
          << backend << ": no '" << placed << "' in: " << run.stderr_text;
    }
  }

  // A null handle reached inside a constructor names the constructor's line.
  WriteFile(
      *tmp_or / "constructed.sv",
      "class D; int v; endclass\n"
      "class C;\n"
      "  D d;\n"
      "  function new();\n"
      "    d.v = 1;\n"
      "  endfunction\n"
      "endclass\n"
      "module Test;\n"
      "  C c;\n"
      "  initial begin\n"
      "    #2;\n"
      "    c = new;\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test constructed.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            "constructed.sv:5:5: error: a member reached through a null "
            "object handle\nnote: in 'Test' at time 2"),
        std::string::npos)
        << backend << ": " << run.stderr_text;
  }
}

// A dump file that cannot be opened fails the task that asked for it, at the
// end of its time step, and what else that time step asked of the dump finds
// none (LRM 21.7.1.2, 21.7.3.1). One that opens and then cannot be written
// fails that task too, with the system's reason, whether the run finds out
// while it goes on or only as the file is ended, in VCD and in FST.
TEST(LyraRun, ADumpThatCannotBeOpenedOrWrittenFailsTheTaskThatAskedForIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "dump_refused.sv",
      "module Test;\n"
      "  initial begin\n"
      "    $dumpfile(\"no_such_dir/x.vcd\");\n"
      "    $dumpvars;\n"
      "    $dumpoff;\n"
      "    $dumpports(Test, \"no_such_dir/x.evcd\");\n"
      "    $dumpportsoff(\"no_such_dir/x.evcd\");\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test dump_refused.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(1)) << backend << ": " << run.stderr_text;
    for (const std::string_view placed :
         {"dump_refused.sv:4:5: error: the dump file 'no_such_dir/x.vcd' could "
          "not be opened",
          "dump_refused.sv:6:5: error: the dump file 'no_such_dir/x.evcd' "
          "could not be opened"}) {
      EXPECT_NE(run.stderr_text.find(placed), std::string::npos)
          << backend << ": no '" << placed << "' in: " << run.stderr_text;
    }
  }

  // Few enough changes that nothing reaches the file before it is ended, and
  // enough that the run is still going when the first write fails.
  for (const int steps : {2, 100000}) {
    WriteFile(
        *tmp_or / "dump_full.sv", std::format(
                                      "module Test;\n"
                                      "  int count;\n"
                                      "  initial begin\n"
                                      "    $dumpfile(\"/dev/full\");\n"
                                      "    $dumpvars;\n"
                                      "    repeat ({}) #1 count = count + 1;\n"
                                      "  end\n"
                                      "endmodule\n",
                                      steps));
    for (const std::string_view backend : {"llvm", "cpp"}) {
      const auto run = RunLyraFrom(
          lyra, *tmp_or,
          std::format("run --backend {} --top Test dump_full.sv", backend));
      EXPECT_THAT(run, ExitedWithCode(1))
          << backend << ", " << steps << " steps: " << run.stderr_text;
      EXPECT_TRUE(run.stderr_text.contains(
          "dump_full.sv:5:5: error: the dump file '/dev/full' could not be "
          "written ("))
          << backend << ", " << steps << " steps: " << run.stderr_text;
    }
  }

  // An FST file is written beside working files of its own, so the system is
  // made to refuse it by a bound on how large a file may grow, past which a
  // write fails rather than ending the program.
  WriteFile(
      *tmp_or / "dump_fst.sv",
      "module Test;\n"
      "  int count;\n"
      "  initial begin\n"
      "    $dumpfile(\"refused.fst\");\n"
      "    $dumpvars;\n"
      "    repeat (2) #1 count = count + 1;\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto program = *tmp_or / std::format("fst_{}", backend);
    const auto built = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} --top Test -o '{}' dump_fst.sv", backend,
            program.string()));
    ASSERT_THAT(built, ExitedWithCode(0))
        << backend << ": " << built.stderr_text;
    const auto run = RunShellScript(
        R"(cd "$1" && trap '' XFSZ && ulimit -f 0 && exec "$0")",
        std::vector<std::string>{program.string(), tmp_or->string()});
    EXPECT_THAT(run, ExitedWithCode(1)) << backend << ": " << run.stderr_text;
    EXPECT_TRUE(run.stderr_text.contains(
        "dump_fst.sv:5:5: error: the dump file 'refused.fst' could not be "
        "written ("))
        << backend << ": " << run.stderr_text;
  }
}

// Output a run wrote and the system refused, where the design was never told
// of it by `$ferror`, is reported as the run ends, and the run fails; a
// design that asked and was answered handles it itself. Standard output is a
// destination like any other, while a report Lyra makes on the error stream
// is no output of the design's.
TEST(LyraRun, OutputLostAndNeverToldOfFailsTheRun) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto writing_to_full = [](std::string_view after) {
    return std::format(
        "module Test;\n"
        "  int fd, code;\n"
        "  string reason;\n"
        "  initial begin\n"
        "    fd = $fopen(\"/dev/full\", \"w\");\n"
        "    $fdisplay(fd, \"a line\");\n"
        "    $fflush(fd);\n"
        "{}"
        "  end\n"
        "endmodule\n",
        after);
  };
  WriteFile(*tmp_or / "lost.sv", writing_to_full(""));
  WriteFile(
      *tmp_or / "asked.sv",
      writing_to_full("    code = $ferror(fd, reason);\n"));
  WriteFile(
      *tmp_or / "printed.sv",
      "module Test;\n"
      "  initial $display(\"a line\");\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "warned.sv",
      "module Test;\n"
      "  initial $warning(\"a report\");\n"
      "endmodule\n");

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto lost = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test lost.sv", backend));
    EXPECT_THAT(lost, ExitedWithCode(1)) << backend << ": " << lost.stderr_text;
    EXPECT_TRUE(lost.stderr_text.contains(
        "error: output written to '/dev/full' was lost ("))
        << backend << ": " << lost.stderr_text;
    EXPECT_TRUE(lost.stderr_text.contains(
        "note: ask '$ferror' after writing to handle it in the design"))
        << backend << ": " << lost.stderr_text;

    const auto asked = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test asked.sv", backend));
    EXPECT_THAT(asked, ExitedWithCode(0))
        << backend << ": " << asked.stderr_text;
    EXPECT_FALSE(asked.stderr_text.contains("was lost"))
        << backend << ": " << asked.stderr_text;

    const auto program = *tmp_or / std::format("printed_{}", backend);
    const auto built = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} --top Test -o '{}' printed.sv", backend,
            program.string()));
    ASSERT_THAT(built, ExitedWithCode(0))
        << backend << ": " << built.stderr_text;
    const auto printed = RunShellScript(
        R"(exec "$0" > /dev/full)", std::vector<std::string>{program.string()});
    EXPECT_THAT(printed, ExitedWithCode(1))
        << backend << ": " << printed.stderr_text;
    EXPECT_TRUE(printed.stderr_text.contains(
        "error: output written to standard output was lost ("))
        << backend << ": " << printed.stderr_text;

    const auto reporter = *tmp_or / std::format("warned_{}", backend);
    const auto built_reporter = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} --top Test -o '{}' warned.sv", backend,
            reporter.string()));
    ASSERT_THAT(built_reporter, ExitedWithCode(0))
        << backend << ": " << built_reporter.stderr_text;
    const auto warned = RunShellScript(
        R"(exec "$0" 2> /dev/full)",
        std::vector<std::string>{reporter.string()});
    EXPECT_THAT(warned, ExitedWithCode(0)) << backend;
  }
}

// Work a process deferred runs while no process does, often after that
// process has ended, and its report names the instance of the procedure that
// made it all the same (LRM 20.10): a nonblocking update, one a fork made, a
// `$strobe` argument, a dump starting at the end of the time step (LRM 21.7),
// a tick of the property an `expect` waits for (LRM 16.17), whichever
// instance's process the tick's clock moved under, and a continuous
// assignment's delayed propagation (LRM 10.3.3). The coverage database,
// written once the run is over (LRM 19.9), is reported at the covergroup whose
// data it could not keep, in that covergroup's instance.
TEST(LyraRun, DeferredWorkReportsAtTheStatementThatDeferredIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto in_an_instance = [](std::string_view body) {
    return std::format(
        "class C;\n"
        "  int v;\n"
        "endclass\n"
        "module Sub;\n"
        "  C nul;\n"
        "  int q[$:1];\n"
        "  int big[$] = {{1, 2, 3}};\n"
        "  int d[];\n"
        "{}"
        "endmodule\n"
        "module Test;\n"
        "  bit clk;\n"
        "  Sub s();\n"
        "  initial #1 clk = 1;\n"
        "endmodule\n",
        body);
  };
  const std::string grew =
      "warning: a bounded queue grew past its declared bound, and the elements "
      "past it were dropped\nnote: in 'Test.s' at time 0";
  const std::string null_handle =
      "error: a member reached through a null object handle\nnote: in 'Test.s' "
      "at time 0";
  struct DeferredWork {
    std::string_view file;
    std::string_view body;
    std::string report;
  };
  const std::array<DeferredWork, 10> deferred_work{{
      {.file = "update.sv",
       .body = "  initial q <= big;\n",
       .report = "update.sv:9:11: " + grew},
      {.file = "null_update.sv",
       .body = "  initial nul.v <= 1;\n",
       .report = "null_update.sv:9:11: " + null_handle},
      {.file = "fork_update.sv",
       .body = "  initial begin\n"
               "    fork\n"
               "      q <= big;\n"
               "    join_none\n"
               "  end\n",
       .report = "fork_update.sv:11:7: " + grew},
      {.file = "fork_null_update.sv",
       .body = "  initial begin\n"
               "    fork\n"
               "      nul.v <= 1;\n"
               "    join_none\n"
               "  end\n",
       .report = "fork_null_update.sv:11:7: " + null_handle},
      {.file = "strobe.sv",
       .body = "  initial begin\n"
               "    d = new[3];\n"
               "    $strobe(\"%0d\", int'({<<{d}}));\n"
               "  end\n",
       .report = "strobe.sv:11:20: error: a bit-stream cast's operand does not "
                 "hold as many bits as its type\nnote: in 'Test.s' at time 0"},
      {.file = "dumpvars.sv",
       .body = "  initial begin\n"
               "    $dumpfile(\"/no/such/dir/x.vcd\");\n"
               "    $dumpvars;\n"
               "  end\n",
       .report = "dumpvars.sv:11:5: error: the dump file '/no/such/dir/x.vcd' "
                 "could not be opened\nnote: in 'Test.s' at time 0"},
      {.file = "dumpports.sv",
       .body = "  initial $dumpports(Test.s, \"/no/such/dir/x.evcd\");\n",
       .report = "dumpports.sv:9:11: error: the dump file "
                 "'/no/such/dir/x.evcd' could not be opened\nnote: in 'Test.s' "
                 "at time 0"},
      {.file = "delayed_assign.sv",
       .body = "  assign #1 q = big;\n",
       .report = "delayed_assign.sv:9:13: warning: a bounded queue grew past "
                 "its declared bound, and the elements past it were dropped\n"
                 "note: in 'Test.s' at time 1"},
      {.file = "coverage_database.sv",
       .body = "  bit on;\n"
               "  covergroup cg;\n"
               "    coverpoint on;\n"
               "  endgroup\n"
               "  cg g = new;\n"
               "  initial $set_coverage_db_name(\"/no/such/dir/x.db\");\n",
       .report = "coverage_database.sv:10:14: warning: cannot write the "
                 "coverage database '/no/such/dir/x.db'\nnote: in 'Test.s' at "
                 "time 1"},
      {.file = "expect.sv",
       .body = "  initial begin\n"
               "    d = new[3];\n"
               "    expect (@(posedge Test.clk) int'({<<{d}}) == 1);\n"
               "  end\n",
       .report = "expect.sv:11:33: error: a bit-stream cast's operand does not "
                 "hold as many bits as its type\nnote: in 'Test.s' at time 1"},
  }};
  for (const DeferredWork& work : deferred_work) {
    WriteFile(*tmp_or / work.file, in_an_instance(work.body));
    for (const std::string_view backend : {"llvm", "cpp"}) {
      const auto run = RunLyraFrom(
          lyra, *tmp_or,
          std::format("run --backend {} --top Test {}", backend, work.file));
      EXPECT_NE(run.stderr_text.find(work.report), std::string::npos)
          << backend << ": no '" << work.report << "' in: " << run.stderr_text;
    }
  }
}

// Every way a design writes to a bounded queue (LRM 7.10.5), each dropping
// elements and each said once, at the statement that wrote: a conversion the
// source never spells included, reached through a type's own operations or
// not, a declaration's initial value, which no process runs, and a
// property's, which a constructor runs.
TEST(LyraRun, AWriteToABoundedQueueIsReportedOnceWhereItWasWritten) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "bounded.sv",
      "typedef struct { int q[$:1]; } S;\n"
      "typedef int Bounded[$:1];\n"
      "function automatic Bounded made(int source[$]);\n"
      "  return source;\n"
      "endfunction\n"
      "function automatic void taken(input Bounded b);\n"
      "endfunction\n"
      "module Test;\n"
      "  int declared[$:1] = {1, 2, 3};\n"
      "  int big[$] = {1, 2, 3};\n"
      "  int inner[$:1];\n"
      "  int nested[$][$:1];\n"
      "  int free_nested[$][$];\n"
      "  S s;\n"
      "  Bounded each[2];\n"
      "  initial begin\n"
      "    inner = big;\n"
      "    inner = '{1, 2, 3};\n"
      "    inner = {big, 4};\n"
      "    s.q = big;\n"
      "    each[1] = big;\n"
      "    inner = {1, 2};\n"
      "    inner.insert(0, 5);\n"
      "    inner = {1, 2};\n"
      "    inner[2] = 5;\n"
      "    inner = big[0:2];\n"
      "    inner = made(big);\n"
      "    taken(big);\n"
      "    free_nested = '{'{1, 2, 3}};\n"
      "    nested = free_nested;\n"
      "    inner = {1, 2};\n"
      "    inner.push_front(5);\n"
      "    {>>{inner}} = 96'h0;\n"
      "    inner = {1, 2};\n"
      "    {>>{inner with [0:4]}} = 160'h0;\n"
      "    inner = {1, 2};\n"
      "    touched(inner[2]);\n"
      "  end\n"
      "  class Held;\n"
      "    static int source[$:5] = {1, 2, 3, 4};\n"
      "    int kept[$:1] = source;\n"
      "  endclass\n"
      "  Held held;\n"
      "  initial held = new;\n"
      "  function automatic void touched(ref int element);\n"
      "    element = 1;\n"
      "  endfunction\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test bounded.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    const std::string dropped =
        ": warning: a bounded queue grew past its declared bound, and the "
        "elements past it were dropped\n";
    EXPECT_EQ(
        run.stderr_text,
        std::format("bounded.sv:9:23{0}note: in 'Test' at time 0\n", dropped) +
            std::format(
                "bounded.sv:17:13{0}note: in 'Test' at time 0\n"
                "bounded.sv:18:13{0}note: in 'Test' at time 0\n"
                "bounded.sv:19:13{0}note: in 'Test' at time 0\n"
                "bounded.sv:20:11{0}note: in 'Test' at time 0\n"
                "bounded.sv:21:15{0}note: in 'Test' at time 0\n"
                "bounded.sv:23:5{0}note: in 'Test' at time 0\n"
                "bounded.sv:25:5{0}note: in 'Test' at time 0\n"
                "bounded.sv:26:13{0}note: in 'Test' at time 0\n"
                "bounded.sv:4:10{0}note: in 'Test' at time 0\n"
                "bounded.sv:28:11{0}note: in 'Test' at time 0\n"
                "bounded.sv:30:14{0}note: in 'Test' at time 0\n"
                "bounded.sv:32:5{0}note: in 'Test' at time 0\n"
                "bounded.sv:33:5{0}note: in 'Test' at time 0\n"
                "bounded.sv:35:5{0}note: in 'Test' at time 0\n"
                "bounded.sv:37:5{0}note: in 'Test' at time 0\n"
                "bounded.sv:41:21{0}note: in 'Test' at time 0\n",
                dropped))
        << backend;
  }
}

// A failure found under a type's table names the statement all the same: a
// stream read into a queue of structures, whose elements the library builds
// through the table, drops what a queue in one cannot hold (LRM 7.10.5), and
// a count over a queue of structures reaches a handle it cannot read as bits.
// The table's functions are handed no place, on either backend.
TEST(LyraRun, AFailureUnderATypesTableNamesTheStatement) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "under_a_table.sv",
      "typedef struct { int q[$:1]; } S;\n"
      "class C;\n"
      "endclass\n"
      "typedef struct { C c; } H;\n"
      "module Test;\n"
      "  S list[$];\n"
      "  H held[$];\n"
      "  int bits[$] = {1, 2, 3};\n"
      "  initial begin\n"
      "    automatic int n;\n"
      "    list = {<<{bits}};\n"
      "    held.push_back('{c: null});\n"
      "    n = $countbits(held, '1);\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test under_a_table.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stderr_text;
    EXPECT_EQ(
        run.stderr_text,
        "under_a_table.sv:11:12: warning: a bounded queue grew past its "
        "declared bound, and the elements past it were dropped\n"
        "note: in 'Test' at time 0\n"
        "under_a_table.sv:13:9: error: streaming the object a class handle "
        "refers to is not yet supported\n"
        "note: in 'Test' at time 0\n")
        << backend;
  }
}

// A write to a queue's slice of another count than the array written fails
// the design there, at the statement a process wrote and at one a function
// wrote alike (LRM 7.6, 7.10.1).
TEST(LyraRun, AQueueSliceOfAnotherCountFailsWhereItWasWritten) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "slice_in_process.sv",
      "module Test;\n"
      "  int q[$] = {1, 2, 3};\n"
      "  int big[$] = {1, 2, 3};\n"
      "  initial q[0:1] = big;\n"
      "endmodule\n");
  WriteFile(
      *tmp_or / "slice_in_function.sv",
      "module Test;\n"
      "  int q[$] = {1, 2, 3};\n"
      "  int big[$] = {1, 2, 3};\n"
      "  function automatic void write();\n"
      "    q[0:1] = big;\n"
      "  endfunction\n"
      "  initial write();\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    for (const auto& [file, placed] :
         {std::pair{"slice_in_process.sv", "slice_in_process.sv:4:11"},
          std::pair{"slice_in_function.sv", "slice_in_function.sv:5:5"}}) {
      const auto run = RunLyraFrom(
          lyra, *tmp_or,
          std::format("run --backend {} --top Test {}", backend, file));
      EXPECT_THAT(run, ExitedWithCode(Ne(0)))
          << backend << ": " << run.stderr_text;
      EXPECT_NE(
          run.stderr_text.find(
              std::format(
                  "{}: error: a slice of a queue holding 2 elements cannot be "
                  "assigned an array of 3",
                  placed)),
          std::string::npos)
          << backend << ": " << run.stderr_text;
    }
  }
}

// A report names the file `__FILE__ names at that place (LRM 20.10, 22.13),
// a path where the design was named by one, and what a `line directive states
// once one has.
TEST(LyraRun, AReportNamesTheFileItsPlaceExpandsTo) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  std::filesystem::create_directories(*tmp_or / "rtl");
  WriteFile(
      *tmp_or / "rtl" / "named.sv",
      "module Test;\n"
      "  initial begin\n"
      "    $display(\"%s\", `__FILE__);\n"
      "    $info(\"here\");\n"
      "`line 40 \"elsewhere.sv\" 0\n"
      "    $display(\"%s\", `__FILE__);\n"
      "    $info(\"there\");\n"
      "  end\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test rtl/named.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    EXPECT_NE(
        run.stdout_text.find("rtl/named.sv\nelsewhere.sv\n"), std::string::npos)
        << backend << ": " << run.stdout_text;
    EXPECT_NE(
        run.stderr_text.find("rtl/named.sv:4:5: info: here"), std::string::npos)
        << backend << ": " << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find("elsewhere.sv:41:5: info: there"),
        std::string::npos)
        << backend << ": " << run.stderr_text;
  }
}

// An immediate cover statement is one goal in each instance of the scope
// declaring it, as LRM clause 39 gives each assertion one handle per instance,
// a class a module declares among them, and one for the class or the program
// where a package's class method or subroutine declares it, each
// specialization of a parameterized class its own (LRM 16.3). Every goal is
// reported in the order the goals were registered, one never reached as
// evaluated no times, and a deferred cover's evaluation a flush withdraws is
// not counted (LRM 16.4). A goal is named by its place and the instance
// holding it, and goals of one holder at one place -- a macro writing several,
// or a class's specializations -- are numbered.
TEST(LyraRun, ACoverGoalIsItsStatementInEachInstance) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "cover.sv",
      "`define TWO(x) cover (x); cover (!(x));\n"
      "`define BOTH `TWO(a) `TWO(b)\n"
      "`define DUP(s) s s\n"
      "package P;\n"
      "  bit p = 1;\n"
      "  function automatic void f();\n"
      "    cover (p);\n"
      "    cover #0 (p);\n"
      "  endfunction\n"
      "  function automatic void never();\n"
      "    cover (p);\n"
      "  endfunction\n"
      "  class K;\n"
      "    function void m();\n"
      "      cover (p);\n"
      "      cover final (p);\n"
      "    endfunction\n"
      "  endclass\n"
      "  class Unused;\n"
      "    function void m();\n"
      "      cover (p);\n"
      "    endfunction\n"
      "  endclass\n"
      "  class S #(int N = 1);\n"
      "    function void m();\n"
      "      cover (p);\n"
      "    endfunction\n"
      "  endclass\n"
      "endpackage\n"
      "module M #(parameter int W = 1);\n"
      "  bit a = 1;\n"
      "  bit b = 0;\n"
      "  class Local;\n"
      "    function void m();\n"
      "      cover (a);\n"
      "    endfunction\n"
      "  endclass\n"
      "  task automatic t();\n"
      "    cover (b);\n"
      "    cover #0 (a);\n"
      "  endtask\n"
      "  initial begin\n"
      "    Local l;\n"
      "    l = new;\n"
      "    `TWO(a)\n"
      "    l.m();\n"
      "    t();\n"
      "  end\n"
      "endmodule\n"
      "module Test;\n"
      "  bit a = 1;\n"
      "  bit b = 0;\n"
      "  bit x = 0;\n"
      "  bit y = 0;\n"
      "  M #(.W(1)) m1();\n"
      "  M #(.W(1)) m2();\n"
      "  M #(.W(9)) m3();\n"
      "  for (genvar i = 0; i < 2; i++) begin : g\n"
      "    initial cover (a);\n"
      "  end\n"
      "  always @(x or y) cover #0 (x == y);\n"
      "  initial begin\n"
      "    P::K k;\n"
      "    P::S #(1) s1;\n"
      "    P::S #(2) s2;\n"
      "    k = new;\n"
      "    s1 = new;\n"
      "    s2 = new;\n"
      "    cover (a); cover (b);\n"
      "    `BOTH\n"
      "    `DUP(cover (a);)\n"
      "    cover #0 (a);\n"
      "    cover final (b);\n"
      "    P::f();\n"
      "    k.m();\n"
      "    s1.m();\n"
      "    s2.m();\n"
      "    if (b) cover (b);\n"
      "    #1 x = 1;\n"
      "    #0 y = 1;\n"
      "  end\n"
      "endmodule\n");

  std::string expected;
  for (const std::string_view goal :
       {"7:5: cover evaluated 1, succeeded 1",
        "8:5: cover evaluated 1, succeeded 1",
        "11:5: cover evaluated 0, succeeded 0",
        "15:7: cover evaluated 1, succeeded 1",
        "16:7: cover evaluated 1, succeeded 1",
        "21:7: cover evaluated 0, succeeded 0",
        "26:7: cover 1 of 2 evaluated 1, succeeded 1",
        "26:7: cover 2 of 2 evaluated 1, succeeded 1",
        "61:20: cover in 'Test' evaluated 1, succeeded 1",
        "69:5: cover in 'Test' evaluated 1, succeeded 1",
        "69:16: cover in 'Test' evaluated 1, succeeded 0",
        "70:5: cover 1 of 4 in 'Test' evaluated 1, succeeded 1",
        "70:5: cover 2 of 4 in 'Test' evaluated 1, succeeded 0",
        "70:5: cover 3 of 4 in 'Test' evaluated 1, succeeded 0",
        "70:5: cover 4 of 4 in 'Test' evaluated 1, succeeded 1",
        "71:10: cover 1 of 2 in 'Test' evaluated 1, succeeded 1",
        "71:10: cover 2 of 2 in 'Test' evaluated 1, succeeded 1",
        "72:5: cover in 'Test' evaluated 1, succeeded 1",
        "73:5: cover in 'Test' evaluated 1, succeeded 0",
        "78:12: cover in 'Test' evaluated 0, succeeded 0",
        "59:13: cover in 'Test.g[0]' evaluated 1, succeeded 1",
        "59:13: cover in 'Test.g[1]' evaluated 1, succeeded 1"}) {
    expected += std::format("cover.sv:{}\n", goal);
  }
  for (const std::string_view instance : {"m1", "m2", "m3"}) {
    for (const std::string_view goal :
         {"39:5: cover in 'Test.{}' evaluated 1, succeeded 0",
          "40:5: cover in 'Test.{}' evaluated 1, succeeded 1",
          "45:5: cover 1 of 2 in 'Test.{}' evaluated 1, succeeded 1",
          "45:5: cover 2 of 2 in 'Test.{}' evaluated 1, succeeded 0",
          "35:7: cover in 'Test.{}' evaluated 1, succeeded 1"}) {
      expected += std::format(
          "cover.sv:{}\n", std::vformat(goal, std::make_format_args(instance)));
    }
  }

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test cover.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    EXPECT_EQ(run.stdout_text, expected) << backend;
  }
}

// An observed deferred assertion reached in the Postponed region, here from a
// final deferred assertion's action, has no Observed region left to mature in
// (LRM 16.4.1), and the failure names the statement where it is written.
TEST(LyraRun, AnObservedDeferredAssertionReachedTooLateNamesItself) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "late.sv",
      "module Test;\n"
      "  bit a = 1;\n"
      "  function automatic void act();\n"
      "    assert #0 (!a);\n"
      "  endfunction\n"
      "  initial assert final (a) act();\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Test late.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(1)) << backend << ": " << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            "late.sv:4:5: error: an observed deferred assertion cannot be "
            "reached once"),
        std::string::npos)
        << backend << ": " << run.stderr_text;
  }
}

// A task an interface leaves to a connected module has no body of its own, so
// a failure of what the tool writes for it -- no module defining an `extern
// forkjoin` task that is called (LRM 25.7.4) -- names the call, from another
// unit than the interface's.
TEST(LyraRun, AnExternTaskWithNoDefinitionNamesTheCall) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  WriteFile(
      *tmp_or / "extern.sv",
      "interface Bus;\n"
      "  extern forkjoin task Ping();\n"
      "endinterface\n"
      "module Top;\n"
      "  Bus bus ();\n"
      "  initial bus.Ping();\n"
      "endmodule\n");
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        std::format("run --backend {} --top Top extern.sv", backend));
    EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    EXPECT_EQ(
        run.stderr_text,
        "extern.sv:6:11: error: no connected module defines the task 'Ping'\n"
        "note: in 'Top' at time 0\n")
        << backend;
  }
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

// A build asked to leave the design's assertions out of it checks none of them,
// and the design computes what it computes with them checked, since an
// assertion validates a behavior of the design rather than producing one
// (LRM 16.2). What an assertion's action declares leaves with it, wherever the
// assertion is written, so a dump of the design records none of it, an
// `always_comb` calling the function that holds it has nothing of it to leave
// out of its list, and a name elsewhere reaching it -- in the unit or from
// another -- is refused for reading what exists only while checked. A `disable`
// or an assertion control task naming what was left out reaches nothing of the
// design, and does nothing.
TEST(LyraRun, ABuildLeavingAssertionsOutComputesWhatTheDesignComputes) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "package P;\n"
      << "  function automatic int f();\n"
      << "    a_in_package: assert (0) else begin : fact\n"
      << "      static int in_package;\n"
      << "      in_package = in_package + 1;\n"
      << "    end\n"
      << "    return 0;\n"
      << "  endfunction\n"
      << "  function automatic int g();\n"
      << "    a_in_listed: assert (0) else begin : noted\n"
      << "      static int in_listed;\n"
      << "      in_listed = in_listed + 1;\n"
      << "    end\n"
      << "    return 0;\n"
      << "  endfunction\n"
      << "endpackage\n"
      << "class C;\n"
      << "  task t();\n"
      << "    a_in_method: assert (0) else begin\n"
      << "      static int in_method;\n"
      << "      in_method = in_method + 1;\n"
      << "    end\n"
      << "  endtask\n"
      << "endclass\n"
      << "module Test;\n"
      << "  logic clk = 0;\n"
      << "  int ticks = 0;\n"
      << "  task u();\n"
      << "    a_in_task: assert (0) else begin\n"
      << "      static int in_task;\n"
      << "      in_task = in_task + 1;\n"
      << "    end\n"
      << "  endtask\n"
      << "  initial begin\n"
      << "    static C c = new;\n"
      << "    c.t();\n"
      << "    u();\n"
      << "    void'(P::f());\n"
      << "  end\n"
      << "  int from_package;\n"
      << "  always_comb from_package = P::g() + ticks;\n"
      << "  initial repeat (4) #5 clk = ~clk;\n"
      << "  always_ff @(posedge clk) ticks <= ticks + 1;\n"
      << "  a_concurrent: assert property (@(posedge clk) ticks < 0)\n"
      << "    else $fatal(1, \"a concurrent assertion was checked\");\n"
      << "  a_counting: assert property (@(posedge clk) ticks < 0)\n"
      << "    else begin : act\n"
      << "      int failures;\n"
      << "      failures = failures + 1;\n"
      << "      $fatal(1, \"an assertion with a block was checked\");\n"
      << "    end\n"
      << "  initial begin : p\n"
      << "    a_procedural: assert property (@(posedge clk) ticks < 0)\n"
      << "      else begin : pact\n"
      << "        static int seen;\n"
      << "        seen = seen + 1;\n"
      << "      end\n"
      << "  end\n"
      << "  initial begin\n"
      << "    $dumpfile(\"" << (*tmp_or / "left_out.vcd").string() << "\");\n"
      << "    $dumpvars;\n"
      << "    a_immediate: assert (ticks < 0)\n"
      << "      else $fatal(1, \"an immediate assertion was checked\");\n"
      << "    a_immediate_counting: assert (ticks < 0)\n"
      << "      else begin : iact\n"
      << "        static int in_immediate;\n"
      << "        in_immediate = in_immediate + 1;\n"
      << "      end\n"
      << "  end\n"
      << "  initial begin\n"
      << "    #1;\n"
      << "    $assertoff(0, a_counting);\n"
      << "    $asserton(0, Test.a_counting.act);\n"
      << "    disable a_counting.act;\n"
      << "    disable p.a_procedural.pact;\n"
      << "  end\n"
      << "  final $display(\"ticks=%0d\", ticks);\n"
      << "endmodule\n";

  const std::vector<std::string> args = {"run",          "--backend", "llvm",
                                         "--assertions", "skip",      "--top",
                                         "Test",         src.string()};
  const auto run = RunChildProcess(lyra, args);
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stdout_text.find("ticks=2"), std::string::npos)
      << run.stdout_text;
  std::ifstream dumped(*tmp_or / "left_out.vcd");
  const std::string dump{
      std::istreambuf_iterator<char>(dumped), std::istreambuf_iterator<char>()};
  EXPECT_TRUE(dump.contains("ticks")) << dump;
  EXPECT_FALSE(dump.contains("failures")) << dump;
  EXPECT_FALSE(dump.contains("seen")) << dump;
  EXPECT_FALSE(dump.contains("in_immediate")) << dump;
  EXPECT_FALSE(dump.contains("in_task")) << dump;
  EXPECT_FALSE(dump.contains("in_listed")) << dump;
  EXPECT_EQ(run.stdout_text.find("was checked"), std::string::npos)
      << run.stdout_text;
  EXPECT_EQ(run.stderr_text.find("was checked"), std::string::npos)
      << run.stderr_text;

  const auto reading = *tmp_or / "reading.sv";
  std::ofstream(reading)
      << "module Test;\n"
      << "  logic clk = 0;\n"
      << "  a: assert property (@(posedge clk) 0) else begin : act\n"
      << "    int failures;\n"
      << "    failures = failures + 1;\n"
      << "  end\n"
      << "  final $display(\"%0d\", a.act.failures);\n"
      << "endmodule\n";
  const std::vector<std::string> reading_args = {
      "run",  "--backend", "llvm", "--assertions",
      "skip", "--top",     "Test", reading.string()};
  const auto refused = RunChildProcess(lyra, reading_args);
  EXPECT_THAT(refused, ExitedWithCode(1)) << refused.stderr_text;
  EXPECT_TRUE(refused.stderr_text.contains(
      "error: 'failures' is declared in an assertion that '--assertions "
      "skip' leaves out of the design"))
      << refused.stderr_text;

  const auto reaching = *tmp_or / "reaching.sv";
  std::ofstream(reaching)
      << "module Leaf;\n"
      << "  logic clk = 0;\n"
      << "  a: assert property (@(posedge clk) 0) else begin : act\n"
      << "    int failures;\n"
      << "    failures = failures + 1;\n"
      << "  end\n"
      << "endmodule\n"
      << "module Test;\n"
      << "  Leaf u();\n"
      << "  final $display(\"%0d\", u.a.act.failures);\n"
      << "endmodule\n";
  const std::vector<std::string> reaching_args = {
      "run",  "--backend", "llvm", "--assertions",
      "skip", "--top",     "Test", reaching.string()};
  const auto refused_across = RunChildProcess(lyra, reaching_args);
  EXPECT_THAT(refused_across, ExitedWithCode(1)) << refused_across.stderr_text;
  EXPECT_TRUE(refused_across.stderr_text.contains(
      "error: 'failures' is declared in an assertion that '--assertions "
      "skip' leaves out of the design"))
      << refused_across.stderr_text;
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

// A built program is dumped as the run's own options ask, with no build
// between: a file, the part of the design under a path, stretches of time,
// and nothing at all. The design's own `$dumpvars` in time step 0 takes the
// dump over, choosing what it records and writing to its own `$dumpfile`, and
// `force` hands it back to the options.
TEST(LyraRun, TheRunsOptionsChooseWhatIsDumped) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  const auto quiet = dir / "quiet.sv";
  std::ofstream(quiet) << "module Test;\n"
                       << "  logic [3:0] a = 4'h1;\n"
                       << "  logic [3:0] b = 4'h2;\n"
                       << "  initial begin\n"
                       << "    #10 a = 4'h3;\n"
                       << "    #10 a = 4'h4;\n"
                       << "    #10 a = 4'h5;\n"
                       << "  end\n"
                       << "  initial begin : \\esc.blk\n"
                       << "    static logic [3:0] e = 4'h6;\n"
                       << "  end\n"
                       << "endmodule\n";
  // A variable of a package is named by the dump as a whole variable too,
  // which no instance holds: the package is a scope of its own beside the
  // tops, and each subroutine of it holding a static variable is a scope in
  // it. A variable declared outside every design element is one the
  // compilation unit's scope keeps, recorded the same way under `$unit`.
  const auto owning = dir / "owning.sv";
  std::ofstream(owning) << "logic [3:0] u = 4'h7;\n"
                        << "package p;\n"
                        << "  logic [3:0] v = 4'h9;\n"
                        << "  function automatic void touch();\n"
                        << "    static logic [1:0] s = 2'b10;\n"
                        << "  endfunction\n"
                        << "  task automatic tick();\n"
                        << "    static logic t = 1'b1;\n"
                        << "  endtask\n"
                        << "endpackage\n"
                        << "module Test;\n"
                        << "  logic [3:0] a = 4'h1;\n"
                        << "  logic [3:0] b = 4'h2;\n"
                        << "  logic [3:0] c = 4'h4;\n"
                        << "  logic [3:0] d = 4'h8;\n"
                        << "  initial begin\n"
                        << "    $dumpfile(\"" << (dir / "own.txt").string()
                        << "\");\n"
                        << "    $dumpvars(0, a);\n"
                        << "    $dumpvars(0, p::v);\n"
                        << "    #10 a = 4'h3;\n"
                        << "  end\n"
                        << "endmodule\n";

  // `$dumpvars` naming nothing is the whole design, whatever another call in
  // the same step names (LRM 21.7.1.2).
  const auto whole_and_one = dir / "whole_and_one.sv";
  std::ofstream(whole_and_one)
      << "module Test;\n"
      << "  logic [3:0] a = 4'h1;\n"
      << "  logic [3:0] b = 4'h2;\n"
      << "  initial begin\n"
      << "    $dumpfile(\"" << (dir / "whole_and_one.txt").string() << "\");\n"
      << "    $dumpvars;\n"
      << "    $dumpvars(0, a);\n"
      << "  end\n"
      << "endmodule\n";

  // What a block the source gave no name declares, and a named block inside
  // it, is recorded under the named scopes around it, which add no part for
  // that block, as `%m` prints it; no name given to the dump option reaches
  // either (LRM 9.3.4). An assertion's action is such a block too, and a name
  // reaches what a named one declares.
  const auto blocks = dir / "blocks.sv";
  std::ofstream(blocks)
      << "module Test;\n"
      << "  logic clk = 0;\n"
      << "  initial begin : nb\n"
      << "    begin\n"
      << "      static logic [3:0] un = 4'h5;\n"
      << "      begin : deep\n"
      << "        static logic [3:0] dv = 4'h6;\n"
      << "      end\n"
      << "    end\n"
      << "  end\n"
      << "  lbl: assert property (@(posedge clk) 1) else begin\n"
      << "    static logic [3:0] au = 4'h7;\n"
      << "  end\n"
      << "  named: assert property (@(posedge clk) 1) else\n"
      << "    begin : act\n"
      << "      static logic [3:0] an = 4'h8;\n"
      << "    end\n"
      << "endmodule\n";

  const auto run = [&](const std::filesystem::path& source,
                       const std::vector<std::string>& options,
                       std::string_view backend = "llvm") {
    std::vector<std::string> args = {
        "run",  "--backend",   std::string(backend),     "--top",
        "Test", "--cache-dir", (dir / "cache").string(), source.string(),
        "--"};
    args.insert(args.end(), options.begin(), options.end());
    return RunChildProcess(lyra, args);
  };
  const auto read = [](const std::filesystem::path& file) {
    std::ifstream in(file);
    return std::string(
        std::istreambuf_iterator<char>(in), std::istreambuf_iterator<char>());
  };
  const auto has = [](const std::string& text, std::string_view line) {
    return text.find(line) != std::string::npos;
  };

  {
    const auto file = dir / "whole.txt";
    const auto ran = run(quiet, {"+lyra+dump=" + file.string()});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(file);
    EXPECT_TRUE(has(text, "0ns Test.a = 0001")) << text;
    EXPECT_TRUE(has(text, "0ns Test.b = 0010")) << text;
    EXPECT_TRUE(has(text, "30ns Test.a = 0101")) << text;
  }
  {
    const auto file = dir / "scoped.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+scope=Test.b"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(file);
    EXPECT_TRUE(has(text, "0ns Test.b = 0010")) << text;
    EXPECT_FALSE(has(text, "Test.a")) << text;
  }
  {
    // A path is read as a hierarchical name is written (LRM 23.6), so a
    // block's escaped name takes its terminating space, and a path written
    // without it, or one naming nothing at all, names nothing and is ignored.
    const auto file = dir / "escaped.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(),
                    "+lyra+dump+scope=Test.\\esc.blk .e",
                    "+lyra+dump+scope=", "+lyra+dump+scope=Test.esc.blk.e"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(file);
    EXPECT_TRUE(has(text, "= 0110")) << text;
    EXPECT_FALSE(has(text, "Test.a")) << text;
    EXPECT_TRUE(has(ran.stderr_text, "the dump scope '' names no instance"))
        << ran.stderr_text;
    EXPECT_TRUE(
        has(ran.stderr_text, "the dump scope 'Test.esc.blk.e' names no"))
        << ran.stderr_text;
  }
  {
    // A path that is ignored selects nothing, so options that all are
    // ignored record nothing at all rather than the whole design.
    const auto file = dir / "nothing.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+scope="});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(file);
    EXPECT_FALSE(has(text, "Test.a")) << text;
    EXPECT_FALSE(has(text, "Test.b")) << text;
  }
  {
    const auto file = dir / "blocks.txt";
    const auto ran = run(blocks, {"+lyra+dump=" + file.string()});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(file);
    EXPECT_TRUE(has(text, "0ns Test.nb.un = 0101")) << text;
    EXPECT_TRUE(has(text, "0ns Test.nb.deep.dv = 0110")) << text;
    EXPECT_TRUE(has(text, "0ns Test.lbl.au = 0111")) << text;
    EXPECT_TRUE(has(text, "0ns Test.named.act.an = 1000")) << text;
  }
  {
    const auto file = dir / "blocks_action.txt";
    const auto ran = run(
        blocks,
        {"+lyra+dump=" + file.string(), "+lyra+dump+scope=Test.named.act.an"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(file);
    EXPECT_TRUE(has(text, "0ns Test.named.act.an = 1000")) << text;
    EXPECT_FALSE(has(text, "Test.nb.")) << text;
  }
  {
    const auto file = dir / "blocks_named.txt";
    const auto ran =
        run(blocks,
            {"+lyra+dump=" + file.string(), "+lyra+dump+scope=Test.nb.deep.dv",
             "+lyra+dump+scope=Test.nb.un"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    EXPECT_FALSE(has(read(file), "Test.nb.")) << read(file);
    EXPECT_TRUE(
        has(ran.stderr_text, "the dump scope 'Test.nb.deep.dv' names no"))
        << ran.stderr_text;
    EXPECT_TRUE(has(ran.stderr_text, "the dump scope 'Test.nb.un' names no"))
        << ran.stderr_text;
  }
  {
    const auto ran = run(whole_and_one, {});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(dir / "whole_and_one.txt");
    EXPECT_TRUE(has(text, "0ns Test.a = 0001")) << text;
    EXPECT_TRUE(has(text, "0ns Test.b = 0010")) << text;
  }
  {
    // Windows that overlap, nest and meet are one stretch: the dump is on
    // from 5ns up to 25ns, and what changes at its end is not recorded.
    const auto file = dir / "windowed.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+window=5ns:15ns",
                    "+lyra+dump+window=6ns:8ns", "+lyra+dump+window=12ns:18ns",
                    "+lyra+dump+window=18ns:25ns"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const std::string text = read(file);
    EXPECT_TRUE(has(text, "5ns $dumpvars")) << text;
    EXPECT_FALSE(has(text, "15ns $dumpoff")) << text;
    EXPECT_TRUE(has(text, "10ns Test.a = 0011")) << text;
    EXPECT_TRUE(has(text, "20ns Test.a = 0100")) << text;
    EXPECT_TRUE(has(text, "25ns $dumpoff")) << text;
    EXPECT_FALSE(has(text, "30ns Test.a")) << text;
  }
  {
    const auto file = dir / "none.txt";
    const auto ran =
        run(quiet, {"+lyra+dump=" + file.string(), "+lyra+dump+none"});
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    EXPECT_FALSE(std::filesystem::exists(file));
  }
  // What a package and the compilation unit's scope keep is stated by bodies
  // of their units, which each backend compiles as its own.
  for (const std::string_view backend : {"llvm", "cpp"}) {
    SCOPED_TRACE(backend);
    const std::string prefix = std::string(backend) + "_";
    {
      std::filesystem::remove(dir / "own.txt");
      const auto file = dir / (prefix + "taken.txt");
      const auto ran = run(owning, {"+lyra+dump=" + file.string()}, backend);
      ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      EXPECT_FALSE(std::filesystem::exists(file));
      const std::string text = read(dir / "own.txt");
      EXPECT_TRUE(has(text, "10ns Test.a = 0011")) << text;
      EXPECT_TRUE(has(text, "0ns p::v = 1001")) << text;
      EXPECT_FALSE(has(text, "Test.d")) << text;
      EXPECT_FALSE(has(text, "p::touch.s")) << text;
    }
    {
      std::filesystem::remove(dir / "own.txt");
      const auto file = dir / (prefix + "forced.txt");
      const auto ran = run(
          owning, {"+lyra+dump=" + file.string(), "+lyra+dump+force"}, backend);
      ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      EXPECT_FALSE(std::filesystem::exists(dir / "own.txt"));
      const std::string text = read(file);
      EXPECT_TRUE(has(text, "10ns Test.a = 0011")) << text;
      EXPECT_TRUE(has(text, "0ns p::v = 1001")) << text;
      EXPECT_TRUE(has(text, "0ns p::touch.s = 10")) << text;
      EXPECT_TRUE(has(text, "0ns p::tick.t = 1")) << text;
      EXPECT_TRUE(has(text, "package $unit\n")) << text;
      EXPECT_TRUE(has(text, "0ns $unit::u = 0111")) << text;
    }
    {
      // A path naming a package's variable is read after the package's name
      // and `::` (LRM 26.3).
      const auto file = dir / (prefix + "kept.txt");
      const auto ran =
          run(owning,
              {"+lyra+dump=" + file.string(), "+lyra+dump+force",
               "+lyra+dump+scope=p::touch.s"},
              backend);
      ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      const std::string text = read(file);
      EXPECT_TRUE(has(text, "0ns p::touch.s = 10")) << text;
      EXPECT_FALSE(has(text, "p::v")) << text;
      EXPECT_FALSE(has(text, "Test.a")) << text;
    }
    {
      // A path naming a package and nothing in it is read as a name handed to
      // the design is (LRM 23.6), and selects the package whole.
      const auto file = dir / (prefix + "package.txt");
      const auto ran =
          run(owning,
              {"+lyra+dump=" + file.string(), "+lyra+dump+force",
               "+lyra+dump+scope=p"},
              backend);
      ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
      const std::string text = read(file);
      EXPECT_TRUE(has(text, "0ns p::v = 1001")) << text;
      EXPECT_TRUE(has(text, "0ns p::touch.s = 10")) << text;
      EXPECT_TRUE(has(text, "0ns p::tick.t = 1")) << text;
      EXPECT_FALSE(has(text, "Test.a")) << text;
      EXPECT_FALSE(has(text, "$unit::u")) << text;
      EXPECT_FALSE(has(ran.stderr_text, "names no")) << ran.stderr_text;
    }
  }
}

// A program built with the runtime that counts its scheduling work says how
// many times it did each kind, so where a run's cost goes is read off one run.
// The counts are the runtime's, so both backends' programs write the same file;
// a program built without asking carries none of the counting.
TEST(LyraRun, TheRunCountsItsSchedulingWorkWhenAsked) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const std::filesystem::path dir = *tmp_or;

  // `d` reads `a` and, through two assignments, `a` again, so a change of `a`
  // runs it once before `c` has settled and once after. A nonblocking write,
  // a `#0`, a program's procedure and an event put work in other regions, and
  // a write of the half of `wide` that a wait does not read reaches its
  // membership and passes it over.
  WriteFile(
      dir / "work.sv",
      "program prog;\n"
      "  initial #10 $display(\"reactive\");\n"
      "endprogram\n"
      "module Test;\n"
      "  logic [3:0] a = 0;\n"
      "  wire [3:0] b, c, d;\n"
      "  assign b = a + 1;\n"
      "  assign c = b + 1;\n"
      "  assign d = a + c;\n"
      "  logic [3:0] q;\n"
      "  logic [7:0] wide = 0;\n"
      "  event e;\n"
      "  always @(d) q <= d;\n"
      "  always @(e) #0 q = 0;\n"
      "  always @(wide[7:4]) q = 1;\n"
      "  prog p();\n"
      "  initial begin\n"
      "    #1 a = 1;\n"
      "    #1 -> e;\n"
      "    #1 wide[3:0] = 4'h5;\n"
      "    #1 a = 2;\n"
      "  end\n"
      "endmodule\n");
  // Each assignment reads only the one before it.
  WriteFile(
      dir / "chain.sv",
      "module Test;\n"
      "  logic [3:0] a = 0;\n"
      "  wire [3:0] b, c, d;\n"
      "  assign b = a + 1;\n"
      "  assign c = b + 1;\n"
      "  assign d = c + 1;\n"
      "  initial begin\n"
      "    #1 a = 1;\n"
      "    #1 a = 2;\n"
      "  end\n"
      "endmodule\n");

  const auto run = [&](std::string_view source, std::string_view backend,
                       const std::string& stats,
                       std::string_view build = "--runtime-statistics") {
    return RunLyraFrom(
        lyra, dir,
        std::format(
            "run --backend {} {} --top Test {} -- +lyra+stats={}", backend,
            build, source, stats));
  };

  std::optional<nlohmann::json> first;
  for (const std::string_view backend : {"llvm", "cpp"}) {
    SCOPED_TRACE(backend);
    const std::filesystem::path file =
        dir / std::format("work_{}.json", backend);
    const auto ran = run("work.sv", backend, file.string());
    ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
    const nlohmann::json stats = ReadJson(file);
    ASSERT_TRUE(stats.contains("work")) << stats.dump(2);
    const nlohmann::json& work = stats["work"];
    // Time zero, the four steps of the initial procedure, and the program's
    // step, whose end ends the run (LRM 24.3).
    EXPECT_EQ(work.value("time slots", 0), 6) << work.dump(2);
    EXPECT_GE(work.value("Active activations run again", 0), 1) << work.dump(2);
    EXPECT_GE(work.value("NBA deferred effects run", 0), 1) << work.dump(2);
    EXPECT_GE(work.value("Inactive activations run", 0), 1) << work.dump(2);
    EXPECT_GE(work.value("Reactive activations run", 0), 1) << work.dump(2);
    EXPECT_GE(work.value("changes told", 0), 1) << work.dump(2);
    EXPECT_GE(work.value("memberships passed over", 0), 1) << work.dump(2);
    EXPECT_GE(work.value("activations woken", 0), 1) << work.dump(2);
    if (first.has_value()) {
      EXPECT_EQ(stats, *first);
    } else {
      first = stats;
    }

    const std::filesystem::path chain_file =
        dir / std::format("chain_{}.json", backend);
    const auto chained = run("chain.sv", backend, chain_file.string());
    ASSERT_THAT(chained, ExitedWithCode(0))
        << chained.stdout_text << chained.stderr_text;
    const nlohmann::json chain = ReadJson(chain_file);
    ASSERT_TRUE(chain.contains("work")) << chain.dump(2);
    EXPECT_EQ(chain["work"].value("Active activations run again", -1), 0)
        << chain.dump(2);

    // A file the run cannot write is the tool's failure, and fails the run.
    const auto refused = run("chain.sv", backend, "/dev/full");
    EXPECT_THAT(refused, ExitedWithCode(1)) << refused.stderr_text;
    EXPECT_TRUE(refused.stderr_text.contains(
        "the run's statistics could not be written to '/dev/full'"))
        << refused.stderr_text;

    const std::filesystem::path plain_file =
        dir / std::format("plain_{}.json", backend);
    const auto plain = run("chain.sv", backend, plain_file.string(), "");
    ASSERT_THAT(plain, ExitedWithCode(0))
        << plain.stdout_text << plain.stderr_text;
    EXPECT_FALSE(std::filesystem::exists(plain_file));

    // The library built for the sanitizer counts nothing.
    const auto both =
        run("chain.sv", backend, plain_file.string(),
            "--runtime-statistics --sanitize address");
    EXPECT_THAT(both, ExitedWithCode(1)) << both.stderr_text;
    EXPECT_TRUE(both.stderr_text.contains(
        "'--runtime-statistics' and '--sanitize' cannot be given together"))
        << both.stderr_text;
  }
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

// `$printtimescale` given a design element prints that element's time unit and
// precision under the name the call wrote for it, and `$unit` by that name (LRM
// 20.4.2) -- the shape of the clause's own example, with the element named
// downward, from the calling module's own name and from `$root`. `Middle`
// states none and takes the compilation unit's (LRM 3.14.2.3).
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
                     << "endmodule\n"
                     << "module Test;\n"
                     << "  timeunit 1ms / 1us;\n"
                     << "  Middle middle ();\n"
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
  EXPECT_EQ(
      run.stdout_text,
      "Time scale of ($unit) is 100ps / 10fs\n"
      "Time scale of (Test) is 1ms / 1us\n"
      "Time scale of (middle.leaf) is 1ns / 1ps\n"
      "Time scale of (middle) is 100ps / 10fs\n"
      "Time scale of (Test.middle) is 100ps / 10fs\n"
      "Time scale of ($root.Test.middle) is 100ps / 10fs\n");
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

// The event control of a nonblocking assignment is executed by the statement
// (LRM 9.4.5), so a run-time error evaluating it -- reaching a member through
// a null object handle (LRM 8.4) -- is that statement's: the procedure stops
// there, as it does for any error it raises, and the run ends the way $fatal
// ends it, final procedures included (LRM 9.2.3, 20.10).
TEST(LyraRun, AnErrorInANonblockingEventControlStopsTheProcedure) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "class C;\n"
                     << "  int x;\n"
                     << "endclass\n"
                     << "module Test;\n"
                     << "  C h;\n"
                     << "  int a;\n"
                     << "  initial begin\n"
                     << "    a <= @(h.x) 1;\n"
                     << "    $display(\"continued past the statement\");\n"
                     << "  end\n"
                     << "  final $display(\"reached the end\");\n"
                     << "endmodule\n";

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const std::vector<std::string> args = {
        "run",   "--backend", std::string(backend),
        "--top", "Test",      src.string()};
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_NE(run.stderr_text.find("null object handle"), std::string::npos)
        << backend << ": " << run.stderr_text;
    EXPECT_EQ(
        run.stdout_text.find("continued past the statement"), std::string::npos)
        << backend << ": " << run.stdout_text;
    EXPECT_NE(run.stdout_text.find("reached the end"), std::string::npos)
        << backend << ": " << run.stdout_text;
  }
}

// Processes that keep waking each other, or themselves, with no delay between
// them are legal text the standard only warns of (LRM 9.2.2, 12.7.6), and a
// tool that stops such a run owes its reader the one thing they cannot find
// alone: which processes. The corpus cannot state this, since the run has to
// fail.
//
// The procedure that set the pair going ran once and is not among those still
// running when the run is stopped, so it is not named.
TEST(LyraRun, ARunWhoseTimeNeverAdvancesNamesTheProcessesKeepingItThere) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  bit a, b;\n"
                     << "  always @* a = ~b;\n"
                     << "  always @* b = a;\n"
                     << "  initial a = 1;\n"
                     << "  initial #1 $display(\"reached time 1\");\n"
                     << "endmodule\n";

  const std::vector<std::string> args = {"run",   "--backend", "llvm",
                                         "--top", "Test",      src.string()};
  const auto run = RunChildProcess(lyra, args);
  ASSERT_THAT(run, ExitedWithCode(Ne(0))) << run.stdout_text << run.stderr_text;
  EXPECT_NE(run.stderr_text.find("time never advances"), std::string::npos)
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

  // A clock whose period is zero, and more registers than a report names.
  // What keeps the slot going is the one generator, which comes back more
  // often than any register, so it is named first and is never among those
  // left out.
  const auto clocked = *tmp_or / "clocked.sv";
  std::ofstream(clocked) << "module Register (input bit clk);\n"
                         << "  int count;\n"
                         << "  always @(posedge clk) count <= count + 1;\n"
                         << "endmodule\n"
                         << "module Test;\n"
                         << "  bit clk;\n"
                         << "  Register held [12] (.clk(clk));\n"
                         << "  always #0 clk = ~clk;\n"
                         << "endmodule\n";
  const std::vector<std::string> clocked_args = {
      "run", "--backend", "llvm", "--top", "Test", clocked.string()};
  const auto stuck = RunChildProcess(lyra, clocked_args);
  ASSERT_THAT(stuck, ExitedWithCode(Ne(0)))
      << stuck.stdout_text << stuck.stderr_text;
  const auto generator = stuck.stderr_text.find(
      "clocked.sv:8:3: note: this process in 'Test' ran");
  const auto registers = stuck.stderr_text.find(
      "clocked.sv:3:3: note: this process in 'Test.held[");
  ASSERT_NE(generator, std::string::npos) << stuck.stderr_text;
  ASSERT_NE(registers, std::string::npos) << stuck.stderr_text;
  EXPECT_LT(generator, registers) << stuck.stderr_text;
  EXPECT_NE(stuck.stderr_text.find("and 5 more processes"), std::string::npos)
      << stuck.stderr_text;

  // A continuous assignment is evaluated again whenever what it reads
  // changes, its own update included (LRM 10.3.2, 4.9.1), so one inverting
  // its own two-state target never settles, and it is the process named.
  const auto inverting = *tmp_or / "inverting.sv";
  std::ofstream(inverting) << "module Test;\n"
                           << "  bit a;\n"
                           << "  assign a = ~a;\n"
                           << "endmodule\n";
  const std::vector<std::string> inverting_args = {
      "run", "--backend", "llvm", "--top", "Test", inverting.string()};
  const auto inverted = RunChildProcess(lyra, inverting_args);
  ASSERT_THAT(inverted, ExitedWithCode(Ne(0)))
      << inverted.stdout_text << inverted.stderr_text;
  EXPECT_NE(inverted.stderr_text.find("time never advances"), std::string::npos)
      << inverted.stderr_text;
  EXPECT_NE(
      inverted.stderr_text.find(
          "inverting.sv:3:10: note: this process in 'Test' ran"),
      std::string::npos)
      << inverted.stderr_text;
}

// An input port written with no port kind, of a type no net type resolves, is
// a net with no resolution function, which one driver gives whole; a second
// driver -- here an assignment inside the module, which coerces the port to
// inout -- is the design's error (LRM 6.6.7), reported where that driver is
// written, on both backends.
TEST(LyraRun, ASecondDriverOfANetNoNetTypeResolvesIsTheDesignsError) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // A value the library holds whole, one the library declares, and one laid
  // out by a type the design declares, each driven by its connection and by an
  // assignment inside the child.
  struct Design {
    std::string name;
    std::string text;
    // Where the second driver is written.
    std::string site;
  };
  const std::vector<Design> designs = {
      {.name = "real.sv",
       .text = "module Leaf (input real level);\n"
               "  assign level = 1.5;\n"
               "endmodule\n"
               "module Test;\n"
               "  real r = 2.5;\n"
               "  Leaf u (.level(r));\n"
               "endmodule\n",
       .site = "real.sv:2:10"},
      {.name = "string.sv",
       .text = "module Leaf (input string name);\n"
               "  assign name = \"inner\";\n"
               "endmodule\n"
               "module Test;\n"
               "  string s = \"outer\";\n"
               "  Leaf u (.name(s));\n"
               "endmodule\n",
       .site = "string.sv:2:10"},
      {.name = "record.sv",
       .text = "typedef struct { string label; int weight; } labelled_t;\n"
               "module Leaf (input labelled_t item);\n"
               "  assign item = '{label: \"inner\", weight: 1};\n"
               "endmodule\n"
               "module Test;\n"
               "  labelled_t l = '{label: \"outer\", weight: 2};\n"
               "  Leaf u (.item(l));\n"
               "endmodule\n",
       .site = "record.sv:3:10"},
  };
  for (const Design& design : designs) {
    const auto src = *tmp_or / design.name;
    std::ofstream(src) << design.text;
    for (const std::string backend : {"llvm", "cpp"}) {
      const std::vector<std::string> args = {"run",        "--backend", backend,
                                             "--no-color", "--top",     "Test",
                                             src.string()};
      const auto run = RunChildProcess(lyra, args);
      EXPECT_THAT(run, ExitedWithCode(Ne(0)))
          << backend << run.stdout_text << run.stderr_text;
      EXPECT_NE(
          run.stderr_text.find(
              design.site +
              ": error: a net whose data type no net type resolves"),
          std::string::npos)
          << backend << run.stderr_text;
      EXPECT_EQ(run.stderr_text.find("internal error"), std::string::npos)
          << backend << run.stderr_text;
    }
  }
}

// A net of a type no net type resolves has no positions a resolution reaches,
// so an alias or a bidirectional connection that would place them in one with
// another net's is not yet carried out, and says so where it is written, on
// both backends, rather than reaching either.
TEST(LyraRun, AJoinOfANetNoNetTypeResolvesIsNotYetSupported) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "aliased.sv";
  std::ofstream(src) << "module Mid (input real q, input real z);\n"
                        "  alias q = z;\n"
                        "endmodule\n"
                        "module Test;\n"
                        "  Mid m (.q(1.5), .z());\n"
                        "endmodule\n";
  for (const std::string backend : {"llvm", "cpp"}) {
    const std::vector<std::string> args = {"run",        "--backend", backend,
                                           "--no-color", "--top",     "Test",
                                           src.string()};
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            "aliased.sv:2:3: error: a connection or an alias reaching a net "
            "whose data type no net type resolves is not yet supported"),
        std::string::npos)
        << backend << run.stderr_text;
    EXPECT_EQ(run.stderr_text.find("internal error"), std::string::npos)
        << backend << run.stderr_text;
  }
}

// An inout port may be connected to a net of another width (LRM 23.3.3.3), and
// joining only the positions both sides have is not yet carried out.
TEST(LyraRun, AnInoutPortConnectedToANetOfAnotherWidthIsNotYetSupported) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "widths.sv";
  std::ofstream(src) << "module Leaf (inout wire [3:0] p);\n"
                        "endmodule\n"
                        "module Test;\n"
                        "  wire [7:0] q;\n"
                        "  Leaf leaf (.p(q));\n"
                        "endmodule\n";
  for (const std::string backend : {"llvm", "cpp"}) {
    const std::vector<std::string> args = {"run",        "--backend", backend,
                                           "--no-color", "--top",     "Test",
                                           src.string()};
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(Ne(0)))
        << backend << run.stdout_text << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find(
            "widths.sv:5:8: error: an inout port connected to a net of a "
            "different width is not yet supported"),
        std::string::npos)
        << backend << run.stderr_text;
    EXPECT_EQ(run.stderr_text.find("internal error"), std::string::npos)
        << backend << run.stderr_text;
  }
}

// A procedure that never stops to wait cannot be told from one that is only
// taking long, so nothing ends such a run but whoever is waiting on it. What
// that reader is owed when they do is where the run was, and everything the
// design had written before it -- to standard output, which a harness reads
// through a pipe, and to the files it opened. The program is ended the way a
// harness ends a child it has given up on, once it says on its error stream
// where it has got to, so what it says is what such a harness reports.
TEST(LyraRun, ARunStoppedFromOutsideSaysWhichProcedureWasRunning) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  bit toggled, gate;\n"
      << "  int trace, channel;\n"
      << "  initial begin\n"
      << "    #7;\n"
      << "    trace = $fopen(\"trace.txt\", \"w\");\n"
      << "    channel = $fopen(\"channel.txt\");\n"
      << "    $fdisplay(trace, \"traced at %0t\", $time);\n"
      << "    $fdisplay(channel, \"channelled at %0t\", $time);\n"
      << "    $display(\"reached time %0t\", $time);\n"
      << "    $fdisplay(32'h8000_0002, \"ready at %0t\", $time);\n"
      << "    forever begin\n"
      << "      if (gate) #1;\n"
      << "      toggled = ~toggled;\n"
      << "    end\n"
      << "  end\n"
      << "endmodule\n";
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto program = *tmp_or / std::format("program_{}", backend);
    const auto built = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} --top Test -o '{}' test.sv", backend,
            program.string()));
    ASSERT_THAT(built, ExitedWithCode(0))
        << backend << ": " << built.stderr_text;

    const auto run =
        RunChildProcessUntilItWrites(program, {}, "ready at 7\n", *tmp_or);
    EXPECT_TRUE(std::holds_alternative<StoppedOnCue>(run.end))
        << backend << ": " << Describe(run.end) << "\n"
        << run.stderr_text;
    EXPECT_NE(run.stderr_text.find("interrupted at time 7"), std::string::npos)
        << backend << ": " << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find("test.sv:4:3: note: this process was running"),
        std::string::npos)
        << backend << ": " << run.stderr_text;
    EXPECT_EQ(run.stdout_text, "reached time 7\n")
        << backend << ": " << run.stdout_text;
    EXPECT_EQ(ReadWholeFile(*tmp_or / "trace.txt"), "traced at 7\n") << backend;
    EXPECT_EQ(ReadWholeFile(*tmp_or / "channel.txt"), "channelled at 7\n")
        << backend;
  }
}

// What libfst's reader finds every thing of the FST file `path` holding at
// `time`, none where it cannot read the file. A thing the file holds no value
// of at that time -- no block its writer finished covers it -- is said as
// such, with where the file ends, so a test expecting a value says what the
// file held.
auto FstValuesAt(const std::filesystem::path& path, std::uint64_t time)
    -> std::vector<std::string> {
  fstReaderContext* reader = fstReaderOpen(path.c_str());
  if (reader == nullptr) {
    return {};
  }
  std::vector<std::string> values;
  const fstHandle count = fstReaderGetMaxHandle(reader);
  for (fstHandle handle = 1; handle <= count; ++handle) {
    std::array<char, 128> spelled{};
    const char* value =
        fstReaderGetValueFromHandleAtTime(reader, time, handle, spelled.data());
    values.emplace_back(
        value != nullptr ? std::string(value)
                         : std::format(
                               "no value at {}, the file ending at {}", time,
                               fstReaderGetEndTime(reader)));
  }
  fstReaderClose(reader);
  return values;
}

// A run that ends without reaching its end -- stopped from outside, or by a
// fault -- leaves every dump holding each time step it recorded and ending as
// its format ends a file, so a viewer opens what the run did up to where it
// was. The step the run never left is not recorded: it was not finished.
TEST(LyraRun, ARunThatEndsUnfinishedLeavesEveryDumpFinished) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Leaf(input logic [31:0] d);\n"
      << "endmodule\n"
      << "module Test;\n"
      << "  int count, reached;\n"
      << "  bit gate;\n"
      << "  Leaf leaf(.d(count));\n"
      << "  function automatic int deeper(int n);\n"
      << "    return deeper(n + 1) + 1;\n"
      << "  endfunction\n"
      << "  initial begin\n"
      << "    $dumpfile(\"trace.vcd\");\n"
      << "    $dumpvars;\n"
      << "    $dumpports(Test.leaf, \"ports.evcd\");\n"
      << "    repeat (6) #1 count = count + 1;\n"
      << "    #1;\n"
      << "    if ($test$plusargs(\"recurse\")) reached = deeper(0);\n"
      << "    $fdisplay(32'h8000_0002, \"ready at %0t\", $time);\n"
      << "    forever begin\n"
      << "      if (gate) #1;\n"
      << "      count = count + 1;\n"
      << "    end\n"
      << "  end\n"
      << "endmodule\n";
  // What every ending leaves: the step at time 6 recorded, and the file ended
  // at time 7, where the run was.
  const auto expect_finished = [&](std::string_view how) {
    const std::string trace = ReadWholeFile(*tmp_or / "trace.vcd");
    EXPECT_TRUE(trace.contains("$enddefinitions $end\n")) << how << trace;
    const std::size_t step = trace.find("#6\n");
    ASSERT_NE(step, std::string::npos) << how << trace;
    EXPECT_NE(trace.find("b110 ", step), std::string::npos) << how << trace;
    EXPECT_TRUE(trace.ends_with("#7\n")) << how << trace;
    const std::string ports = ReadWholeFile(*tmp_or / "ports.evcd");
    EXPECT_TRUE(ports.contains("#6\n")) << how << ports;
    EXPECT_TRUE(ports.ends_with("$vcdclose #7 $end\n")) << how << ports;
  };
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto program = *tmp_or / std::format("program_{}", backend);
    const auto built = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} --top Test -o '{}' test.sv", backend,
            program.string()));
    ASSERT_THAT(built, ExitedWithCode(0))
        << backend << ": " << built.stderr_text;

    const auto stopped =
        RunChildProcessUntilItWrites(program, {}, "ready at 7\n", *tmp_or);
    EXPECT_TRUE(std::holds_alternative<StoppedOnCue>(stopped.end))
        << backend << ": " << Describe(stopped.end) << "\n"
        << stopped.stderr_text;
    expect_finished(std::format("{}, stopped: ", backend));

    const auto faulted = RunChildProcess(
        program, std::vector<std::string>{"+recurse"}, std::nullopt, *tmp_or);
    EXPECT_NE(
        faulted.stderr_text.find("error: the simulation ran out of stack"),
        std::string::npos)
        << backend << ": " << faulted.stderr_text;
    expect_finished(std::format("{}, faulted: ", backend));

    // A dump the run's own options ask for is finished the same way, here in
    // a format that is whole only once its writer has closed it.
    const auto fst = *tmp_or / "trace.fst";
    const auto stopped_fst = RunChildProcessUntilItWrites(
        program,
        std::vector<std::string>{
            "+lyra+dump+force", "+lyra+dump=" + fst.string()},
        "ready at 7\n", *tmp_or);
    EXPECT_TRUE(std::holds_alternative<StoppedOnCue>(stopped_fst.end))
        << backend << ": " << Describe(stopped_fst.end) << "\n"
        << stopped_fst.stderr_text;
    EXPECT_THAT(
        FstValuesAt(fst, 6),
        testing::Contains("00000000000000000000000000000110"))
        << backend << ": " << stopped_fst.stderr_text;
  }
}

// Work a process deferred runs while no process does, and a run stopped inside
// it was running the procedure that deferred it.
TEST(LyraRun, ARunStoppedInDeferredWorkSaysWhichProcedureDeferredIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  bit gate, toggled;\n"
                     << "  function automatic int spin();\n"
                     << "    $fdisplay(32'h8000_0002, \"spinning\");\n"
                     << "    while (!gate) toggled = ~toggled;\n"
                     << "    return 0;\n"
                     << "  endfunction\n"
                     << "  initial $strobe(\"%0d\", spin());\n"
                     << "endmodule\n";
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto program = *tmp_or / std::format("program_{}", backend);
    const auto built = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} --top Test -o '{}' test.sv", backend,
            program.string()));
    ASSERT_THAT(built, ExitedWithCode(0))
        << backend << ": " << built.stderr_text;

    const auto run =
        RunChildProcessUntilItWrites(program, {}, "spinning\n", *tmp_or);
    EXPECT_TRUE(std::holds_alternative<StoppedOnCue>(run.end))
        << backend << ": " << Describe(run.end) << "\n"
        << run.stderr_text;
    EXPECT_NE(
        run.stderr_text.find("test.sv:8:3: note: this process was running"),
        std::string::npos)
        << backend << ": " << run.stderr_text;
  }
}

// Foreign code writes the process's standard output through the C library
// (LRM 35), and the design writes it through the runtime, so what the two
// print comes out in the order it was printed only if each hands what it holds
// over before the other runs -- on the way into foreign code, however the call
// of an import is written, and on the way back into the design through an
// export. Foreign code here never flushes, so both directions are held.
TEST(LyraRun, TheDesignsOutputAndForeignOutputKeepTheirOrder) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  import \"DPI-C\" function void plain();\n"
      << "  import \"DPI-C\" function int answer(int x);\n"
      << "  import \"DPI-C\" function void hand_back(output int y);\n"
      << "  import \"DPI-C\" task plain_task();\n"
      << "  import \"DPI-C\" context function void talk();\n"
      << "  export \"DPI-C\" function speak;\n"
      << "  function void speak();\n"
      << "    $display(\"11 the design, called back\");\n"
      << "  endfunction\n"
      << "  int initialized = answer(0);\n"
      << "  int y;\n"
      << "  initial begin\n"
      << "    $display(\"01 the design\");\n"
      << "    plain();\n"
      << "    $display(\"03 the design\");\n"
      << "    $display(\"05 the design, answered %0d\", answer(4));\n"
      << "    hand_back(y);\n"
      << "    $display(\"07 the design\");\n"
      << "    plain_task();\n"
      << "    $display(\"09 the design\");\n"
      << "    talk();\n"
      << "    $display(\"13 the design again\");\n"
      << "  end\n"
      << "endmodule\n";
  const auto foreign = *tmp_or / "foreign.c";
  std::ofstream(foreign) << "#include <stdio.h>\n"
                         << "#include \"dpi.h\"\n"
                         << "void plain(void) {\n"
                         << "  printf(\"02 a plain import\\n\");\n"
                         << "}\n"
                         << "int answer(int x) {\n"
                         << "  printf(\"%02d an import answering\\n\", x);\n"
                         << "  return x + 1;\n"
                         << "}\n"
                         << "void hand_back(int* y) {\n"
                         << "  printf(\"06 an import handing back\\n\");\n"
                         << "  *y = 6;\n"
                         << "}\n"
                         << "int plain_task(void) {\n"
                         << "  printf(\"08 a task import\\n\");\n"
                         << "  return 0;\n"
                         << "}\n"
                         << "void talk(void) {\n"
                         << "  printf(\"10 foreign code\\n\");\n"
                         << "  speak();\n"
                         << "  printf(\"12 foreign code again\\n\");\n"
                         << "}\n";

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const std::vector<std::string> args = {
        "run",  "--backend",  std::string(backend), "--top",
        "Test", "--dpi-link", foreign.string(),     src.string()};
    const auto run = RunChildProcess(lyra, args);
    EXPECT_THAT(run, ExitedWithCode(0))
        << backend << ": " << run.stdout_text << run.stderr_text;
    EXPECT_EQ(
        run.stdout_text,
        "00 an import answering\n01 the design\n02 a plain import\n"
        "03 the design\n04 an import answering\n"
        "05 the design, answered 5\n06 an import handing back\n"
        "07 the design\n08 a task import\n09 the design\n"
        "10 foreign code\n11 the design, called back\n"
        "12 foreign code again\n13 the design again\n")
        << backend << ": " << run.stdout_text;
  }
}

// What foreign code does wrong under a `context` import is placed at the
// design's call of that import, the nearest statement the design wrote (LRM
// Annex H.9.3).
TEST(LyraRun, AFailureOfForeignCodeIsPlacedAtTheImportCall) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  struct Failure {
    std::string_view design;
    std::string_view scope_set;
    std::string_view report;
  };
  constexpr std::string_view kInAModule =
      "module Sub;\n"
      "endmodule\n"
      "module Test;\n"
      "  import \"DPI-C\" context function void talk();\n"
      "  export \"DPI-C\" function speak;\n"
      "  function void speak();\n"
      "  endfunction\n"
      "  Sub u();\n"
      "  initial begin\n"
      "    #1;\n"
      "    talk();\n"
      "  end\n"
      "endmodule\n";
  constexpr std::string_view kATaskFromAFunction =
      "module Test;\n"
      "  import \"DPI-C\" context function void talk();\n"
      "  export \"DPI-C\" task speak;\n"
      "  task speak();\n"
      "    #1;\n"
      "  endtask\n"
      "  initial begin\n"
      "    #1;\n"
      "    talk();\n"
      "  end\n"
      "endmodule\n";
  constexpr std::string_view kInAPackage =
      "package P;\n"
      "  import \"DPI-C\" context function void talk();\n"
      "endpackage\n"
      "module Test;\n"
      "  export \"DPI-C\" function speak;\n"
      "  function void speak();\n"
      "  endfunction\n"
      "  initial begin\n"
      "    #1;\n"
      "    P::talk();\n"
      "  end\n"
      "endmodule\n";
  for (const Failure& failure :
       {Failure{
            .design = kInAModule,
            .scope_set = "svSetScope((svScope)0x10);\n",
            .report =
                "test.sv:11:5: error: a DPI export was reached under a handle "
                "'svSetScope' was given that no DPI function returned"},
        Failure{
            .design = kInAModule,
            .scope_set = "svSetScope(svGetScopeFromName(\"Test.u\"));\n",
            .report =
                "test.sv:11:5: error: DPI export 'speak' was entered under "
                "scope 'Test.u', which declares no such export"},
        Failure{
            .design = kInAPackage,
            .scope_set = "",
            .report = "test.sv:10:5: error: a DPI export was reached without a "
                      "scope"},
        Failure{
            .design = kATaskFromAFunction,
            .scope_set = "",
            .report = "test.sv:9:5: error: a DPI export was reached from "
                      "outside a foreign call"}}) {
    SCOPED_TRACE(failure.report);
    const auto src = *tmp_or / "test.sv";
    std::ofstream(src) << failure.design;
    const auto foreign = *tmp_or / "foreign.c";
    std::ofstream(foreign) << "#include \"dpi.h\"\n"
                           << "#include <svdpi.h>\n"
                           << "void talk(void) {\n"
                           << "  " << failure.scope_set << "  speak();\n"
                           << "}\n";

    for (const std::string_view backend : {"llvm", "cpp"}) {
      const std::vector<std::string> args = {
          "run",  "--backend",  std::string(backend), "--top",
          "Test", "--dpi-link", foreign.string(),     src.string()};
      const auto run = RunChildProcess(lyra, args);
      EXPECT_THAT(run, ExitedWithCode(1))
          << backend << ": " << run.stdout_text << run.stderr_text;
      EXPECT_NE(run.stderr_text.find(failure.report), std::string::npos)
          << backend << ": " << run.stderr_text;
    }
  }
}

// A report goes to the error stream and the design's output to standard
// output; where the two are one file, as under `2>&1`, a report follows what
// the design printed before it.
TEST(LyraRun, AReportFollowsWhatTheDesignPrintedBeforeIt) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << "module Test;\n"
                     << "  initial begin\n"
                     << "    $display(\"one\");\n"
                     << "    $display(\"two\");\n"
                     << "    $error(\"after two lines\");\n"
                     << "    $display(\"three\");\n"
                     << "  end\n"
                     << "endmodule\n";
  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto program = *tmp_or / std::format("program_{}", backend);
    const auto built = RunLyraFrom(
        lyra, *tmp_or,
        std::format(
            "build --backend {} --top Test -o '{}' test.sv", backend,
            program.string()));
    ASSERT_THAT(built, ExitedWithCode(0))
        << backend << ": " << built.stderr_text;

    const auto joined = *tmp_or / std::format("joined_{}.txt", backend);
    const std::vector<std::string> positional = {
        program.string(), joined.string()};
    const auto run = RunShellScript(R"("$0" > "$1" 2>&1)", positional);
    EXPECT_THAT(run, ExitedWithCode(0)) << backend << ": " << run.stderr_text;
    EXPECT_EQ(
        ReadWholeFile(joined),
        "one\ntwo\ntest.sv:5:5: error: after two lines\n"
        "note: in 'Test' at time 0\nthree\n")
        << backend;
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

  for (int build = 0; build < kBuilds; ++build) {
    const auto run = RunLyraFrom(
        lyra, *tmp_or,
        "run --rebuild --backend llvm -j 4 --cache-dir cache --top Top "
        "many_units.sv");
    ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
    for (int i = 0; i < kUnits; ++i) {
      const std::string report = std::format(
          "many_units.sv:{}:11: info: held\nnote: in 'Top.m{}' at time 0\n",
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
  for (const std::vector<std::string>& how :
       {std::vector<std::string>{},
        std::vector<std::string>{"-O2", "--lto", "-j", "4"}}) {
    std::vector<std::string> args = {
        "build",          "--backend",     "llvm",
        "--top",          "Test",          "-o",
        program.string(), "--cache-dir",   (*tmp_or / "cache").string(),
        "--dpi-link",     foreign.string()};
    args.insert(args.end(), how.begin(), how.end());
    args.push_back(src.string());
    const std::string label = how.empty() ? "default" : "-O2 --lto -j 4";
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
// again.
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
        "build",          "--backend",   "llvm",
        "--top",          "Test",        "-o",
        program.string(), "--cache-dir", (*tmp_or / "cache").string(),
        "--dpi-link",     "object.o",    "--dpi-link",
        "libarchive.a",   "-sv_lib",     "shared/libshared",
        "-sv_root",       "plain",       "-sv_liblist",
        "libraries"};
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
  const auto ran = run_moved();
  EXPECT_NE(ran.stdout_text.find("foreign 21 25 23 24"), std::string::npos)
      << ran.stdout_text;
}

// What the program could not take as it was named is refused before anything
// is built: a file the linker would not read as code of its own -- one it
// would read as a script, or an archive whose members lie elsewhere -- two
// inputs known by one name, a library the switches name that is not there, and
// a bootstrap file that is not one.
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
mkdir -p wrong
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
}

// A program built to check its memory ends at the first read of storage that
// has ended, and the report names where it was freed and where it was read.
// Here the reader is the runtime, copying text a foreign function returns
// after freeing it. Before that the design waits under a foreign call, which
// runs on a stack of its own; the check stops at its first report, so a switch
// it mistook for a fault would be the report printed instead. Built without the
// check, the same program runs to its end.
TEST(LyraBuild, AProgramBuiltToCheckItsMemoryReportsAReadOfFreedStorage) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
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
                     << "    $display(\"waited at %0t\", $time);\n"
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
    const auto ran = RunChildProcess(program, {});
    EXPECT_THAT(ran, ExitedWithCode(Ne(0)))
        << label << ": " << ran.stdout_text << ran.stderr_text;
    EXPECT_NE(
        ran.stderr_text.find("ERROR: AddressSanitizer: heap-use-after-free"),
        std::string::npos)
        << label << ": " << ran.stderr_text;
    EXPECT_NE(ran.stderr_text.find("freed by thread"), std::string::npos)
        << label << ": " << ran.stderr_text;
    // What the design printed before the read is delivered, though the
    // sanitizer ends the program where it stands.
    EXPECT_EQ(ran.stdout_text, "waited at 1\n")
        << label << ": " << ran.stdout_text;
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

// An option means something to a command or it is refused by name, and the
// refusal says which commands do take it. What is refused is a function of the
// command alone: an option the command acts on stands even where this time it
// changes nothing, as a precompiled header does for the backend that compiles
// no C++.
TEST(LyraCommandLine, RefusesAnOptionTheCommandDoesNotActOn) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTrivialSource(src);

  struct Refusal {
    std::vector<std::string> args;
    std::string expected;
  };
  const std::vector<Refusal> refusals = {
      {.args = {"dump", "ast", "--lto", src.string()},
       .expected = "'--lto' means nothing to 'dump ast'"},
      {.args = {"check", "--backend", "llvm", src.string()},
       .expected = "'--backend' means nothing to 'check'"},
      {.args =
           {"emit", "cpp", "--backend", "llvm", "-o",
            (*tmp_or / "out").string(), src.string()},
       .expected = "'--backend' means nothing to 'emit cpp'"},
      {.args =
           {"build", "-o", (*tmp_or / "p").string(), src.string(), "--",
            "+trace"},
       .expected = "arguments after '--' mean nothing to 'build'"},
      {.args = {"cache", "clear", "--rebuild"},
       .expected = "'--rebuild' means nothing to 'cache clear'"}};
  for (const Refusal& refusal : refusals) {
    const auto refused = RunChildProcess(lyra, refusal.args);
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << refusal.expected << ": accepted";
    EXPECT_NE(refused.stderr_text.find(refusal.expected), std::string::npos)
        << refused.stderr_text;
    EXPECT_NE(refused.stderr_text.find("taken by"), std::string::npos)
        << refused.stderr_text;
  }

  const std::vector<std::string> acted_on = {
      "build",       "--backend",
      "llvm",        "--no-pch",
      "--cache-dir", (*tmp_or / "store").string(),
      "-o",          (*tmp_or / "program").string(),
      src.string()};
  const auto built = RunChildProcess(lyra, acted_on);
  EXPECT_THAT(built, ExitedWithCode(0)) << built.stderr_text;

  // Each option refused is an error of its own.
  const auto both = RunChildProcess(
      lyra, std::vector<std::string>{"cache", "clear", "--rebuild", "-O2"});
  EXPECT_THAT(both, ExitedWithCode(Ne(0)));
  EXPECT_NE(
      both.stderr_text.find("error: '-O' means nothing to 'cache clear'"),
      std::string::npos)
      << both.stderr_text;
  EXPECT_NE(
      both.stderr_text.find(
          "error: '--rebuild' means nothing to 'cache clear'"),
      std::string::npos)
      << both.stderr_text;
}

// A build may skip an optional rewrite of MIR and check the unit after each
// one, and a program comes out the same with every optional rewrite skipped,
// since none changes what it does. A rewrite the program needs, a name no
// rewrite has, and a name with no sign are each refused.
TEST(LyraCommandLine, NamesWhichOptionalRewritesOfMirRun) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();

  // A whole select written by a nonblocking assignment, a process stopping
  // only at its loop head, and a loop moving bits one at a time, which the
  // three optional rewrites each change.
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src)
      << "module Test;\n"
      << "  logic clk = 0;\n"
      << "  logic [7:0] d = 8'h5a;\n"
      << "  logic [7:0] q;\n"
      << "  logic [99:0] moved = '0;\n"
      << "  always @(posedge clk) q[7:0] <= d[7:0];\n"
      << "  initial begin\n"
      << "    for (int i = 0; i < 8; i++) moved[i + 80] = d[i];\n"
      << "    #1 clk = 1;\n"
      << "    #1 $display(\"q=%h moved=%h\", q, moved);\n"
      << "  end\n"
      << "endmodule\n";
  const std::string store = "--cache-dir=" + (*tmp_or / "store").string();

  struct Refusal {
    std::string value;
    std::string expected;
  };
  const std::vector<Refusal> refusals = {
      {.value = "-BoundFrames",
       .expected = "'BoundFrames' given to '--mir-enable-passes' names no "
                   "rewrite a build may skip"},
      {.value = "-OrderEvaluation",
       .expected = "'OrderEvaluation' given to '--mir-enable-passes' names no "
                   "rewrite a build may skip"},
      {.value = "-Nothing",
       .expected = "'Nothing' given to '--mir-enable-passes' names no "
                   "rewrite a build may skip"},
      {.value = "InstSimplify",
       .expected = "'InstSimplify' given to '--mir-enable-passes' does not "
                   "start with '+' or '-'"}};
  for (const Refusal& refusal : refusals) {
    const auto refused = RunChildProcess(
        lyra, std::vector<std::string>{
                  "dump", "mir", "--mir-enable-passes=" + refusal.value,
                  src.string()});
    EXPECT_THAT(refused, ExitedWithCode(Ne(0)))
        << refusal.expected << ": accepted";
    EXPECT_NE(refused.stderr_text.find(refusal.expected), std::string::npos)
        << refused.stderr_text;
  }
  const auto not_lowered = RunChildProcess(
      lyra, std::vector<std::string>{
                "dump", "hir", "--mir-verify-each", src.string()});
  EXPECT_NE(
      not_lowered.stderr_text.find(
          "'--mir-verify-each' means nothing to 'dump hir'"),
      std::string::npos)
      << not_lowered.stderr_text;

  const std::string disabled =
      "--mir-enable-passes=-InstSimplify,-LoopIdiomRecognize,-SplitReactions";
  for (const char* backend : {"cpp", "llvm"}) {
    const auto every = RunChildProcess(
        lyra, std::vector<std::string>{
                  "run", "--backend", backend, store, "--mir-verify-each",
                  src.string()});
    EXPECT_THAT(every, ExitedWithCode(0)) << every.stderr_text;
    EXPECT_NE(every.stdout_text.find("q=5a"), std::string::npos)
        << every.stdout_text;
    const auto skipped = RunChildProcess(
        lyra, std::vector<std::string>{
                  "run", "--backend", backend, store, "--mir-verify-each",
                  disabled, src.string()});
    EXPECT_THAT(skipped, ExitedWithCode(0)) << skipped.stderr_text;
    EXPECT_EQ(skipped.stdout_text, every.stdout_text);
  }

  // Each rewrite that runs is a span of the run's time trace, so which ran is
  // read off the trace.
  const auto spans_of = [&](const std::string& passes) {
    const auto trace_path = *tmp_or / "trace.json";
    const auto traced = RunChildProcess(
        lyra, std::vector<std::string>{
                  "dump", "mir", "--mir-enable-passes=" + passes,
                  "--time-trace=" + trace_path.string(),
                  "--time-trace-granularity=0", src.string()});
    EXPECT_THAT(traced, ExitedWithCode(0)) << traced.stderr_text;
    const nlohmann::json trace = ReadJson(trace_path);
    std::set<std::string> names;
    for (const auto& event : trace.at("traceEvents")) {
      if (event.contains("name")) {
        names.insert(event["name"].get<std::string>());
      }
    }
    return names;
  };
  const std::set<std::string> skipped = spans_of("-InstSimplify");
  EXPECT_FALSE(skipped.contains("InstSimplify"));
  EXPECT_TRUE(skipped.contains("LoopIdiomRecognize"));
  EXPECT_TRUE(skipped.contains("OrderEvaluation"));
  EXPECT_TRUE(skipped.contains("BoundFrames"));
  EXPECT_TRUE(skipped.contains("SplitReactions"));
  const std::set<std::string> asked_back =
      spans_of("-InstSimplify,+InstSimplify");
  EXPECT_TRUE(asked_back.contains("InstSimplify"));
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
  EXPECT_NE(strict.stderr_text.find("time never advances"), std::string::npos)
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
      EXPECT_NE(ran.stderr_text.find("time never advances"), std::string::npos)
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

// What a design built with the option does, on both backends.
TEST(LyraCoalescedCombUpdates, AReaderIsToldTheNetChange) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = ResolveDeclaredInput("tests/coalesced_comb_updates/main.sv");
  const std::string store = "--cache-dir=" + (*tmp_or / "store").string();

  for (const char* backend : {"cpp", "llvm"}) {
    const auto ran = RunChildProcess(
        lyra, std::vector<std::string>{
                  "run", "--backend", backend, store, "--coalesce-comb-updates",
                  "--top", "Top", src.string()});
    EXPECT_THAT(ran, ExitedWithCode(0)) << backend << ": " << ran.stderr_text;
    EXPECT_NE(ran.stdout_text.find("All checks passed"), std::string::npos)
        << backend << ": " << ran.stdout_text;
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

// How many entries a directory holds, none where there is no directory.
auto CountEntries(const std::filesystem::path& dir) -> std::size_t {
  std::error_code ec;
  const std::filesystem::directory_iterator entries(dir, ec);
  return ec ? 0
            : static_cast<std::size_t>(std::ranges::distance(
                  entries, std::filesystem::directory_iterator{}));
}

// How many actions a store holds a result of.
auto KeptActions(const std::filesystem::path& store) -> std::size_t {
  return CountEntries(store / "ac");
}

// The actions building a design of one module on the LLVM backend performs:
// compiling the module's unit, the unit `std` every design holds, the design
// root and the program's entry, and linking what they produced.
constexpr std::size_t kActionsBuildingOneModule = 5;

// Every step of a build is kept under what it read, so building a design again
// performs nothing new; compiling it at another level changes what every step
// reads, and changing the module's text changes only what its unit's compile
// and the link read. How wide it was built changes nothing any step reads, so
// that keeps none. `build` writes the one file it was asked for and `run`
// writes nothing, and nothing kept can be reached through what a command handed
// back: clearing the store leaves both the built program and a later run whole.
TEST(LyraBuild, KeepsAProgramByWhatBuiltIt) {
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
  EXPECT_EQ(KeptActions(store), kActionsBuildingOneModule);

  auto again = RunLyraFrom(lyra, work, "build " + common + " design.sv");
  ASSERT_THAT(again, ExitedWithCode(0)) << again.stderr_text;
  EXPECT_EQ(KeptActions(store), kActionsBuildingOneModule)
      << "an unchanged design built again performed a step anew";

  auto wider = RunLyraFrom(lyra, work, "build -j 4 " + common + " design.sv");
  ASSERT_THAT(wider, ExitedWithCode(0)) << wider.stderr_text;
  EXPECT_EQ(KeptActions(store), kActionsBuildingOneModule)
      << "a design built wider performed a step anew";

  auto optimized =
      RunLyraFrom(lyra, work, "build -O2 " + common + " design.sv");
  ASSERT_THAT(optimized, ExitedWithCode(0)) << optimized.stderr_text;
  EXPECT_EQ(KeptActions(store), 2 * kActionsBuildingOneModule)
      << "a design compiled at another level was handed what was kept for the "
         "first";

  write_design(2);
  auto changed = RunLyraFrom(lyra, work, "run " + common + " design.sv");
  ASSERT_THAT(changed, ExitedWithCode(0)) << changed.stderr_text;
  EXPECT_NE(changed.stdout_text.find("value=2"), std::string::npos)
      << "a changed design ran the program kept for the old one: "
      << changed.stdout_text;
  EXPECT_EQ(KeptActions(store), (2 * kActionsBuildingOneModule) + 2)
      << "a change to the module's text performed anew a step that does not "
         "read it";

  EXPECT_EQ(CountEntries(work), 2U)
      << "the working directory holds the design and the one program built, "
         "and nothing a run wrote";

  auto cleared = RunLyraFrom(
      lyra, work, std::format("cache clear --cache-dir '{}'", store.string()));
  ASSERT_THAT(cleared, ExitedWithCode(0)) << cleared.stderr_text;
  EXPECT_EQ(KeptActions(store), 0U);
  EXPECT_EQ(CountEntries(store / "cas"), 0U);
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

// A project whose design names a header, a function of its compilation unit,
// foreign code, a line directive and a library outside its directory, each
// saying where it was written.
auto WriteProjectNamingItsFiles(
    const std::filesystem::path& project, const std::filesystem::path& prim)
    -> void {
  WriteFile(
      prim / "lyra.toml",
      "[library]\nname = \"prim\"\nfiles = [\"rtl/stage.sv\"]\n");
  WriteFile(
      prim / "rtl" / "stage.sv",
      "module stage;\n  initial $info(\"stage\");\nendmodule\n");
  WriteFile(
      project / "lyra.toml",
      "[library]\nname = \"app\"\nfiles = [\"rtl/top.sv\"]\n"
      "incdir = [\"include\"]\ndpi = [\"c/model.c\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "\n[dependencies]\nprim = { path = \"../prim\" }\n");
  WriteFile(
      project / "include" / "where.svh",
      "localparam string HEADER = `__FILE__;\n");
  WriteFile(
      project / "c" / "model.c",
      "#include <stdio.h>\n"
      "void model(void) {\n"
      "  printf(\"%s\\n\", __FILE__);\n"
      "  fflush(stdout);\n"
      "}\n");
  WriteFile(
      project / "rtl" / "top.sv",
      "function automatic int twice(int x);\n"
      "  return 2 * x;\n"
      "endfunction\n"
      "module Top;\n"
      "`include \"where.svh\"\n"
      "  import \"DPI-C\" function void model();\n"
      "  stage s ();\n"
      "  initial begin\n"
      "    $display(\"%s %s %0d\", `__FILE__, HEADER, twice(2));\n"
      "    model();\n"
      "    $info(\"top\");\n"
      "`line 40 \"gen.sv\" 0\n"
      "    $info(\"generated\");\n"
      "  end\n"
      "endmodule\n");
}

// What a build makes names a source by its path from the directory of the
// manifest declaring the design, and a source outside that directory by its
// absolute path, as Cargo hands rustc its workspace's files: a report, the
// name `__FILE__` gives (LRM 20.10, 22.13) and foreign code's own `__FILE__`
// alike, while a line directive's name stays as it was written. So the same
// design built from another directory of the project, or from outside it,
// performs nothing anew, and the project moved elsewhere whole makes again only
// what names a source outside it. A manifest linked from elsewhere declares
// its paths from where the link is.
TEST(LyraBuild, ADesignIsKeptWhereverItIsBuiltFrom) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto root = std::filesystem::weakly_canonical(*tmp_or);
  const auto project = root / "project";
  const auto prim = root / "prim";
  WriteProjectNamingItsFiles(project, prim);
  const std::string stage_report =
      std::format("{}:2:11: info: stage", (prim / "rtl" / "stage.sv").string());

  for (const std::string_view backend : {"llvm", "cpp"}) {
    const auto store = root / std::format("store-{}", backend);
    const std::string common = std::format(
        "run --backend {} --cache-dir '{}'", backend, store.string());
    std::optional<std::size_t> kept;
    const std::array<std::pair<std::filesystem::path, std::string>, 3> from = {
        {{project, common},
         {project / "rtl", common},
         {root, std::format("{} --config project/lyra.toml", common)}}};
    for (const auto& [dir, command] : from) {
      const auto run = RunLyraFrom(lyra, dir, command);
      ASSERT_THAT(run, ExitedWithCode(0))
          << backend << " from " << dir.string() << ": " << run.stderr_text;
      EXPECT_NE(
          run.stdout_text.find("rtl/top.sv include/where.svh 4\n"),
          std::string::npos)
          << backend << " from " << dir.string() << ": " << run.stdout_text;
      EXPECT_NE(run.stdout_text.find("c/model.c\n"), std::string::npos)
          << backend << " from " << dir.string() << ": " << run.stdout_text;
      EXPECT_NE(
          run.stderr_text.find("rtl/top.sv:11:5: info: top"), std::string::npos)
          << backend << " from " << dir.string() << ": " << run.stderr_text;
      EXPECT_NE(
          run.stderr_text.find("gen.sv:40:5: info: generated"),
          std::string::npos)
          << backend << " from " << dir.string() << ": " << run.stderr_text;
      EXPECT_NE(run.stderr_text.find(stage_report), std::string::npos)
          << backend << " from " << dir.string() << ": " << run.stderr_text;
      if (!kept) {
        kept = KeptActions(store);
      }
      EXPECT_EQ(KeptActions(store), *kept)
          << backend << " from " << dir.string()
          << " performed a step anew for a design that did not change";
    }
  }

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
          (root / "store-llvm").string(), stats.string()));
  ASSERT_THAT(run, ExitedWithCode(0)) << run.stderr_text;
  const nlohmann::json report = ReadJson(stats);
  ASSERT_FALSE(report.is_discarded()) << "the run wrote no report of itself";
  std::set<std::string> made_again;
  for (const nlohmann::json& unit : report.at("bodies")) {
    for (const nlohmann::json& artifact : unit.at("artifacts")) {
      if (artifact.at("made").get<bool>()) {
        made_again.insert(unit.at("name").get<std::string>());
      }
    }
  }
  EXPECT_EQ(made_again, std::set<std::string>{"prim.stage"})
      << "moving the project with its dependency made again a unit other than "
         "the dependency's, the one unit that names a source outside the "
         "project";

  const auto linked = root / "linked";
  std::filesystem::copy(
      project, linked, std::filesystem::copy_options::recursive);
  std::filesystem::remove(linked / "lyra.toml");
  std::filesystem::create_directories(root / "templates");
  std::filesystem::copy_file(
      project / "lyra.toml", root / "templates" / "lyra.toml");
  std::filesystem::create_symlink(
      std::filesystem::path("..") / "templates" / "lyra.toml",
      linked / "lyra.toml");
  const auto from_link = RunLyraFrom(
      lyra, linked,
      std::format(
          "run --backend llvm --cache-dir '{}'",
          (root / "store-llvm").string()));
  ASSERT_THAT(from_link, ExitedWithCode(0)) << from_link.stderr_text;
  EXPECT_NE(
      from_link.stdout_text.find("rtl/top.sv include/where.svh 4\n"),
      std::string::npos)
      << from_link.stdout_text;
}

// A command leaves behind what it was asked for and nothing else. What a build
// makes on the way to the program goes when the command does, and the store in
// the platform's cache directory appears only once something is kept in it.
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

  auto sh_or = lyra::driver::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << sh_or.error().Text();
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
  EXPECT_EQ(KeptActions(store), kActionsBuildingOneModule)
      << "what the run built is kept in the platform's cache directory";

  const auto built = run("build --backend llvm -o program design.sv");
  ASSERT_THAT(built, ExitedWithCode(0)) << built.stderr_text;
  EXPECT_EQ(CountEntries(temporary), 0U)
      << "a build left what it built in the temporary directory";
  EXPECT_TRUE(std::filesystem::is_regular_file(work / "program"));
}

// Every file an invocation names as something to write is found unwritable
// before the design is read, so the refusal costs nothing. The design here does
// not elaborate, and the place named sits under a regular file, which no
// permission makes writable: a command that read the design first would report
// the design. A directory that is only missing is made.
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
    if (body.at("name") != "Test") continue;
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

  auto sh_or = lyra::driver::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << sh_or.error().Text();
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
// stands in. A call from a plain import is made
// to an export of a package, whose name reaches its subroutine directly, and to
// one of a module, whose name resolves the instance first; the foreign caller
// catches everything around each, so a report that left by unwinding through
// it would land there instead. The corpus cannot state this: the report ends
// the run in failure, and a case passes only on a zero exit status.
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

auto CountOccurrences(std::string_view text, std::string_view needle)
    -> std::size_t {
  std::size_t count = 0;
  for (std::size_t at = text.find(needle); at != std::string_view::npos;
       at = text.find(needle, at + needle.size())) {
    ++count;
  }
  return count;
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
// ran, and how long each tool the build ran took. Building the same design
// again takes every object and the program from the store, so no unit is made
// and nothing is spawned.
TEST(LyraBuild, ARunReportsWhereItsCostWent) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  WriteTwoUnitDesign(src);

  for (const bool first : {true, false}) {
    SCOPED_TRACE(first ? "first build" : "second build");
    const auto trace_path = *tmp_or / "trace.json";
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
        "--time-trace",
        trace_path.string(),
        "--time-trace-granularity",
        "0",
        "--stats-file",
        stats_path.string(),
        src.string()};
    const auto built = RunChildProcess(lyra, args);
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
    // ones the front end declared; the design root is composed from them
    // afterwards and reaches only the stages below MIR.
    ASSERT_TRUE(spans.contains("declare unit"));
    const std::set<std::string> declared = spans.at("declare unit");
    EXPECT_EQ(declared.size(), 3U);
    EXPECT_TRUE(declared.contains("Test"));
    EXPECT_TRUE(declared.contains("std"));
    for (const std::string_view per_unit :
         {"lower to HIR", "lower to MIR", "generate object"}) {
      ASSERT_TRUE(spans.contains(std::string(per_unit))) << per_unit;
      EXPECT_EQ(spans.at(std::string(per_unit)), declared) << per_unit;
    }

    // Every body left objects behind, the design root's among them, and each
    // was made by the first build and taken from the store by the second.
    std::set<std::string> units;
    for (const nlohmann::json& unit : stats.at("bodies")) {
      units.insert(unit.at("name").get<std::string>());
      EXPECT_FALSE(unit.at("artifacts").empty()) << unit.at("name");
      for (const nlohmann::json& object : unit.at("artifacts")) {
        EXPECT_EQ(object.at("kind"), "object");
        EXPECT_GT(object.at("bytes").get<std::uint64_t>(), 0U);
        EXPECT_EQ(object.at("made").get<bool>(), first) << unit.at("name");
      }
    }
    EXPECT_EQ(units.size(), declared.size() + 1);
    EXPECT_TRUE(std::ranges::includes(units, declared));

    // The link is the one child a build on this backend spawns, and a program
    // taken from the store needs none.
    EXPECT_EQ(stats.at("children").size(), first ? 1U : 0U);
    for (const nlohmann::json& child : stats.at("children")) {
      EXPECT_GT(child.at("wall_us").get<std::uint64_t>(), 0U);
      EXPECT_GT(child.at("cpu_us").get<std::uint64_t>(), 0U);
    }

    // A lowering is counted where it is lowered, once for each time the trace
    // times it.
    const auto lowered = std::ranges::count_if(
        trace.at("traceEvents"), [](const nlohmann::json& event) {
          return event.value("name", "") == "lower to HIR";
        });
    EXPECT_GT(lowered, 0);
    EXPECT_EQ(stats.at("work").at("lowerings").get<std::int64_t>(), lowered);

    ASSERT_TRUE(spans.contains("lower scope"));
    EXPECT_TRUE(
        std::ranges::any_of(
            spans.at("lower scope"),
            [](const std::string& scope) { return scope.contains("g["); }))
        << "no span names a generate block";
  }
}

// A build that names no backend is a build on the LLVM backend: every unit
// leaves an object behind, and none of it is C++ text for a host compiler.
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
  for (const nlohmann::json& unit : stats.at("bodies")) {
    EXPECT_FALSE(unit.at("artifacts").empty()) << unit.at("name");
    for (const nlohmann::json& artifact : unit.at("artifacts")) {
      EXPECT_EQ(artifact.at("kind"), "object") << unit.at("name");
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

  auto sh_or = lyra::driver::FindOnPath("sh");
  ASSERT_TRUE(sh_or.has_value()) << sh_or.error().Text();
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
