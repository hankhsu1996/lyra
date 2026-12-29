#include "tests/framework/cli_fixture.hpp"

#include <cstddef>
#include <cstdlib>
#include <filesystem>
#include <format>
#include <fstream>
#include <gtest/gtest.h>
#include <ios>
#include <iterator>
#include <memory>
#include <nlohmann/json.hpp>
#include <optional>
#include <string>
#include <string_view>
#include <system_error>
#include <vector>

#include "conformance/framework/process.hpp"
#include "lyra/ports/port.hpp"
#include "tools/cpp/runfiles/runfiles.h"

namespace lyra::test {

using conformance::framework::ProcessOutcome;
using conformance::framework::RunShellScript;

using bazel::tools::cpp::runfiles::Runfiles;

auto ResolveDeclaredInput(std::string_view workspace_path)
    -> std::filesystem::path {
  std::string err;
  std::unique_ptr<Runfiles> runfiles{Runfiles::CreateForTest(&err)};
  EXPECT_TRUE(runfiles) << err;
  if (!runfiles) return {};
  return runfiles->Rlocation(std::format("_main/{}", workspace_path));
}

namespace {

// Where this run was given a tool the test names by an environment variable
// holding its runfiles location.
auto ResolveNamedTool(const char* variable) -> std::filesystem::path {
  std::string err;
  std::unique_ptr<Runfiles> runfiles{Runfiles::CreateForTest(&err)};
  EXPECT_TRUE(runfiles) << err;
  const char* location = std::getenv(variable);
  EXPECT_NE(location, nullptr) << "the test declares no " << variable;
  if (!runfiles || location == nullptr) return {};
  return runfiles->Rlocation(location);
}

auto ResolveOnPath(std::string_view executable) -> std::filesystem::path {
  std::optional<std::filesystem::path> found =
      conformance::framework::FindOnPath(executable);
  EXPECT_TRUE(found) << "'" << executable << "' is not on PATH";
  return found.value_or(std::filesystem::path{});
}

}  // namespace

auto ResolveLyra() -> std::filesystem::path {
  return ResolveDeclaredInput("lyra_unstamped");
}

auto ResolveShippedExamples() -> std::filesystem::path {
  return ResolveDeclaredInput("examples");
}

auto ResolveLlvmNm() -> std::filesystem::path {
  return ResolveNamedTool("LLVM_NM");
}

auto ResolveLlvmObjdump() -> std::filesystem::path {
  return ResolveNamedTool("LLVM_OBJDUMP");
}

auto ResolveClangxx() -> std::filesystem::path {
  return ResolveNamedTool("CLANGXX");
}

auto ResolveHostGcc() -> std::filesystem::path {
  return ResolveOnPath("g++");
}

auto ResolveHostClang() -> std::filesystem::path {
  return ResolveOnPath("clang++");
}

auto RunLyraFrom(
    const std::filesystem::path& lyra, const std::filesystem::path& dir,
    std::string_view args) -> ProcessOutcome {
  return RunShellScript(
      std::format("cd '{}' && '{}' {}", dir.string(), lyra.string(), args));
}

auto PreparePort(
    const std::filesystem::path& store, const lyra::ports::PortIdentity& port)
    -> std::optional<std::string> {
  const std::filesystem::path tree =
      store / port.name / port.version / std::to_string(port.port_version);
  const auto digest = lyra::ports::DigestOfPreparedTree(tree);
  if (!digest) {
    return digest.error();
  }
  std::ofstream out(tree / lyra::ports::kPortMetadataFile);
  out << lyra::ports::RenderPortMetadata({.identity = port, .digest = *digest});
  out.close();
  if (!out) {
    return std::format("cannot write the metadata of '{}'", tree.string());
  }
  return std::nullopt;
}

auto WriteTrivialSource(const std::filesystem::path& path) -> void {
  std::ofstream out(path);
  out << "module Test;\n"
      << "  initial $display(\"ran %0d\", 6 * 7);\n"
      << "endmodule\n";
}

auto WriteForeignCodeDesign(const std::filesystem::path& path) -> void {
  std::ofstream out(path);
  out << "module Test;\n"
      << "  import \"DPI-C\" context function int from_object(int x);\n"
      << "  import \"DPI-C\" context function int from_archive(int x);\n"
      << "  import \"DPI-C\" context function int from_shared(int x);\n"
      << "  import \"DPI-C\" context function int from_plain(int x);\n"
      << "  export \"DPI-C\" function twice;\n"
      << "  function int twice(int x);\n"
      << "    return 2 * x;\n"
      << "  endfunction\n"
      << "  initial $display(\"foreign %0d %0d %0d %0d\", from_object(10),\n"
      << "                   from_archive(10), from_shared(10), "
         "from_plain(10));\n"
      << "endmodule\n";
}

auto CompileForeignCodeInto(const std::filesystem::path& dir)
    -> ProcessOutcome {
  return RunShellScript(
      R"sh(set -e
cd "$0"
mkdir -p shared plain
define() {
  printf 'int twice(int x);\nint %s(int x) { return twice(x) + %s; }\n' \
    "$1" "$2" > "$3"
}
define from_object 1 object.c
define from_archive 2 archive.c
define from_shared 3 shared.c
define from_plain 4 plain.c
define from_plain 40 decoy.c
cc -c -fPIC object.c -o object.o
cc -c -fPIC archive.c -o archive.o
ar rcs libarchive.a archive.o
cc -shared -fPIC -Wl,-soname,libshared.so.1 shared.c -o shared/libshared.so.1
ln -sf libshared.so.1 shared/libshared.so
cc -shared -fPIC plain.c -o plain/libplain.so
cc -shared -fPIC decoy.c -o shared/libplain.so
printf '#! SV_LIBRARIES\n  # the one declaring no soname\n\n  libplain\n' \
  > plain/libraries
)sh",
      std::vector<std::string>{dir.string()});
}

auto ReadWholeFile(const std::filesystem::path& path) -> std::string {
  std::ifstream in(path, std::ios::binary);
  return std::string{
      std::istreambuf_iterator<char>(in), std::istreambuf_iterator<char>()};
}

auto WriteFile(const std::filesystem::path& path, std::string_view text)
    -> void {
  std::filesystem::create_directories(path.parent_path());
  std::ofstream(path) << text;
}

auto WriteNotedProject(const std::filesystem::path& root) -> void {
  WriteFile(
      root / "noted" / "lyra.toml",
      "[library]\nname = \"noted\"\nfiles = [\"noted_cell.sv\"]\n"
      "license_files = [\"COPYING\", \"legal/NOTICE\"]\n");
  WriteFile(
      root / "noted" / "noted_cell.sv", "module noted_cell;\nendmodule\n");
  WriteFile(root / "noted" / "COPYING", "the noted library's license\n");
  WriteFile(
      root / "noted" / "legal" / "NOTICE", "the noted library's notice\n");
  WriteFile(
      root / "top" / "lyra.toml",
      "[library]\nname = \"top\"\nfiles = [\"top.sv\"]\n"
      "license_files = [\"LICENSE\"]\n"
      "\n[design]\ntop = [\"Top\"]\n"
      "\n[dependencies]\nnoted = { path = \"../noted\" }\n");
  WriteFile(
      root / "top" / "top.sv",
      "module Top;\n  noted_cell n ();\n"
      "  initial $display(\"the design ran\");\nendmodule\n");
  WriteFile(root / "top" / "LICENSE", "the design's own license\n");
}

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

auto CountEntries(const std::filesystem::path& dir) -> std::size_t {
  std::error_code ec;
  const std::filesystem::directory_iterator entries(dir, ec);
  return ec ? 0
            : static_cast<std::size_t>(std::ranges::distance(
                  entries, std::filesystem::directory_iterator{}));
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

auto ErrorIn(const std::string& text) -> std::string {
  const std::size_t error = text.find("error:");
  const std::size_t from = error == std::string::npos ? 0 : error;
  return text.substr(from, text.find('\n', from) - from);
}

auto CachedActions(const std::filesystem::path& store) -> std::size_t {
  return CountEntries(store / "ac");
}

auto ReadJson(const std::filesystem::path& path) -> nlohmann::json {
  std::ifstream in(path);
  return nlohmann::json::parse(in, nullptr, false);
}

auto DesignCacheOf(const std::filesystem::path& path) -> nlohmann::json {
  const nlohmann::json stats = ReadJson(path);
  if (stats.is_discarded() || !stats.contains("design_cache")) {
    return nlohmann::json::object();
  }
  return stats.at("design_cache");
}

}  // namespace lyra::test
