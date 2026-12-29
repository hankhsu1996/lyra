#pragma once

#include <cstddef>
#include <filesystem>
#include <nlohmann/json_fwd.hpp>
#include <optional>
#include <string>
#include <string_view>

#include "conformance/framework/process.hpp"
#include "lyra/ports/port.hpp"

namespace lyra::test {

// Where the compiler under test is, as this run was given it.
auto ResolveLyra() -> std::filesystem::path;

// Where the examples a reader is handed are, as this run was given them.
auto ResolveShippedExamples() -> std::filesystem::path;

// Where this run was given something the test declared it needs, named from the
// workspace root.
auto ResolveDeclaredInput(std::string_view workspace_path)
    -> std::filesystem::path;

// The symbol lister of the LLVM release Lyra links, as this run was given it.
// The shipped runtime carries that release's bitcode beside its machine code,
// and a host's `nm` may read it through whatever release's plugin the host has,
// listing nothing for an object it cannot read and still exiting 0.
auto ResolveLlvmNm() -> std::filesystem::path;

// The object dumper of the same release, for what the lister does not say: the
// relocations each section of an object carries.
auto ResolveLlvmObjdump() -> std::filesystem::path;

// The clang++ of the LLVM release Lyra links, as this run was given it. A test
// whose answer depends on what clang makes of a program names this one rather
// than whatever a machine has on PATH, so it gives the same answer wherever it
// runs, the remote executor included, which has no clang of its own.
auto ResolveClangxx() -> std::filesystem::path;

// The GCC of the machine running the test. The remote executor's image carries
// one, so a test that asks a question of GCC beside clang runs anywhere.
auto ResolveHostGcc() -> std::filesystem::path;

// The clang installed on the machine running the test, with everything an
// installation carries beside the compiler: a linker that reads bitcode, the
// sanitizer's headers. Only a machine with one can run a test that asks for it.
auto ResolveHostClang() -> std::filesystem::path;

// A host compiler a case runs under: what the case is called under it, and
// where the test finds it. A case run under each, side by side, is a question
// about what each compiler does with the same input.
struct HostCompiler {
  std::string_view name;
  std::filesystem::path (*find)();
};

// Runs lyra from `dir`, which is what a declaration search reads and what no
// argument can express.
auto RunLyraFrom(
    const std::filesystem::path& lyra, const std::filesystem::path& dir,
    std::string_view args) -> conformance::framework::ProcessOutcome;

// The smallest design that produces observable output. What the cases using it
// are about is what surrounds a design, so the design itself carries no weight
// beyond proving the program ran.
auto WriteTrivialSource(const std::filesystem::path& path) -> void;

// A design whose four DPI-C imports are defined in foreign code handed over
// compiled, each of which calls back the design's export: given 10, it prints
// "foreign 21 22 23 24" when every import reached the function written for it.
auto WriteForeignCodeDesign(const std::filesystem::path& path) -> void;

// Compiles that foreign code into `dir` with the host's C compiler, in each
// form a library is handed over in: `object.o`, `libarchive.a`, a shared
// library `shared/libshared.so.1` declaring that soname with
// `shared/libshared.so` a link to it, and `plain/libplain.so` declaring none,
// which the bootstrap file `plain/libraries` lists (LRM J.4.1). Beside
// `libshared.so.1` lies another `libplain.so`, defining its import otherwise,
// so a program that loads a library of that name from anywhere but where it
// was named prints another number.
auto CompileForeignCodeInto(const std::filesystem::path& dir)
    -> conformance::framework::ProcessOutcome;

// Writes the metadata of the tree `store` holds for `port`, stating the port
// and the digest of what the tree holds, as a port Lyra ships carries it.
// Answers why it could not.
auto PreparePort(
    const std::filesystem::path& store, const lyra::ports::PortIdentity& port)
    -> std::optional<std::string>;

// Writes `text` as the whole of `path`, making the directories it lies in.
auto WriteFile(const std::filesystem::path& path, std::string_view text)
    -> void;

// What `path` holds, byte for byte; nothing where there is no such file.
auto ReadWholeFile(const std::filesystem::path& path) -> std::string;

// Three libraries in a chain, `soc` on `prim` on `base`, written so that each
// thing one library could leak into another is observable: `soc` and `prim`
// each hold a cell `fifo`, a header `who.svh` and a define `FLAVOUR`, `soc`
// is one compilation unit that defines a macro before `prim` is read, and only
// `prim` declares that it uses `base`. `base` and `soc`'s design each call a
// foreign function only their own source set supplies, compiled under macros
// of its own, and `soc` and `base` each find a cell `found_cell` by searching a
// directory of their own. Beside `soc`'s own declaration, `reach.toml` declares
// a root naming a cell of `base`, which `soc` never declared it uses.
auto WriteLibraryChain(const std::filesystem::path& root) -> void;

// A project at `root / "top"` whose design instantiates a cell of the library
// at `root / "noted"`, each library naming files its notices are in: `noted`
// two, whose text `kNotedLibraryNotices` is, and `top` one, whose text
// `kTopLibraryNotices` is, each as a program prints it, after the library's
// name.
auto WriteNotedProject(const std::filesystem::path& root) -> void;
inline constexpr std::string_view kNotedLibraryNotices =
    "noted\n\nthe noted library's license\n\nthe noted library's notice\n";
inline constexpr std::string_view kTopLibraryNotices =
    "top\n\nthe design's own license\n";

// A project at `project` whose design names a header, a function of its
// compilation unit, foreign code, a line directive and a library at `prim`
// outside its directory, each saying where it was written.
auto WriteProjectNamingItsFiles(
    const std::filesystem::path& project, const std::filesystem::path& prim)
    -> void;

// How many entries a directory holds, none where there is no directory.
auto CountEntries(const std::filesystem::path& dir) -> std::size_t;

// How many times `needle` stands in `text`, no two of them overlapping.
auto CountOccurrences(std::string_view text, std::string_view needle)
    -> std::size_t;

// The line of what a program wrote that says what stopped it, past any warning
// before it; its first line where none says so.
auto ErrorIn(const std::string& text) -> std::string;

// How many actions a store holds a result of.
auto CachedActions(const std::filesystem::path& store) -> std::size_t;

// A file a run wrote about itself, parsed. A file that is absent or is not
// JSON answers with a discarded value, so the caller reports it as the run
// having written nothing rather than crashing on it.
auto ReadJson(const std::filesystem::path& path) -> nlohmann::json;

// The `design_cache` record in the statistics a run wrote at `path`, or an
// empty object where there is none, which holds no key a check expects.
auto DesignCacheOf(const std::filesystem::path& path) -> nlohmann::json;

}  // namespace lyra::test
