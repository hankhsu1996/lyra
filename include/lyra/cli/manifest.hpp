#pragma once

#include <cstdint>
#include <filesystem>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include <slang/text/SourceManager.h>

#include "lyra/cli/lock_file.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/assertion_policy.hpp"
#include "lyra/support/covergroup_policy.hpp"

namespace slang::driver {
class Driver;
}  // namespace slang::driver

namespace lyra::cli {

// A path a declaration names for the front end to read, and where it writes
// it: an entry of the file's own, or a word of a command file it lists. What
// the path turns out to name is reported there.
//
// The path is absolute. A relative one is resolved as it is read: from the
// declaring file's directory, or in a command file from the directory the
// front end spells that file's paths from. So a declaration means the same
// thing from any working directory -- which is what lets the file be found
// from a subdirectory at all.
struct DeclaredPath {
  std::string path;
  source::SpanId declared_at;
};

// Source text and everything reading it needs: where an include is searched
// for, what is defined before the first line, where a cell no file lists is
// found by name, and the foreign code its DPI-C imports resolve against
// (LRM 35) with the macros and include directories that code is compiled
// with, which are its own and not the ones the SystemVerilog text is read with.
// A path of the foreign code's is absolute, resolved as a `DeclaredPath` is.
struct SourceSet {
  // Files a build flow writes to list a library's material, read only where
  // the set is read into a build.
  std::vector<DeclaredPath> command_files;
  std::vector<DeclaredPath> files;
  std::vector<DeclaredPath> incdir;
  std::vector<std::string> defines;
  std::vector<std::string> undefines;
  std::vector<DeclaredPath> searchdir;
  std::vector<std::string> searchext;
  std::vector<std::string> dpi;
  std::vector<std::string> dpi_defines;
  std::vector<std::string> dpi_incdir;
};

// What the command files at `paths` list, each read as the front end reads a
// command file given with '-F': its comments, quoting and environment
// variables are the front end's, and a relative path in it is spelled from the
// directory it lies in, as the operating system reaches that directory. What it
// lists is one library's material, as a command file the front end reads as
// one compilation unit's listing ('-C') is, so anything else in it is refused
// where it is written. Where each word lies is numbered in `numbering`, as the
// declarations naming the files were.
auto ReadCommandFiles(
    std::span<const DeclaredPath> paths, slang::SourceManager& sources,
    source::SpanTableBuilder& numbering) -> diag::Result<SourceSet>;

// A named collection of cells (LRM 33.2.1): what something depending on this
// library is given. Its name is what a dependent and a configuration call it,
// so a library nothing names, the one being built, may give none.
struct DeclaredLibrary {
  std::optional<std::string> name;
  SourceSet sources;
  // Include directories of this library that a library depending on it
  // searches too. The ones in `sources` are searched by this library alone.
  std::vector<DeclaredPath> export_incdir;
  // The files the library's notices are in -- its license, the attributions
  // it asks a copy to keep -- which a program built from it prints and a
  // project holding it carries.
  std::vector<std::string> license_files;
};

// What a build calls `library`: the name it gives, or else `work`, the library
// a cell no library claims is compiled into (LRM 33.3.1).
auto LibraryName(const DeclaredLibrary& library) -> std::string;

// A library of the project's own, declared by the file at `manifest`.
struct LocalLibrary {
  std::filesystem::path manifest;
};

// A release of a third-party library Lyra supports, which the build takes from
// a port of it.
struct SupportedLibrary {
  std::string version;
};

using DependencySource = std::variant<LocalLibrary, SupportedLibrary>;

// Another library whose cells this one's cells may name: what it is called,
// how its declaration is found, and where the depending file names it, which is
// where whatever stops the build reaching it is shown.
struct DeclaredDependency {
  std::string name;
  DependencySource source;
  source::SpanId declared_at;
};

// What is run where the library is developed: the cells elaboration starts at,
// the values their parameters take, and the sources only they need. Nothing
// here reaches something that depends on the library.
struct DeclaredDesign {
  std::vector<std::string> top;
  std::vector<std::string> params;
  SourceSet sources;
};

// An option of the front end's that a file may state, with the key of
// `[compile]` naming it.
struct FrontEndOptionKey;

// An option of the front end's that a library's text is written for, as the
// file states it. A list is stated once for each of its values.
struct FrontEndOption {
  const FrontEndOptionKey* option;
  // What the file gives the key, as written.
  std::string value;
};

// The level a text is written to have the front end report a warning at.
enum class WarningLevel : std::uint8_t { kIgnore, kWarn, kError };

// A warning, or a group of them, by the name the front end gives it, and the
// level a library's text is written for.
struct DeclaredWarning {
  std::string name;
  WarningLevel level{};
};

// What a `lyra.toml` declares.
struct Manifest {
  std::filesystem::path path;
  DeclaredLibrary library;
  DeclaredDesign design;
  // In the order the file writes them, which is the order a cell is searched
  // for in them.
  std::vector<DeclaredDependency> dependencies;
  std::optional<bool> single_unit;
  std::optional<support::AssertionPolicy> assertions;
  std::optional<support::CovergroupPolicy> covergroups;
  std::optional<bool> coalesce_comb_updates;
  // Every option of the front end's the library's text is written for: its
  // language version, its default time scale, the tolerant reading of the
  // standard it is written against, a tolerance of a single form the standard
  // forbids, or a way the text is read before it is parsed. The front end
  // reads each over the whole build.
  std::vector<FrontEndOption> front_end_options;
  // The level each warning it names is reported at in the library's text. The
  // front end reads each over the whole build too.
  std::vector<DeclaredWarning> warnings;
};

struct ManifestFound {
  std::filesystem::path path;
};

// No declaration between where the search began and where it stopped. Both are
// carried because a search that stopped at a repository boundary is otherwise
// invisible to whoever reads the message.
struct ManifestAbsent {
  std::filesystem::path started;
  std::filesystem::path stopped;
};

using ManifestSearch = std::variant<ManifestFound, ManifestAbsent>;

// Walks up from `start` for the nearest declaration, stopping at a directory
// holding `.git` or at the filesystem root. The first one found is the whole
// answer: declarations are never merged, so one above another's root cannot
// contribute to it.
auto FindManifest(const std::filesystem::path& start) -> ManifestSearch;

// Hands `front_end` each of `options` and the level of each of `warnings`,
// under whatever it was given on its command line already, which stands over
// them: where it was given an option that takes one value it keeps that value,
// the values of a list join the ones it has, and a level it was given for a
// warning by that warning's name is the one it keeps. A level it was given more
// broadly, for a group or for every warning, gives way to the narrower one, as
// the front end resolves every warning option.
void ApplyReading(
    std::span<const FrontEndOption> options,
    std::span<const DeclaredWarning> warnings,
    slang::driver::Driver& front_end);

// The declarations one build is made from: the library being built, and before
// it every library it reaches through a dependency, each once and after
// everything it depends on itself.
//
// Which port of each supported library the build takes is recorded in the
// root's lock file, and only the root's.
struct Declarations {
  std::vector<Manifest> dependencies;
  // Every file of each port the build takes, a release whose text the build's
  // user does not write, named by the path it resolves to.
  std::vector<std::filesystem::path> published_files;
  Manifest root;
  std::filesystem::path lock_path;
  // The lock as the build found it, and as the build leaves it.
  LockFile lock_found;
  LockFile lock;
};

// Each library named is taken as though the lock recorded nothing of it, so at
// the latest port of its release the store holds. A build names none.
struct NamedLibraries {
  std::vector<std::string> names;
};

// Every library the lock records is taken so.
struct EveryLibrary {};

// Which of the lock's records a resolution sets aside, as `cargo update` does
// for the packages it is given, or for every one where it is given none.
using LibrariesToUpdate = std::variant<NamedLibraries, EveryLibrary>;

// Where the ports a supported library is taken from are: the store a run was
// given, or else the one Lyra ships beside the binary at `binary_path`, found
// only once a dependency asks for a port.
struct PortStoreChoice {
  std::optional<std::filesystem::path> given;
  std::string_view binary_path;
};

// Reads and validates the declaration at `path` and every declaration it
// reaches. Every key is checked against the schema -- an unrecognized one is an
// error rather than a warning, so a typo cannot silently compile something else
// and so a table this version does not know is a loud failure rather than a
// quiet one.
//
// A library is one thing in a build, so a name declared by two files is
// refused, as is a library that reaches itself. The build is read under the
// options and warning levels `invocation`'s command line gave its front end
// and then the root's, as the front end resolves them, and the root's are
// given to `invocation` beneath its command line's. What a library that is
// depended on states of an option or a warning's level, which the front end
// reads over the whole build, is refused rather than read under the build's
// answer where the front end reads the two differently, since one build cannot
// give each library its own. A value the front end does not take is refused
// where its file states it, whatever the command line gives.
//
// A supported library is taken at the port the root's lock records for its
// version, or where the lock records none, or `to_update` sets its record
// aside, at the latest port of that version the store holds; a port whose
// content is not what it was prepared with, or not what the lock recorded, is
// refused, and so is a name in `to_update` the build takes no port of.
//
// Each file is read through `sources`, the source manager every diagnostic is
// shown against, and where each piece of it a declaration or a refusal names
// lies is numbered in `numbering`, so a refusal is shown at its place in the
// file.
auto LoadDeclarations(
    const std::filesystem::path& path, slang::SourceManager& sources,
    slang::driver::Driver& invocation, const PortStoreChoice& ports,
    const LibrariesToUpdate& to_update, source::SpanTableBuilder& numbering)
    -> diag::Result<Declarations>;

}  // namespace lyra::cli
