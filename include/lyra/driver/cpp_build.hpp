#pragma once

#include <cstddef>
#include <expected>
#include <filesystem>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/backend/cpp/api.hpp"
#include "lyra/backend/cpp/artifact.hpp"
#include "lyra/backend/cpp/type_operation_bodies.hpp"
#include "lyra/compiler/unit_pipeline.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/dpi/abi_header.hpp"
#include "lyra/driver/action_cache.hpp"
#include "lyra/driver/dpi_boundary.hpp"
#include "lyra/driver/pch.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::driver {

// The compiler a build takes when none was named: the first of `clang++` and
// `c++` on PATH. Clang comes first because the header it prepares carries the
// runtime's instantiations as well as its declarations, so each unit costs
// least under it; `c++` is the name every system with a C++ compiler answers
// to. Nothing where neither is found.
auto FindUsualCompiler() -> std::optional<std::filesystem::path>;

// How this host turns emitted C++ into a program: which compiler to invoke,
// what to do about the precompiled header, what each compile is told that
// changes what it produces, whether to optimize with the runtime, and how much
// of the machine to take while doing it.
// Resolved once at the CLI boundary and passed unchanged down every path, so
// the recipe an emitted project carries and the compile Lyra performs cannot
// disagree about the toolchain.
//
// What a build produces, and whether it works at all, is baked into that
// recipe. How much of a machine to take, and where to keep things, are not:
// both are true of one machine at one moment, so the recipe asks its own
// caller and keeps what it prepares beside itself.
struct HostBuild {
  std::filesystem::path cxx;
  pch::Policy pch = pch::Policy::kAttempt;
  // Its sanitizer is what the host compiler checks the code it compiles for,
  // linking its own sanitizer's runtime: none where the program's sanitizer
  // goes with another compiler's, as on the execution backend, whose code
  // generator pairs its instrumentation with the runtime its own release ships.
  CodeGenOptions code_gen;
  LinkTimeOptimization link_time = LinkTimeOptimization::kNone;
  // How many host compiles may run at once, already a positive count.
  std::size_t compile_width = 1;
};

// A file a build compiles: where it is in the project, the identifier the
// source declares the unit it was written for under, and each file of the
// project compiling it reads -- every one it reaches through an include, as
// what wrote each file recorded. A file written for nothing the source named
// has no identifier.
struct TranslationUnit {
  std::string relpath;
  std::string source_name;
  std::vector<std::string> includes;
};

// What the steps after emission need, carried rather than recovered by reading
// the directory back: the translation units a build compiles, and what each
// unit stated of the program's foreign name space (LRM 35), which the project's
// own assembly writes because the party that reads it is the user's C compiler.
struct EmittedCppSources {
  std::vector<TranslationUnit> translation_units;
  std::vector<dpi::AbiFragment> dpi_fragments;
};

// What writing one body of a unit left in the project: which body it is, and
// the identifier the source declares its unit under; the files a build
// compiles -- the body's code and the static data recording the places it
// names, where it names any -- and the text of what the unit states of the
// program's foreign name space where it states anything; its declarations,
// each stated alike by every body stating it; and code every unit naming a
// container type writes alike, which a build compiles once. The last two are
// written where the bodies are collected, once.
struct WrittenUnit {
  std::string body_name;
  std::string source_name;
  std::vector<TranslationUnit> translation_units;
  std::optional<std::string> dpi_fragment;
  std::vector<backend::cpp::CppArtifact> declarations;
  std::vector<backend::cpp::CppArtifact> shared_code;
};

// What rendering one body's semantic form made, which is all writing its files
// needs of it: the files of its code and declarations, every piece of source
// whose record its code names, and what it states of the foreign name space.
struct RenderedBody {
  backend::cpp::CppUnitArtifacts artifacts;
  std::vector<source::SpanId> pieces;
  std::optional<std::string> foreign;
};

// Where a build keeps what rendering each body made, so a later build writes a
// body whose lowering reads nothing new without lowering it: the store, and
// the code generator, this compiler's own executable, which made every result
// kept there.
struct RenderingStore {
  ActionCache* actions;
  std::filesystem::path code_generator;
};

// Writes the emitted C++ sources of a project into a directory. A body's code
// is written and released as soon as it is rendered, and its declarations as
// soon as it is collected, so what an emit holds is the bodies in flight
// rather than the design.
//
// A unit this backend has no form for is refused as it arrives, and the other
// units are still attempted, so one run names every gap rather than the first.
// What the directory then holds is the units that did render: a run that
// reported produces nothing any later step carries forward.
class CppProjectSink {
 public:
  // How the body of an operation of one unit's type is built, as the pipeline
  // builds it, which this target asks of each unit it writes.
  using BodyBuilderFor =
      std::function<backend::cpp::BodyBuilder(const mir::CompilationUnit&)>;

  // `sink` is the run's. A file a collected unit or the root cannot write is
  // reported into it; once it holds an error the program entry is not written,
  // because files short of the design are not a program. What `debug_info`
  // asks of the build the text states; the design's sources are named from
  // `compilation_directory`, which is where a debugger reads one the text
  // names. Given `store`, what rendering each body makes is kept there and
  // taken from there; without it every body is lowered.
  CppProjectSink(
      std::filesystem::path dir, SourceFormatting formatting,
      DebugInfo debug_info, std::filesystem::path compilation_directory,
      BodyBuilderFor body_builder_for, std::optional<RenderingStore> store,
      diag::DiagnosticSink& sink)
      : dir_(std::move(dir)),
        formatting_(formatting),
        debug_info_(debug_info),
        compilation_directory_(std::move(compilation_directory)),
        body_builder_for_(std::move(body_builder_for)),
        store_(std::move(store)),
        sink_(&sink) {
  }

  // Writes the translation unit realizing one body, and the one defining the
  // static data recording the places that code names, its pieces of source
  // lying where `positions` says, and hands back the unit's declarations, among
  // them the class of each run-time-sized container type it names; or nothing,
  // every construct the body holds that this target has no form for having
  // been reported into `refusals`. Where rendering a body is kept, it is one
  // action whose inputs are what the body's lowering reads, and what an earlier
  // build kept of it is taken instead of lowering the body. Every file a body
  // writes is named for it, and nothing here reads what the sink collects, so
  // several bodies may be written at once.
  [[nodiscard]] auto Write(
      const compiler::BodyToLower& body, const source::PresumedLocs& positions,
      diag::DiagnosticSink& refusals) const -> std::optional<WrittenUnit>;

  // Writes the design root as a body is written, from its semantic form, which
  // every build composes.
  [[nodiscard]] auto WriteRoot(
      const mir::CompilationUnit& root, const source::PresumedLocs& positions,
      diag::DiagnosticSink& refusals) const -> std::optional<WrittenUnit>;

  // Collects what writing a body left, in the order it is called, which is the
  // order a build compiles the units in. The declarations and the shared code
  // it handed back are written here: every body stating one states it alike, so
  // one another body wrote already is not written again, and one that reads
  // otherwise is this compiler's defect.
  void Collect(WrittenUnit written);

  // Closes the project: the design root's own files, which writing `root` left
  // as `written`, and the program entry, which hands the runtime the program's
  // `notices`. None of them may be written until every unit has been
  // collected, nor once anything has been reported.
  void Finish(
      const mir::CompilationUnit& root, WrittenUnit written,
      std::string_view notices);

  // Hands over what emission produced, in the order the units were collected,
  // each translation unit with every file of the project it reaches.
  [[nodiscard]] auto TakeSources() -> EmittedCppSources;

 private:
  [[nodiscard]] auto Render(
      const mir::CompilationUnit& unit, const source::PresumedLocs& positions,
      diag::DiagnosticSink& refusals) const -> std::optional<RenderedBody>;
  [[nodiscard]] auto LowerAndRender(
      const compiler::BodyToLower& body, const source::PresumedLocs& positions,
      diag::DiagnosticSink& refusals) const -> std::optional<RenderedBody>;
  // Writes the files of `rendered`, the body `body_name` of the unit
  // `unit_name`, and those of the static data its code names.
  [[nodiscard]] auto WriteRendered(
      const std::string& unit_name, const std::string& body_name,
      const std::string& source_name, RenderedBody rendered,
      const source::PresumedLocs& positions,
      diag::DiagnosticSink& refusals) const -> std::optional<WrittenUnit>;
  [[nodiscard]] auto WriteArtifact(const backend::cpp::CppArtifact& file) const
      -> diag::Result<void>;
  // Gives every file written the `#line` directives its marks of source lines
  // call for, where the build states lines.
  void ResolveLineDirectives();
  // Writes the declarations `written` handed back that no body collected
  // before it wrote, reporting a file that could not be written; and the
  // shared code it handed back the same way, each such file a translation
  // unit of its own.
  void WriteDeclarations(WrittenUnit& written);
  void WriteSharedCode(WrittenUnit& written);
  // Whether `file`, which `written` states, is written for the first time; a
  // file stated before that reads otherwise is this compiler's defect.
  auto FirstStated(
      const WrittenUnit& written, const backend::cpp::CppArtifact& file)
      -> bool;

  std::filesystem::path dir_;
  SourceFormatting formatting_;
  DebugInfo debug_info_;
  std::filesystem::path compilation_directory_;
  BodyBuilderFor body_builder_for_;
  std::optional<RenderingStore> store_;
  diag::DiagnosticSink* sink_;
  // Each file several bodies may state written so far -- a declaration, or
  // shared code -- by its path, as a digest of what it says.
  std::unordered_map<std::string, stable_hash::Fingerprint> stated_;
  // The files of the project each declaration written so far includes, by its
  // path.
  std::unordered_map<std::string, std::vector<std::string>> includes_of_;
  // Formatting runs one process over every file rather than one per file, so
  // what was written is remembered while the text itself is not.
  std::vector<std::string> written_;
  std::vector<TranslationUnit> translation_units_;
  std::vector<dpi::AbiFragment> dpi_fragments_;
};

// Completes a self-contained C++ project in `dir` around sources a
// `CppProjectSink` has already written: the design's DPI-C boundary surface
// with a copy of each foreign input -- of a source, of every file its compile
// reads, which `host`'s compiler is asked to list -- a `build.sh` recipe, a
// bundled copy of `runtime`, and the `notices` of everything the project
// holds, the text its program prints. The directory then builds with no
// external include or link paths, and on a machine that has never seen the
// original foreign inputs.
//
// The compiler is baked into the recipe, so the project builds in a shell with
// nothing configured -- which is what self-contained has to mean. Carried to a
// machine where that path means nothing, the recipe takes a replacement as an
// argument.
auto AssembleProject(
    const RuntimeLocation& runtime, const EmittedCppSources& sources,
    const std::filesystem::path& dir, const HostBuild& host,
    std::span<const DpiLinkInput> dpi_inputs, std::string_view notices)
    -> diag::Result<void>;

// The digest of the prelude's input files as `cxx` reads them under `options`:
// every file the compiler lists as the prelude's dependencies, the C++
// library's and the system's among them, by their content. What an emitted file
// includes of the runtime is the prelude or a header the prelude reaches, so
// this is everything such a compile reads beyond the project's own files. A
// compiler that cannot compile the prelude can compile nothing a design emits,
// and is reported here in its own words.
auto DigestOfPreludeInputs(
    const std::filesystem::path& cxx, const std::filesystem::path& include_root,
    const CodeGenOptions& options) -> diag::Result<stable_hash::Fingerprint>;

// Compiles each emitted translation unit in `dir` to its object, as many at
// once as `host` was told to take, in the order given, and reports every one
// that failed rather than the first; a non-zero compiler exit surfaces its
// stderr. Each compile is an action whose inputs are what the compiler reads
// of the project -- the file and every file of the project it includes -- and
// what it reads of the runtime and the system, the compiler and the level, so
// a file whose text and whose includes are unchanged is compiled once, in this
// build or any other, until something it reads changes.
//
// The compiler is invoked directly rather than through the recipe an emitted
// project ships. The two are not interchangeable: the recipe compiles against
// the copy of the runtime bundled beside it, which is what makes the project
// portable, while this compiles against the installed runtime and copies
// nothing. Sharing `HostBuild` is what keeps them agreeing on the toolchain
// regardless.
//
// `link_time` is the flag each compile is also told, where the build optimizes
// the program whole at the link.
auto CompileTranslationUnits(
    const std::filesystem::path& dir,
    std::span<const TranslationUnit> translation_units,
    const RuntimeLocation& runtime, const HostBuild& host,
    std::optional<std::string_view> link_time, ActionCache& actions)
    -> diag::Result<std::vector<ActionResult>>;

// The first of `kLinkTimeForms` that `host`'s compiler and the linker it
// drives accept, found by compiling and linking `kLinkTimeProbe` with each in
// turn; nothing where none is. A build with no form is built the plain way, so
// a probe that cannot run answers nothing too. The probe is an action whose
// inputs are the compiler and the forms, so it runs once per compiler.
auto AcceptedLinkTimeForm(const HostBuild& host, ActionCache& actions)
    -> std::optional<LinkTimeForm>;

// What the link is told under `form` at `level` and `width`: the compile's
// flag, the level, which a C++ driver hands its link-time optimization only
// when the link names one, how many partitions it optimizes at once, and where
// `cache` is given and the form names a cache, that flag and the directory.
auto LinkFlagsFor(
    const LinkTimeForm& form, OptimizationLevel level, std::size_t width,
    const std::optional<std::filesystem::path>& cache)
    -> std::vector<std::string>;

// Compiles the runtime's own sources with the host compiler, as many at once as
// `host` was told to take, each told what the runtime's build states for it,
// checked for `host`'s sanitizer, and told the flag `link_time` where the build
// optimizes the program whole at the link. Lyra's own sources read the headers
// an emitted file reads, so each is offered the header prepared for those, laid
// out in `dir`. Each compile is an action whose inputs are the file, the whole
// source tree it may include from, what a compile offered that header reads
// besides, the compiler and what it is told, so the runtime is compiled once
// per compiler and stays kept across designs.
auto CompileRuntimeSources(
    const RuntimeLocation& runtime, const HostBuild& host,
    std::optional<std::string_view> link_time, ActionCache& actions,
    const std::filesystem::path& dir)
    -> diag::Result<std::vector<ActionResult>>;

// A version of a library's names that `library`, a shared library a link takes,
// was built against and that no library the link found has.
struct MissingVersion {
  std::string library;
  std::string version;

  auto operator<=>(const MissingVersion&) const = default;
};

// A link that found names nothing it links defines: each name once, sorted, so
// the report is the same whichever linker wrote it and however many places
// refer to each, and the lines of the linker's report that are about anything
// else, empty where there are none. A name a shared library needs at a version
// is told by the version alone, sorted by library, since what is missing is a
// library new enough to have it.
struct UndefinedNames {
  std::vector<std::string> names;
  std::vector<MissingVersion> missing_versions;
  std::string rest;
};

// Why a link made no program: names nothing defines, or any other failure,
// with what the linker said.
using LinkFailure = std::variant<UndefinedNames, diag::Diagnostic>;

// Links `inputs` -- objects, archives and shared libraries, whatever produced
// them, and the words that say how the link takes each -- in their order into
// the executable at `program`, telling the link `flags`. The host C++ compiler
// drives the link, because the runtime library is C++ and that driver is what
// names the libraries it needs.
auto LinkProgram(
    std::span<const std::string> inputs, std::span<const std::string> flags,
    const std::filesystem::path& program, const std::filesystem::path& cxx)
    -> std::expected<void, LinkFailure>;

// The versions the shared libraries among `inputs` need that a program `cxx`
// links could not give them, found by linking those libraries alone into
// `trial`. No design is part of that, so it is asked before one is read.
// Whatever else the trial finds missing the design may supply, so it is no
// answer, and neither is a trial that cannot run. Empty where the linker checks
// no version, as mold does not.
auto FindMissingVersions(
    std::span<const DpiLinkInput> inputs, const std::filesystem::path& trial,
    const std::filesystem::path& cxx) -> std::vector<MissingVersion>;

}  // namespace lyra::driver
