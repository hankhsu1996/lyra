#include "lyra/cli/commands.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <exception>
#include <expected>
#include <filesystem>
#include <format>
#include <fstream>
#include <functional>
#include <iostream>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include <fmt/format.h>
#include <llvm/BinaryFormat/Magic.h>
#include <slang/ast/ASTSerializer.h>
#include <slang/ast/Compilation.h>
#include <slang/ast/symbols/CompilationUnitSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/diagnostics/Diagnostics.h>
#include <slang/driver/Driver.h>
#include <slang/text/Json.h>
#include <slang/text/SourceManager.h>

#include "lyra/backend/cpp/naming.hpp"
#include "lyra/backend/cpp/type_operation_bodies.hpp"
#include "lyra/backend/llvm/emit.hpp"
#include "lyra/backend/llvm/link_time_optimization.hpp"
#include "lyra/backend/llvm/type_operation_collector.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/cli/command_line.hpp"
#include "lyra/cli/lock_file.hpp"
#include "lyra/cli/manifest.hpp"
#include "lyra/compiler/compile.hpp"
#include "lyra/compiler/design_root.hpp"
#include "lyra/compiler/lower_design.hpp"
#include "lyra/compiler/unit_pipeline.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/render.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/dpi/abi_header.hpp"
#include "lyra/driver/action_cache.hpp"
#include "lyra/driver/claimed_file.hpp"
#include "lyra/driver/cpp_build.hpp"
#include "lyra/driver/dpi_boundary.hpp"
#include "lyra/driver/notices.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/driver/scratch_directory.hpp"
#include "lyra/driver/subprocess.hpp"
#include "lyra/frontend/load.hpp"
#include "lyra/frontend/reporter.hpp"
#include "lyra/hir/dump.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/dump.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/dump.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/observed/inputs.hpp"
#include "lyra/ports/port.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/program/program_sink.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/statistics/statistics.hpp"
#include "lyra/status/status.hpp"
#include "lyra/support/lowering_policy.hpp"
#include "lyra/support/parameter_propagation.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::cli {

namespace {

// Where the bundled runtime headers and archive live, relative to this
// executable.
auto ResolveRuntime(const CommandContext& ctx)
    -> std::optional<driver::RuntimeLocation> {
  auto loc_or = driver::ResolveRuntimeLocation(
      std::string(ctx.program_path), ctx.args->runtime_statistics);
  if (!loc_or) {
    ctx.sink->Report(std::move(loc_or.error()));
    return std::nullopt;
  }
  return *std::move(loc_or);
}

// The notices a program built from the design carries, on either backend.
auto ProgramNoticesOf(
    const CommandContext& ctx, const driver::RuntimeLocation& runtime)
    -> std::optional<std::string> {
  auto notices =
      driver::ProgramNotices(runtime.notices, ctx.args->library_notices);
  if (!notices) {
    ctx.sink->Report(std::move(notices.error()));
    return std::nullopt;
  }
  return *std::move(notices);
}

// The compiler named with `--cxx`, or the one a build takes when none is
// named.
auto ResolveCompiler(const CommandContext& ctx)
    -> std::optional<std::filesystem::path> {
  if (ctx.args->cxx) {
    auto named = observed::FindProgramByName(*ctx.args->cxx);
    if (!named) {
      ctx.sink->Report(
          diag::Make(diag::DiagCode::kHostIoError, std::move(named.error())));
      return std::nullopt;
    }
    return *std::move(named);
  }
  if (auto found = driver::FindUsualCompiler()) {
    return found;
  }
  ctx.sink->Report(
      diag::Make(
          diag::DiagCode::kHostIoError,
          "no C++ compiler is found, since neither 'clang++' nor 'c++' is on "
          "PATH")
          .WithNote("name one with '--cxx'"));
  return std::nullopt;
}

// What the host compiler checks the code it compiles for, where `backend`
// compiles the design. On the C++ backend it compiles the design and the
// runtime, so the sanitizer `asked` for is its own; the execution backend
// instruments the design's code itself and links the sanitizer's runtime of its
// own release, which the host's would not pair with.
auto HostSanitizer(Backend backend, support::Sanitizer asked)
    -> support::Sanitizer {
  switch (backend) {
    case Backend::kCpp:
      return asked;
    case Backend::kLlvm:
      return support::Sanitizer::kNone;
  }
  std::unreachable();
}

// What the host compiler does for a build whose design `backend` compiles. The
// caller says which backend, since `emit cpp` has no choice of one and `build`
// and `run` take the one the request named or the default. Resolved here
// rather than up front because `dump` must keep working on a machine with no
// C++ compiler installed: a missing compiler is fatal only to the commands that
// would invoke one.
auto ResolveHostBuild(const CommandContext& ctx, Backend backend)
    -> std::optional<driver::HostBuild> {
  auto cxx = ResolveCompiler(ctx);
  if (!cxx) {
    return std::nullopt;
  }
  return driver::HostBuild{
      .cxx = *std::move(cxx),
      .pch = ctx.args->pch,
      .code_gen =
          {.optimization = ctx.args->code_gen.optimization,
           .debug_info = ctx.args->code_gen.debug_info,
           .sanitizer = HostSanitizer(backend, ctx.args->code_gen.sanitizer)},
      .link_time = ctx.args->link_time,
      .compile_width = ctx.args->compile_width};
}

// The front end's own account of the design, upstream of every form Lyra
// derives from it.
//
// One writer lives across the whole run, because state it carries between
// values -- which enum types have already been printed -- has to stay
// consistent. Flushing after each complete top-level value then keeps peak
// memory proportional to the largest single object rather than to the design,
// which is what makes a design of any size dumpable at all.
auto RunDumpAst(frontend::ParseResult& elaborated) -> int {
  slang::JsonWriter writer;
  writer.setPrettyPrint(true);

  slang::ast::Compilation& compilation = *elaborated.compilation;
  slang::ast::ASTSerializer serializer(compilation, writer);
  serializer.setTryConstantFold(false);

  serializer.startObject();
  serializer.writeProperty("design");
  serializer.serialize(compilation.getRoot());
  writer.flushTo(std::cout);

  serializer.writeProperty("definitions");
  serializer.startArray();
  for (const auto* definition : compilation.getDefinitions()) {
    serializer.serialize(*definition);
    writer.flushTo(std::cout);
  }
  serializer.endArray();
  serializer.endObject();

  writer.writeNewLine();
  writer.flushTo(std::cout);
  return 0;
}

// Whether a build at `optimization` reads a parameter its unit's objects agree
// on as its value. The lowest level keeps every body a function of its own
// instance, so an edit to the value one instance is handed recompiles no body
// of its unit.
auto ParameterPropagationAt(driver::OptimizationLevel optimization)
    -> support::ParameterPropagation {
  switch (optimization) {
    case driver::OptimizationLevel::kO0:
      return support::ParameterPropagation::kNone;
    case driver::OptimizationLevel::kO1:
    case driver::OptimizationLevel::kO2:
    case driver::OptimizationLevel::kO3:
      return support::ParameterPropagation::kWhereEveryObjectAgrees;
  }
  std::unreachable();
}

// The design every command below the front end drives from. The elaborated
// AST is handed to its units here, once per run, and every unit reads it until
// the last of them has been lowered.
auto DesignOf(const CommandContext& ctx, frontend::ParseResult& elaborated)
    -> std::optional<compiler::ElaboratedDesign> {
  const profiling::StageScope stage("declare units");
  const status::Phase phase("Elaborating");
  return compiler::DeclareUnits(
      std::move(elaborated.compilation),
      support::LoweringPolicy{
          .assertions = ctx.args->assertions,
          .force_targets = elaborated.force_targets,
          .combinational_updates = ctx.args->combinational_updates,
          .parameters = ParameterPropagationAt(ctx.args->code_gen.optimization),
          .process_hints = ctx.args->process_hints},
      *ctx.sink, elaborated.sources);
}

// This compiler's own executable, started as `program_path`. Every lowering and
// both backends are part of it, so what a build keeps of their work is a
// function of which build of it is running.
auto ThisCompiler(std::string_view program_path) -> std::filesystem::path {
  std::error_code ec;
  auto self = std::filesystem::read_symlink("/proc/self/exe", ec);
  return ec ? std::filesystem::path(program_path) : self;
}

// Writes the design's emitted C++ sources into `dir` and answers with what
// assembling and building the program around them still needs. Every command
// that produces a C++ project does exactly this first, whether the project is
// the one the user asked for or one a build compiles and then drops; a build
// hands over the store it keeps what it renders in, as `store`.
auto WriteCppSources(
    const CommandContext& ctx, frontend::ParseResult& elaborated,
    const std::filesystem::path& dir, std::string_view notices,
    std::optional<driver::RenderingStore> store)
    -> std::optional<driver::EmittedCppSources> {
  auto design = DesignOf(ctx, elaborated);
  if (!design) {
    return std::nullopt;
  }
  const status::Phase phase("Generating C++");
  driver::CppProjectSink sources(
      dir, ctx.args->formatting, ctx.args->code_gen.debug_info, ctx.root_dir,
      [&](const mir::CompilationUnit& unit) -> backend::cpp::BodyBuilder {
        return [&ctx, &unit](const mir::TypeOperationTarget& source) {
          return compiler::BuiltTypeOperationBody(
              unit, source, ctx.args->mir_passes);
        };
      },
      std::move(store), *ctx.sink);
  auto lowered = compiler::LowerToSemantic(
      *design, ctx.args->mir_passes, *ctx.sink, ctx.args->compile_width,
      [&](const compiler::BodyToLower& body,
          const source::PresumedLocs& positions,
          diag::DiagnosticSink& refusals) {
        return sources.Write(body, positions, refusals);
      },
      [&](driver::WrittenUnit unit) { sources.Collect(std::move(unit)); });
  if (!lowered) {
    return std::nullopt;
  }
  {
    const profiling::StageScope stage("emit C++ root");
    auto root = compiler::WorkOnDesignRoot(
        lowered->root_spans, elaborated.sources, *ctx.sink,
        [&](const source::PresumedLocs& positions,
            diag::DiagnosticSink& refusals) {
          return sources.WriteRoot(lowered->root, positions, refusals);
        });
    if (root) {
      sources.Finish(lowered->root, *std::move(root), notices);
    }
  }
  // What the design root refused, or a file that could not be written, leaves
  // a project short of the design, which is no program to build.
  if (ctx.sink->HasErrors()) {
    return std::nullopt;
  }
  return sources.TakeSources();
}

auto RunDumpHir(const CommandContext& ctx, frontend::ParseResult& elaborated)
    -> int {
  auto design = DesignOf(ctx, elaborated);
  if (!design) {
    return 1;
  }
  compiler::LowerToHir(
      *design, *ctx.sink, ctx.args->compile_width,
      [](const hir::Lowering& lowered, const source::PresumedLocs&,
         diag::DiagnosticSink&) -> std::optional<std::string> {
        return hir::DumpHir(lowered);
      },
      [](const std::string& text) { fmt::print("{}", text); });
  return ctx.sink->HasErrors() ? 1 : 0;
}

auto RunDumpMir(const CommandContext& ctx, frontend::ParseResult& elaborated)
    -> int {
  auto design = DesignOf(ctx, elaborated);
  if (!design) {
    return 1;
  }
  auto lowered = compiler::LowerToSemantic(
      *design, ctx.args->mir_passes, *ctx.sink, ctx.args->compile_width,
      [](const compiler::BodyToLower& body, const source::PresumedLocs&,
         diag::DiagnosticSink& sink) -> std::optional<std::string> {
        auto unit = body.Lower(sink);
        if (!unit) {
          return std::nullopt;
        }
        return mir::DumpMir(*unit);
      },
      [](const std::string& text) { fmt::print("{}", text); });
  if (!lowered) {
    return 1;
  }
  fmt::print("{}", mir::DumpMir(lowered->root));
  return 0;
}

auto RunDumpLir(const CommandContext& ctx, frontend::ParseResult& elaborated)
    -> int {
  auto design = DesignOf(ctx, elaborated);
  if (!design) {
    return 1;
  }
  auto lowered = compiler::LowerToExecutable(
      *design, ctx.args->mir_passes,
      backend::llvm_backend::TypeOperationCollectionOf, *ctx.sink,
      ctx.args->compile_width,
      [](const lir::CompilationUnit& unit, const source::PresumedLocs&,
         diag::DiagnosticSink&) -> std::optional<std::string> {
        return lir::DumpLir(unit);
      },
      [](const std::string& text) { fmt::print("{}", text); });
  if (!lowered) {
    return 1;
  }
  fmt::print("{}", lir::DumpLir(lowered->root));
  return 0;
}

auto RunDumpLlvm(const CommandContext& ctx, frontend::ParseResult& elaborated)
    -> int {
  const auto text =
      [&](const lir::CompilationUnit& unit,
          diag::DiagnosticSink& sink) -> std::optional<std::string> {
    const base::WorkStage stage("llvm");
    auto emitted = backend::llvm_backend::EmitModule(
        unit, std::nullopt,
        program::LlvmLevelOf(ctx.args->code_gen.optimization),
        ctx.args->code_gen.sanitizer, sink);
    if (!emitted) {
      return std::nullopt;
    }
    return emitted->Print();
  };
  const auto print = [](const std::string& module) {
    fmt::print("{}", module);
  };
  // The entry is the one a build of the program makes, which hands the runtime
  // the program's notices.
  auto runtime = ResolveRuntime(ctx);
  if (!runtime) {
    return 1;
  }
  auto notices = ProgramNoticesOf(ctx, *runtime);
  if (!notices) {
    return 1;
  }
  auto design = DesignOf(ctx, elaborated);
  if (!design) {
    return 1;
  }
  auto lowered = compiler::LowerToExecutable(
      *design, ctx.args->mir_passes,
      backend::llvm_backend::TypeOperationCollectionOf, *ctx.sink,
      ctx.args->compile_width,
      [&text](
          const lir::CompilationUnit& unit, const source::PresumedLocs&,
          diag::DiagnosticSink& sink) { return text(unit, sink); },
      print);
  if (!lowered) {
    return 1;
  }
  auto root = compiler::WorkOnDesignRoot(
      lowered->root_spans, elaborated.sources, *ctx.sink,
      [&](const source::PresumedLocs&, diag::DiagnosticSink& refusals) {
        return text(lowered->root, refusals);
      });
  if (!root) {
    return 1;
  }
  print(*root);
  fmt::print(
      "{}",
      backend::llvm_backend::EmitProgramEntry(lowered->root, *notices).Print());
  return 0;
}

// Writes the portable project `emit cpp` produces. The compiler is baked into
// the project's own build recipe, which is why a command that never builds
// anything still has to name one.
auto RunEmitCpp(const CommandContext& ctx, frontend::ParseResult& elaborated)
    -> int {
  auto host = ResolveHostBuild(ctx, Backend::kCpp);
  if (!host) {
    return 1;
  }
  auto runtime = ResolveRuntime(ctx);
  if (!runtime) {
    return 1;
  }
  auto notices = ProgramNoticesOf(ctx, *runtime);
  if (!notices) {
    return 1;
  }
  const std::filesystem::path& dir = *ctx.args->out;
  auto sources = WriteCppSources(ctx, elaborated, dir, *notices, std::nullopt);
  if (!sources) {
    return 1;
  }
  if (auto assembled =
          [&] {
            const profiling::StageScope stage("assemble project");
            const status::Phase phase("Copying runtime");
            return driver::AssembleProject(
                *runtime, *sources, dir, *host, ctx.dpi_inputs, *notices);
          }();
      !assembled) {
    ctx.sink->Report(std::move(assembled.error()));
    return 1;
  }
  fmt::print("emitted: {}\n", dir.string());
  return 0;
}

// The design's DPI-C link inputs as the program's link takes them: each source
// compiled beside the ABI header it compiles against into `dir`, and the rest
// as handed over. A design declaring no foreign input writes the header and
// compiles nothing.
auto BuildDpiLink(
    const CommandContext& ctx, std::span<const dpi::AbiFragment> fragments,
    const driver::RuntimeLocation& runtime, const driver::HostBuild& host,
    const std::filesystem::path& dir)
    -> std::optional<std::vector<driver::DpiLinked>> {
  const profiling::StageScope stage("foreign sources");
  if (auto surface = driver::WriteDpiSurface(runtime, fragments, dir);
      !surface) {
    ctx.sink->Report(std::move(surface.error()));
    return std::nullopt;
  }
  auto built = driver::CompileDpiLink(
      ctx.dpi_inputs, host.cxx, host.code_gen, host.compile_width, ctx.root_dir,
      dir, dir / driver::kObjectDir / driver::kDpiInputDir);
  if (!built) {
    ctx.sink->Report(std::move(built.error()));
    return std::nullopt;
  }
  return *std::move(built);
}

// What the program's foreign code puts into the action that links it: the
// bytes of every file the link reads, and where each shared library lies,
// since the program loads it from there when it runs. Where anything else lies
// is no input, so an object compiled in a directory of this invocation's own
// leaves the program kept.
void AddForeignInputs(
    driver::Action& action, std::span<const driver::DpiLinked> foreign) {
  for (const driver::DpiLinked& file : foreign) {
    std::visit(
        Overloaded{
            [&](const driver::DpiCompiledCode& code) {
              action.InputFile("foreign object", code.path);
            },
            [&](const driver::DpiSharedLibrary& library) {
              action.InputFile("foreign shared library", library.path);
              action.Input("loaded from", library.path.string());
            }},
        file);
  }
}

// Every file the link reads of the program's foreign code.
auto ForeignFiles(std::span<const driver::DpiLinked> foreign)
    -> std::vector<std::filesystem::path> {
  std::vector<std::filesystem::path> files;
  files.reserve(foreign.size());
  for (const driver::DpiLinked& file : foreign) {
    files.push_back(
        std::visit([](const auto& kind) { return kind.path; }, file));
  }
  return files;
}

// How a design's program is made from its objects: the link, an action reading
// the bytes of the objects it links, the runtime they link against, the driver
// that links them, and the foreign code beside them -- so an object that
// comes out the same however it was reached leaves the program kept -- and the
// link itself. How many units were built at once changes none of the objects,
// so it is in no action.
struct ProgramRecipe {
  driver::Action action;
  std::move_only_function<std::expected<void, driver::LinkFailure>(
      const std::filesystem::path&)>
      build;
};

auto LinkRecipe(
    std::span<const driver::ActionResult> objects,
    std::span<const driver::DpiLinked> foreign,
    const driver::LinkedRuntime& runtime, const driver::HostBuild& host)
    -> ProgramRecipe {
  driver::Action action("link");
  std::vector<std::string> linked;
  for (const driver::ActionResult& object : objects) {
    action.InputDigest("object", object.digest);
    linked.push_back(object.path.string());
  }
  for (const std::filesystem::path& file : runtime.files) {
    action.InputFile("runtime", file);
  }
  for (const std::string& flag : runtime.flags) {
    action.Input("runtime flag", flag);
  }
  action.InputHostTool("linker", host.cxx);
  AddForeignInputs(action, foreign);
  std::ranges::move(
      driver::DpiLinkArguments(foreign), std::back_inserter(linked));
  for (const std::filesystem::path& file : runtime.files) {
    linked.push_back(file.string());
  }
  return ProgramRecipe{
      .action = std::move(action),
      .build = [linked = std::move(linked), flags = runtime.flags,
                cxx = host.cxx](const std::filesystem::path& program) {
        const profiling::StageScope stage("link");
        return driver::LinkProgram(linked, flags, program, cxx);
      }};
}

// What a C++ backend program links of the runtime: the prebuilt library, or,
// where its compiler checks it for a sanitizer, the runtime compiled from its
// sources by that compiler, which links its own sanitizer's runtime.
auto CppRuntime(
    const driver::RuntimeLocation& runtime, const driver::HostBuild& host,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> diag::Result<driver::LinkedRuntime> {
  switch (host.code_gen.sanitizer) {
    case support::Sanitizer::kNone:
      return driver::LinkedRuntime{.files = {runtime.lib}, .flags = {}};
    case support::Sanitizer::kAddress:
      break;
  }
  auto objects = driver::CompileRuntimeSources(
      runtime, host, std::nullopt, actions, scratch);
  if (!objects) {
    return std::unexpected(std::move(objects.error()));
  }
  driver::LinkedRuntime linked{
      .files = {},
      .flags = driver::SanitizerLinkFlags(host.code_gen.sanitizer)};
  for (const driver::ActionResult& object : *objects) {
    linked.files.push_back(object.path);
  }
  return linked;
}

// The way the host compiler optimizes the C++ backend's program whole at the
// link, where the build asks for that and the compiler accepts a way; nothing
// where the program is built the plain way. The design's compile and its link
// both ask, and the probe is an action, so it runs once per compiler.
auto HostLinkTimeForm(
    const driver::HostBuild& host, driver::ActionCache& actions)
    -> std::optional<driver::LinkTimeForm> {
  switch (host.link_time) {
    case driver::LinkTimeOptimization::kNone:
      return std::nullopt;
    case driver::LinkTimeOptimization::kThin:
      return driver::AcceptedLinkTimeForm(host, actions);
  }
  std::unreachable();
}

// The C++ backend's program built the plain way: the design's objects linked
// with the runtime the build checks for.
auto PlainCppRecipe(
    std::span<const driver::ActionResult> objects,
    std::span<const driver::DpiLinked> foreign,
    const driver::RuntimeLocation& runtime, const driver::HostBuild& host,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> diag::Result<ProgramRecipe> {
  auto linked = CppRuntime(runtime, host, scratch, actions);
  if (!linked) {
    return std::unexpected(std::move(linked.error()));
  }
  return LinkRecipe(objects, foreign, *linked, host);
}

// The C++ backend's program optimized whole by its host compiler at the link,
// under `form`, which a probe has accepted: the design's objects, compiled for
// that, linked so with the runtime's own sources compiled the same way.
auto LinkTimeOptimizedCppRecipe(
    const driver::LinkTimeForm& form,
    std::span<const driver::ActionResult> design,
    std::span<const driver::DpiLinked> foreign,
    const driver::RuntimeLocation& runtime, const driver::HostBuild& host,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> diag::Result<ProgramRecipe> {
  auto runtime_objects = [&] {
    const profiling::StageScope stage("host compile");
    return driver::CompileRuntimeSources(
        runtime, host, form.compile, actions, scratch);
  }();
  if (!runtime_objects) {
    return std::unexpected(std::move(runtime_objects.error()));
  }
  driver::Action action("link, optimizing the whole program");
  std::vector<std::string> linked;
  for (const driver::ActionResult& object : design) {
    action.InputDigest("object", object.digest);
    linked.push_back(object.path.string());
  }
  for (const driver::ActionResult& object : *runtime_objects) {
    action.InputDigest("runtime object", object.digest);
    linked.push_back(object.path.string());
  }
  action.InputHostTool("linker", host.cxx);
  action.Input("flag", form.compile);
  action.Input("level", driver::OptimizationFlag(host.code_gen.optimization));
  AddForeignInputs(action, foreign);
  std::ranges::move(
      driver::DpiLinkArguments(foreign), std::back_inserter(linked));
  std::vector<std::string> link_time = driver::LinkFlagsFor(
      form, host.code_gen.optimization, host.compile_width,
      form.cache ? actions.LinkTimeCacheDir(form.cache->layout) : std::nullopt);
  for (std::string& flag :
       driver::SanitizerLinkFlags(host.code_gen.sanitizer)) {
    action.Input("runtime flag", flag);
    link_time.push_back(std::move(flag));
  }
  return ProgramRecipe{
      .action = std::move(action),
      .build = [linked = std::move(linked), link_time = std::move(link_time),
                cxx = host.cxx](const std::filesystem::path& program) {
        const profiling::StageScope stage("link");
        return driver::LinkProgram(linked, link_time, program, cxx);
      }};
}

// The C++ backend's objects of the design: each emitted file compiled by an
// action reading what the host compiler reads of the project, for the link
// that optimizes the program whole where the host compiler accepts a way to.
auto CppProgramObjects(
    const CommandContext& ctx, frontend::ParseResult& elaborated,
    const driver::HostBuild& host, const driver::RuntimeLocation& runtime,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> std::optional<program::ProgramObjects> {
  auto notices = ProgramNoticesOf(ctx, runtime);
  if (!notices) {
    return std::nullopt;
  }
  const std::filesystem::path project = scratch / "project";
  auto sources = WriteCppSources(
      ctx, elaborated, project, *notices,
      driver::RenderingStore{
          .actions = &actions,
          .code_generator = ThisCompiler(ctx.program_path)});
  if (!sources) {
    return std::nullopt;
  }
  const std::optional<driver::LinkTimeForm> form =
      HostLinkTimeForm(host, actions);
  auto objects = [&] {
    const profiling::StageScope stage("host compile");
    return driver::CompileTranslationUnits(
        project, sources->translation_units, runtime, host,
        form.transform([](const driver::LinkTimeForm& accepted) {
          return accepted.compile;
        }),
        actions);
  }();
  if (!objects) {
    ctx.sink->Report(std::move(objects.error()));
    return std::nullopt;
  }
  return program::ProgramObjects{
      .objects = *std::move(objects),
      .dpi_fragments = std::move(sources->dpi_fragments)};
}

// The C++ backend's program linked from the design's objects -- with the
// prebuilt runtime, or the runtime compiled beside it where the build checks
// the program for a sanitizer, or where the build optimizes at the link,
// optimized whole with the runtime compiled beside it where the host compiler
// accepts a way to.
auto CppProgramRecipe(
    const CommandContext& ctx, const program::ProgramObjects& design,
    const driver::HostBuild& host, const driver::RuntimeLocation& runtime,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> std::optional<ProgramRecipe> {
  auto foreign =
      BuildDpiLink(ctx, design.dpi_fragments, runtime, host, scratch);
  if (!foreign) {
    return std::nullopt;
  }
  auto recipe = [&]() -> diag::Result<ProgramRecipe> {
    if (const auto form = HostLinkTimeForm(host, actions)) {
      return LinkTimeOptimizedCppRecipe(
          *form, design.objects, *foreign, runtime, host, scratch, actions);
    }
    return PlainCppRecipe(
        design.objects, *foreign, runtime, host, scratch, actions);
  }();
  if (!recipe) {
    ctx.sink->Report(std::move(recipe.error()));
    return std::nullopt;
  }
  return *std::move(recipe);
}

// The objects links that optimize a whole program keep, each the output of an
// action of its own, so they are checked, trimmed and replaced as every output
// of a build is. The key states what a compile reads but not which build of
// `compiler` performs it, so the action names that beside it.
auto LinkTimeObjects(
    driver::ActionCache& actions, const std::filesystem::path& compiler)
    -> backend::llvm_backend::ObjectCache {
  const auto action_of = [compiler](std::string_view key) {
    driver::Action action("optimize a module at the link");
    action.InputExecutable("code generator", compiler);
    action.Input("key", key);
    return action;
  };
  return {
      .find = [&actions, action_of](std::string_view key)
          -> std::optional<std::filesystem::path> {
        std::optional<driver::ActionResult> found =
            actions.Find(action_of(key));
        if (!found) {
          return std::nullopt;
        }
        return std::move(found->path);
      },
      .keep = [&actions, action_of](
                  std::string_view key, const std::filesystem::path& made)
          -> diag::Result<std::filesystem::path> {
        auto kept = actions.Execute(
            action_of(key),
            [&](const std::filesystem::path& output) -> diag::Result<void> {
              std::error_code ec;
              std::filesystem::rename(made, output, ec);
              if (ec) {
                return diag::Fail(
                    diag::DiagCode::kHostIoError, "cannot write '{}' ({})",
                    output.string(), ec.message());
              }
              return {};
            });
        if (!kept) {
          return std::unexpected(std::move(kept.error()));
        }
        return std::move(kept->path);
      }};
}

// The execution backend's program where the build optimizes at the link: the
// design's modules and the runtime's bitcode optimized as one program at the
// build's level, then linked by the host with the foreign code and whatever
// of the runtime carries no bitcode. The optimization is this compiler's own
// code generation, so the compiler is an input of the action as the host
// linker is.
auto LinkTimeOptimizedLlvmRecipe(
    const CommandContext& ctx, std::span<const driver::ActionResult> modules,
    std::span<const driver::DpiLinked> foreign,
    const driver::RuntimeLocation& runtime, const driver::HostBuild& host,
    driver::ActionCache& actions) -> ProgramRecipe {
  driver::Action action("link, optimizing the whole program");
  std::vector<std::filesystem::path> module_paths;
  module_paths.reserve(modules.size());
  for (const driver::ActionResult& module : modules) {
    action.InputDigest("module", module.digest);
    module_paths.push_back(module.path);
  }
  driver::LinkedRuntime linked_runtime =
      driver::ExecutionBackendRuntime(runtime, ctx.args->code_gen.sanitizer);
  const std::filesystem::path& runtime_lib =
      driver::ExecutionBackendLibrary(runtime, ctx.args->code_gen.sanitizer);
  for (const std::filesystem::path& file : linked_runtime.files) {
    action.InputFile("runtime", file);
  }
  for (const std::string& flag : linked_runtime.flags) {
    action.Input("runtime flag", flag);
  }
  action.InputHostTool("linker", host.cxx);
  const std::filesystem::path compiler = ThisCompiler(ctx.program_path);
  action.InputExecutable("code generator", compiler);
  action.Input("level", driver::OptimizationFlag(host.code_gen.optimization));
  AddForeignInputs(action, foreign);
  std::vector<std::filesystem::path> foreign_files = ForeignFiles(foreign);
  std::vector<std::string> foreign_arguments =
      driver::DpiLinkArguments(foreign);
  return ProgramRecipe{
      .action = std::move(action),
      .build = [module_paths = std::move(module_paths),
                foreign_files = std::move(foreign_files),
                foreign_arguments = std::move(foreign_arguments), runtime_lib,
                linked_runtime = std::move(linked_runtime), cxx = host.cxx,
                level = program::LlvmLevelOf(host.code_gen.optimization),
                width = host.compile_width,
                cache = LinkTimeObjects(actions, compiler)](
                   const std::filesystem::path& program)
          -> std::expected<void, driver::LinkFailure> {
        std::filesystem::path dir = program;
        dir += ".objects";
        auto optimized = [&] {
          const profiling::StageScope stage("link-time optimization");
          return backend::llvm_backend::OptimizeAtLink(
              {.modules = module_paths,
               .runtime_library = runtime_lib,
               .machine_code = foreign_files},
              level, dir, width, cache);
        }();
        if (!optimized) {
          return std::unexpected<driver::LinkFailure>(
              std::move(optimized.error()));
        }
        std::vector<std::string> linked;
        for (const std::filesystem::path& object : *optimized) {
          linked.push_back(object.string());
        }
        linked.insert(
            linked.end(), foreign_arguments.begin(), foreign_arguments.end());
        for (const std::filesystem::path& file : linked_runtime.files) {
          linked.push_back(file.string());
        }
        const profiling::StageScope stage("link");
        return driver::LinkProgram(linked, linked_runtime.flags, program, cxx);
      }};
}

// The LLVM backend's objects of the design. Each body is taken all the way to
// its object as it is reached -- what an earlier build kept of that work taken
// in place of lowering it -- so no body waits on another's, and every form a
// body passed through is released as it goes.
auto LlvmProgramObjects(
    const CommandContext& ctx, frontend::ParseResult& elaborated,
    const driver::HostBuild& host, const driver::RuntimeLocation& runtime,
    driver::ActionCache& actions) -> std::optional<program::ProgramObjects> {
  auto notices = ProgramNoticesOf(ctx, runtime);
  if (!notices) {
    return std::nullopt;
  }
  auto design = DesignOf(ctx, elaborated);
  if (!design) {
    return std::nullopt;
  }
  const program::ObjectBuild objects{
      .code_gen = ctx.args->code_gen,
      .link_time = ctx.args->link_time,
      .code_generator = ThisCompiler(ctx.program_path),
      .passes = ctx.args->mir_passes,
      .compilation_directory = ctx.root_dir};
  program::ProgramSink sink;
  const status::Phase phase("Compiling");
  auto lowered = compiler::LowerToSemantic(
      *design, ctx.args->mir_passes, *ctx.sink, host.compile_width,
      [&objects, &actions](
          const compiler::BodyToLower& body,
          const source::PresumedLocs& positions,
          diag::DiagnosticSink& refusals) {
        return program::BuildUnit(body, positions, objects, actions, refusals);
      },
      [&sink](program::BuiltUnit unit) { sink.Collect(std::move(unit)); });
  if (!lowered) {
    return std::nullopt;
  }
  auto built = [&] {
    const profiling::StageScope stage("generate root object");
    return compiler::WorkOnDesignRoot(
        lowered->root_spans, elaborated.sources, *ctx.sink,
        [&](const source::PresumedLocs& positions,
            diag::DiagnosticSink& refusals) {
          return std::move(sink).Finish(
              lowered->root, positions, *notices, objects, actions, refusals);
        });
  }();
  return built;
}

// The LLVM backend's program linked from the design's objects, by the host
// alone or optimized whole with the runtime's bitcode first.
auto LlvmProgramRecipe(
    const CommandContext& ctx, const program::ProgramObjects& design,
    const driver::HostBuild& host, const driver::RuntimeLocation& runtime,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> std::optional<ProgramRecipe> {
  auto foreign =
      BuildDpiLink(ctx, design.dpi_fragments, runtime, host, scratch);
  if (!foreign) {
    return std::nullopt;
  }
  switch (host.link_time) {
    case driver::LinkTimeOptimization::kNone:
      return LinkRecipe(
          design.objects, *foreign,
          driver::ExecutionBackendRuntime(
              runtime, ctx.args->code_gen.sanitizer),
          host);
    case driver::LinkTimeOptimization::kThin:
      return LinkTimeOptimizedLlvmRecipe(
          ctx, design.objects, *foreign, runtime, host, actions);
  }
  std::unreachable();
}

// The design's objects, as `backend` compiles them.
auto ProgramObjectsFor(
    const CommandContext& ctx, frontend::ParseResult& elaborated,
    Backend backend, const driver::HostBuild& host,
    const driver::RuntimeLocation& runtime,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> std::optional<program::ProgramObjects> {
  switch (backend) {
    case Backend::kCpp:
      return CppProgramObjects(
          ctx, elaborated, host, runtime, scratch, actions);
    case Backend::kLlvm:
      return LlvmProgramObjects(ctx, elaborated, host, runtime, actions);
  }
  std::unreachable();
}

// How `backend` links its program from the design's objects.
auto RecipeFor(
    const CommandContext& ctx, Backend backend,
    const program::ProgramObjects& design, const driver::HostBuild& host,
    const driver::RuntimeLocation& runtime,
    const std::filesystem::path& scratch, driver::ActionCache& actions)
    -> std::optional<ProgramRecipe> {
  switch (backend) {
    case Backend::kCpp:
      return CppProgramRecipe(ctx, design, host, runtime, scratch, actions);
    case Backend::kLlvm:
      return LlvmProgramRecipe(ctx, design, host, runtime, scratch, actions);
  }
  std::unreachable();
}

// The C names of the DPI-C imports the package `uvm_pkg` declares, where the
// design has that package. The UVM Lyra ships carries C code defining each.
auto UvmForeignNames(const slang::ast::Compilation& compilation)
    -> std::vector<std::string> {
  std::vector<std::string> names;
  const slang::ast::PackageSymbol* uvm = compilation.getPackage("uvm_pkg");
  if (uvm == nullptr) {
    return names;
  }
  for (const auto& subroutine :
       uvm->membersOfType<slang::ast::SubroutineSymbol>()) {
    if (subroutine.flags.has(slang::ast::MethodFlags::DPIImport)) {
      names.emplace_back(subroutine.getDPICIdentifier());
    }
  }
  return names;
}

// The versions the shared libraries a program links need and the link cannot
// give them, at least one, as the user reads them: a sentence for each library,
// in the order given, which holds one library's together.
auto MissingVersionsReport(std::span<const driver::MissingVersion> missing)
    -> diag::Diagnostic {
  std::optional<diag::Diagnostic> report;
  for (const auto& needed :
       std::views::chunk_by(missing, [](const auto& a, const auto& b) {
         return a.library == b.library;
       })) {
    std::vector<std::string> versions;
    for (const driver::MissingVersion& each : needed) {
      versions.push_back(each.version);
    }
    const std::string& library = needed.front().library;
    const std::string_view noun = versions.size() == 1 ? "version" : "versions";
    const std::string listed = QuotedList(versions, "and");
    if (report) {
      report = std::move(*report).WithNote(
          "the shared library '{}' needs {} {} too", library, noun, listed);
    } else {
      report = diag::Make(
          diag::DiagCode::kHostBuildFailed,
          "the shared library '{}' needs {} {}, which no library the program "
          "is linked with has",
          library, noun, listed);
    }
  }
  if (!report) {
    throw InternalError("a report of missing versions has none to name");
  }
  return std::move(*report).WithNote(
      "name with '--cxx' a compiler whose libraries have it, or build the "
      "shared library against this compiler's");
}

// A link that made no program, as the user reads it. A shared library built
// against a newer library than the link has is told of first, since no foreign
// code given would mend it. A name nothing defines is most often the C name of
// a DPI-C import whose foreign code the build was not given, though foreign
// code may name one of its own; and a design reading the UVM package from its
// own sources is told of the UVM Lyra ships where the name is one of that
// package's.
auto LinkReport(
    driver::LinkFailure failure, std::span<const std::string> uvm_names)
    -> diag::Diagnostic {
  return std::visit(
      Overloaded{
          [&](driver::UndefinedNames& undefined) -> diag::Diagnostic {
            const std::string names = QuotedList(undefined.names, "or");
            diag::Diagnostic report =
                undefined.missing_versions.empty()
                    ? diag::Make(
                          diag::DiagCode::kHostBuildFailed,
                          "nothing the program is linked with defines {}",
                          names)
                    : MissingVersionsReport(undefined.missing_versions);
            if (!undefined.names.empty()) {
              if (!undefined.missing_versions.empty()) {
                report = std::move(report).WithNote(
                    "nothing the program is linked with defines {}", names);
              }
              report = std::move(report).WithNote(
                  "where a name is the C name of a DPI-C import, give its C "
                  "code with '--dpi-link', or under 'dpi' in 'lyra.toml'");
            }
            const bool uvm_left_undefined =
                std::ranges::any_of(undefined.names, [&](const auto& name) {
                  return std::ranges::find(uvm_names, name) != uvm_names.end();
                });
            if (uvm_left_undefined) {
              report = std::move(report).WithNote(
                  "take the UVM Lyra ships, which carries this C code, by "
                  "naming 'uvm' and its release under '[dependencies]' in "
                  "'lyra.toml'");
            }
            if (undefined.rest.empty()) {
              return report;
            }
            return std::move(report).WithNote("{}", undefined.rest);
          },
          [](diag::Diagnostic& other) -> diag::Diagnostic {
            return std::move(other);
          }},
      failure);
}

// The names of the design's tops. The compilation is not const because the
// front end elaborates its root the first time it is asked for.
auto TopNames(slang::ast::Compilation& compilation)
    -> std::vector<std::string> {
  std::vector<std::string> names;
  for (const slang::ast::InstanceSymbol* top :
       compilation.getRoot().topInstances) {
    names.emplace_back(top->name);
  }
  return names;
}

// What a build of the program keeps of the part of its work that reading the
// design decides: the design's objects, what the link reads of the design,
// and what reading it showed, as it showed it. A later build whose every input
// answers as it did takes this in place of reading the design, as BuildXL
// takes a pip's outputs by what the pip read.
struct DesignRead {
  program::ProgramObjects design;
  // Which name the program takes where it is given none.
  std::vector<std::string> tops;
  // What a link that made no program tells of the UVM Lyra ships.
  std::vector<std::string> uvm_names;
  frontend::ShownMessages shown;
};

// The design's program ready to be linked: what reading the design made of it,
// and what its link reads besides.
struct ProgramToLink {
  const DesignRead* read;
  const driver::HostBuild* host;
  const driver::RuntimeLocation* runtime;
  driver::ActionCache* actions;
  std::filesystem::path scratch;
};

// The action linking a design's program, and the step that performs it, whose
// failure is told as the user reads it.
struct LinkAction {
  driver::Action action;
  driver::ActionStep step;
};

auto LinkActionOf(const CommandContext& ctx, const ProgramToLink& program)
    -> std::optional<LinkAction> {
  const DesignRead& read = *program.read;
  auto recipe = RecipeFor(
      ctx, ctx.args->backend, read.design, *program.host, *program.runtime,
      program.scratch, *program.actions);
  if (!recipe) {
    return std::nullopt;
  }
  return LinkAction{
      .action = std::move(recipe->action),
      .step = [&read, link = std::move(recipe->build)](
                  const std::filesystem::path& linked) mutable
          -> diag::Result<void> {
        return link(linked).transform_error([&](driver::LinkFailure failure) {
          return LinkReport(std::move(failure), read.uvm_names);
        });
      }};
}

// Where `build` writes the program when it was not told: the working
// directory, under the name the declaration read gives its library, or the
// design's top, of `tops`, where no name was given and it has one. Several
// tops and no name leave nothing to take, so the program has to be given one.
auto DefaultProgramPath(
    const CommandContext& ctx, std::span<const std::string> tops)
    -> std::optional<std::filesystem::path> {
  if (ctx.args->library_name) {
    return std::filesystem::path(*ctx.args->library_name);
  }
  if (tops.size() == 1) {
    return std::filesystem::path(tops.front());
  }
  ctx.sink->Report(
      diag::Make(
          diag::DiagCode::kHostInvalidCliArgs,
          "this design has {} tops and no library name, so the program has "
          "no name to take",
          tops.size())
          .WithNote("name the program with '-o'"));
  return std::nullopt;
}

// Links the design's program into the place claimed for it. The program is the
// user's once it is placed, so the store keeps no copy, which would push out
// objects that take longer to make again.
auto RunBuild(
    const CommandContext& ctx, const ProgramToLink& program,
    driver::ClaimedFile place) -> int {
  auto link = LinkActionOf(ctx, program);
  if (!link) {
    return 1;
  }
  const std::filesystem::path linked = program.scratch / "program";
  auto copied = link->step(linked).and_then(
      [&] { return driver::CopyOut(linked, place.WorkingPath()); });
  if (!copied) {
    ctx.sink->Report(std::move(copied.error()));
    return 1;
  }
  if (auto placed = place.Finish(); !placed) {
    ctx.sink->Report(std::move(placed.error()));
    return 1;
  }
  fmt::print("built: {}\n", place.Destination().string());
  return 0;
}

// What the program a run starts is told beside this process's environment. A
// program checked for the address sanitizer names the functions in its report
// only through a symbolizer its runtime starts, which it looks for where the
// environment says, so it is told the one shipped with its runtime, as a test
// runner tells the programs it starts. One the person running Lyra named
// stands, by that variable or among the sanitizer's options, which the runtime
// reads over it.
auto ProgramEnvironment(
    const CommandContext& ctx, const driver::RuntimeLocation& runtime)
    -> std::vector<driver::EnvironmentVariable> {
  constexpr const char* kSymbolizerVariable = "ASAN_SYMBOLIZER_PATH";
  switch (ctx.args->code_gen.sanitizer) {
    case support::Sanitizer::kNone:
      return {};
    case support::Sanitizer::kAddress:
      break;
  }
  if (std::getenv(kSymbolizerVariable) != nullptr) {
    return {};
  }
  return {driver::EnvironmentVariable{
      .name = kSymbolizerVariable,
      .value = runtime.address_sanitizer.symbolizer.string()}};
}

// The lock of a declared design: where it lies, which the build writes, and the
// port of each supported library it records, which the build takes.
struct ProjectLock {
  std::filesystem::path path;
  LockFile ports;
};

// The request resolved against the design's declaration: everything that is
// known before the design is read.
struct Request {
  ParsedArgs args;
  std::vector<driver::DpiLinkInput> dpi_inputs;
  std::filesystem::path root_dir;
  // Absent for a design the command line names, which takes no port.
  std::optional<ProjectLock> lock;
  // What the front end is to warn of in the declarations as it reads the
  // design.
  slang::Diagnostics declaration_warnings;
};

// The directory what the build makes names its sources from: the one holding
// the manifest that declares the design, or, for a design the command line
// names, the one the command was given in, where the paths it names start. It
// is Cargo's workspace root, for Cargo's reason: what a build makes does not
// depend on where in the project the command runs, nor on where the project
// lies.
auto RootDir(const Declarations* declared) -> std::filesystem::path {
  if (declared != nullptr) {
    return declared->root.path.parent_path();
  }
  std::error_code ec;
  const std::filesystem::path here = std::filesystem::current_path(ec);
  const std::filesystem::path lies_at = observed::Resolve(here, ec);
  return ec ? here : lies_at;
}

// Has the front end name every source under `root_dir` by its path from it,
// and every other source by its absolute path, wherever `__FILE__` names one
// (LRM 22.13), and with it every report a running design makes (LRM 20.10).
// What the front end shows a person reading a message is not changed. A name
// no mapping matches would be the one a message shows, which is from the
// working directory, so the filesystem root maps to itself.
void SetMacroPrefixMap(
    const std::filesystem::path& root_dir, slang::SourceManager& sources) {
  sources.addMacroPrefixMapping(root_dir, "");
  sources.addMacroPrefixMapping(
      root_dir.root_path(), root_dir.root_path().string());
}

// Finds the design the command line and its declaration describe and resolves
// the request against it, reporting whatever stops that. Nothing of the design
// is read yet, so what a command can refuse from the request alone it refuses
// after this and before the front end runs.
auto ResolveRequest(const Invocation& invocation) -> std::optional<Request> {
  frontend::Reporter& report = *invocation.report;
  slang::driver::Driver& driver = *invocation.driver;

  // The front end's driver writes that file as it closes its own account,
  // which is Lyra's to close, so none would ever be written.
  if (driver.options.diagJson) {
    report(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "'--diag-json' is not yet supported"));
    return std::nullopt;
  }

  // Where each place the declarations name lies, for whatever refuses one.
  source::SpanTableBuilder numbering;
  auto declaration_or = ResolveDesignDeclaration(
      *invocation.options, driver, invocation.program_path, NamedLibraries{},
      numbering);
  if (!declaration_or) {
    report(numbering.Table(), std::move(declaration_or.error()));
    return std::nullopt;
  }
  // The declaration is flattened once into the two things the rest of the run
  // reads: what was declared, to apply and re-read, and an absent search kept
  // for the no-input-files note below. That note is the only place absence
  // still speaks -- a named source means there are files, so no search reaches
  // that branch.
  const Declarations* declared = nullptr;
  std::optional<ManifestAbsent> absent;
  std::visit(
      Overloaded{
          [&](const Declarations& d) { declared = &d; },
          [&](const ManifestAbsent& a) { absent = a; }, [&](NoSearchNeeded) {}},
      *declaration_or);
  slang::Diagnostics declaration_warnings;
  if (declared != nullptr) {
    auto applied = ApplyDeclarations(*declared, driver, numbering);
    if (!applied) {
      report(numbering.Table(), std::move(applied.error()));
      return std::nullopt;
    }
    declaration_warnings = *std::move(applied);
  }
  const std::filesystem::path root_dir = RootDir(declared);
  SetMacroPrefixMap(root_dir, driver.sourceManager);

  auto parsed = ResolveCliOptions(
      *invocation.options, declared,
      driver.options.defaultLibName.value_or(std::string{}), invocation.command,
      invocation.simulation_args);
  if (!parsed) {
    report(parsed.error());
    return std::nullopt;
  }

  if (!driver.sourceLoader.hasFiles()) {
    auto diagnostic =
        diag::Make(diag::DiagCode::kHostNoInputFiles, "no input files");
    if (absent) {
      diagnostic = std::move(diagnostic)
                       .WithNote(
                           "searched for 'lyra.toml' from '{}' up to '{}'",
                           absent->started.string(), absent->stopped.string());
    }
    // A declaration was in effect and still named nothing, which reads as no
    // declaration at all unless the message says which one applied -- and the
    // one that applied may be several directories above the caller.
    if (declared != nullptr) {
      diagnostic = std::move(diagnostic)
                       .WithNote(
                           "'{}' declares no source files",
                           declared->root.path.string());
    }
    report(std::move(diagnostic));
    return std::nullopt;
  }

  // Classified before compiling anything, so a mistyped path is reported
  // against the command line rather than after a full front end and lowering
  // pass.
  auto dpi_inputs = driver::ValidateDpiLinkInputs(parsed->dpi_link_inputs);
  if (!dpi_inputs) {
    report(std::move(dpi_inputs.error()));
    return std::nullopt;
  }
  statistics::RecordWidth(parsed->compile_width);
  std::optional<ProjectLock> lock;
  if (declared != nullptr) {
    lock = ProjectLock{.path = declared->lock_path, .ports = declared->lock};
  }
  return Request{
      .args = *std::move(parsed),
      .dpi_inputs = *std::move(dpi_inputs),
      .root_dir = root_dir,
      .lock = std::move(lock),
      .declaration_warnings = std::move(declaration_warnings)};
}

// Whether the file at `path` is foreign code handed over for the link, by
// whatever name each is reached.
auto IsForeignInput(const Request& request, const std::filesystem::path& path)
    -> bool {
  return std::ranges::any_of(
      request.dpi_inputs, [&](const driver::DpiLinkInput& input) {
        std::error_code ec;
        return std::filesystem::equivalent(
            driver::DpiInputPath(input), path, ec);
      });
}

// What a file a run writes holds.
enum class OutputKind : std::uint8_t { kProgram, kJson };

auto HoldsProgram(std::string_view start) -> bool {
  const llvm::file_magic magic = llvm::identify_magic(start);
  return magic == llvm::file_magic::elf_executable ||
         magic == llvm::file_magic::elf_shared_object;
}

// Claims `path` for an output of `kind`, which `writer` names in a message. A
// file already there is replaced only where it holds the same kind of thing,
// as an earlier run's output does, or nothing. One that holds anything else is
// most often a source an option took by mistake, and what this run reads
// cannot tell: the source is then missing from what the run was given.
auto ClaimOutput(
    std::string_view writer, const std::filesystem::path& path, OutputKind kind)
    -> diag::Result<driver::ClaimedFile> {
  std::error_code ec;
  if (!std::filesystem::is_regular_file(path, ec)) {
    return driver::ClaimedFile::Claim(path);
  }
  std::ifstream held(path);
  const bool readable = held.is_open();
  held >> std::ws;
  // As much as tells one kind of file from another.
  std::array<char, 64> bytes{};
  held.read(bytes.data(), bytes.size());
  const std::string_view start(
      bytes.data(), static_cast<std::size_t>(held.gcount()));
  if (readable && start.empty()) {
    return driver::ClaimedFile::Claim(path);
  }
  const auto refused = [&](std::string_view what) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "{} would write over '{}', which is not {}", writer, path.string(),
            what)
            .WithNote("name another file, or remove this one"));
  };
  switch (kind) {
    case OutputKind::kProgram:
      if (!HoldsProgram(start)) {
        return refused("a program");
      }
      break;
    case OutputKind::kJson:
      if (!start.starts_with('{')) {
        return refused("a JSON file");
      }
      break;
  }
  return driver::ClaimedFile::Claim(path);
}

// Claims `path` for the program. Foreign code handed over compiled can be of
// the program's own kind, so it is told apart by being that file.
auto ClaimProgram(
    std::string_view writer, const std::filesystem::path& path,
    const Request& request) -> diag::Result<driver::ClaimedFile> {
  if (IsForeignInput(request, path)) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "{} would write over '{}', which the program links", writer,
            path.string())
            .WithNote("name another file"));
  }
  return ClaimOutput(writer, path, OutputKind::kProgram);
}

// Elaborates the design resolving the request handed the front end, and
// answers with it where the front end arrived at one, having shown what it
// found. That is shown before any program is started, so none of it lands
// among what a program prints.
auto Elaborate(const Invocation& invocation, const Request& request)
    -> std::optional<frontend::ParseResult> {
  const profiling::StageScope stage("front end");
  const status::Phase phase("Elaborating");
  return compiler::RunFrontEnd(
      *invocation.driver, request.declaration_warnings);
}

// The sink every message of a run past the request goes into, showing each as
// it is kept.
auto SinkFor(const Invocation& invocation) -> diag::DiagnosticSink {
  return diag::DiagnosticSink(
      [report = invocation.report](const diag::DiagnosticSink::Entry& entry) {
        return report->Show(entry);
      });
}

auto ContextFor(
    const Invocation& invocation, const Request& request,
    diag::DiagnosticSink& sink) -> CommandContext {
  return CommandContext{
      .args = &request.args,
      .sink = &sink,
      .dpi_inputs = request.dpi_inputs,
      .root_dir = request.root_dir,
      .program_path = invocation.program_path};
}

// Carries out `work` and answers with its exit code. A failure of the
// compiler's own that no unit contained ends the work here and joins what it
// reported into `sink`. Work on a unit contains its own failure, which stands
// at a piece of source only that unit's lowering places, so one reaching here
// stands at none.
auto Attempt(std::move_only_function<int()> work, diag::DiagnosticSink& sink)
    -> int {
  try {
    return work();
  } catch (const std::exception& failure) {
    sink.Report(diag::InternalFailure(failure));
    return kCompilerFailureExit;
  }
}

// Closes a run whose work answered `exit_code`: the count of what it showed,
// as clang closes a compile, before a run that did what it was asked says how
// long it took, as Cargo says its build finished after the count. A failure of
// the compiler's own anywhere in the run, contained by a unit or not, is what
// the exit status says.
auto CloseRun(const Invocation& invocation, int exit_code) -> int {
  const diag::MessageCounts& counts = invocation.report->Shown().counts;
  status::Print(diag::RenderSummary(counts));
  const int outcome = counts.internal_errors ? kCompilerFailureExit : exit_code;
  if (outcome == 0) {
    status::Finished();
  }
  return outcome;
}

using DesignCommand =
    std::move_only_function<int(const CommandContext&, frontend::ParseResult&)>;

// Elaborates the design the request describes and hands it to `command`,
// everything which reports going into one sink.
auto RunOnRequest(
    const Invocation& invocation, const Request& request, DesignCommand command)
    -> int {
  diag::DiagnosticSink sink = SinkFor(invocation);
  const CommandContext ctx = ContextFor(invocation, request, sink);
  const int exit_code = Attempt(
      [&] {
        auto elaborated = Elaborate(invocation, request);
        if (!elaborated) {
          return 1;
        }
        const int answered = command(ctx, *elaborated);
        if (answered == 0) {
          invocation.report->ListUnusedWaivers();
        }
        return answered;
      },
      sink);
  return CloseRun(invocation, exit_code);
}

// A directory of this invocation's own, which a program is built in and which
// goes when the command is done with it.
auto ScratchDir(frontend::Reporter& report)
    -> std::optional<driver::ScratchDirectory> {
  auto dir = driver::ScratchDirectory::Create();
  if (!dir) {
    report(diag::Make(diag::DiagCode::kHostIoError, std::move(dir.error())));
    return std::nullopt;
  }
  return *std::move(dir);
}

// The action a build of the program is named by before anything it reads is
// known, as BuildXL's weak fingerprint names a pip by its command line: this
// compiler, where it runs, how it shows its messages, the words of its command
// line, and the port of each supported library the build takes. The words
// after a standalone `--` go to the program and not to its build, and the
// command word says only whether the program is run. `--rebuild` asks that
// what this build caches replace what was cached for the same build, and
// `--verify-cache` that it be held against it, so neither is a word of the
// name that build is cached under. The ports are those the lock records once
// the build has resolved them, since the lock is the build's own output, as
// Cargo's is: what a build writes there changes nothing the next build reads,
// and a lock moved to other ports names another build.
auto BuildName(const Invocation& invocation, const Request& request)
    -> driver::Action {
  driver::Action name("build the program");
  name.InputExecutable("compiler", ThisCompiler(invocation.program_path));
  std::error_code ec;
  name.Input("working directory", std::filesystem::current_path(ec).string());
  name.Input("messages", UseColor(*invocation.options) ? "in color" : "plain");
  for (const std::string& word : invocation.command_line) {
    if (word != "--rebuild" && word != "--verify-cache") {
      name.Input("word", word);
    }
  }
  if (request.lock) {
    for (const ports::PortMetadata& port : request.lock->ports.libraries) {
      name.Input("port", ports::RenderPortMetadata(port));
    }
  }
  return name;
}

// The action what reading the design made is kept under: the build's name and
// the inputs reading the design observed, as BuildXL's strong fingerprint
// joins the weak one and the observed inputs.
auto DesignReadAction(
    const driver::Action& name, std::string_view observed_inputs)
    -> driver::Action {
  driver::Action action("read the design");
  action.InputDigest("build", name.Digest());
  action.Input("what the build read", observed_inputs);
  return action;
}

// What an earlier build named `name` cached of reading the design, where every
// question one of its sets of observed inputs asked answers now as it did;
// `asked` holds what this build has already asked. The statistics say whether
// one was found, and where none was, why, as Bazel's action cache counts a
// miss: a set that holds naming a read the store no longer holds whole is a
// corrupted entry.
auto FindDesignRead(
    driver::ActionCache& actions, const driver::Action& name,
    const observed::Inputs& asked) -> std::optional<DesignRead> {
  observed::CurrentAnswers now(asked);
  const std::expected<std::string, statistics::MissReason> observed_inputs =
      actions.FindObservedInputs(
          name, [&](std::string_view kept) { return now.MismatchOf(kept); });
  if (!observed_inputs) {
    statistics::RecordCacheMiss(observed_inputs.error());
    return std::nullopt;
  }
  std::optional<DesignRead> read =
      actions.FindRecord<DesignRead>(DesignReadAction(name, *observed_inputs));
  if (read) {
    statistics::RecordCacheHit();
  } else {
    statistics::RecordCacheMiss(statistics::CorruptedCacheEntry{});
  }
  return read;
}

// Caches what reading the design made under the inputs reading it observed,
// and records whether the store holds both now. Inputs one question got two
// answers to follow from no one set, so nothing is cached under them. The
// record goes first, so observed inputs a later build finds name a record that
// was stored. What cannot be stored leaves the next build to read the design
// as this one did, which fails nothing.
void KeepDesignRead(
    driver::ActionCache& actions, const driver::Action& name,
    const std::expected<
        std::vector<observed::ObservedInput>, statistics::InputModified>&
        observed_inputs,
    const DesignRead& read) {
  if (!observed_inputs) {
    statistics::RecordCacheNotStored(observed_inputs.error());
    return;
  }
  const std::string encoded = observed::EncodeObservedInputs(*observed_inputs);
  const diag::Result<driver::ActionResult> record =
      actions.KeepRecord(DesignReadAction(name, encoded), read);
  if (!record || !actions.Keeps(*record) ||
      !actions.KeepObservedInputs(name, encoded)) {
    statistics::RecordCacheNotStored(statistics::WriteFailed{});
    return;
  }
  statistics::RecordCacheStored();
}

// Links the design's program into the place settled for it.
using LinkCommand =
    std::move_only_function<int(const CommandContext&, const ProgramToLink&)>;

// What a command that builds the program does with it: given the design's tops,
// settles where the program goes and answers with the link that puts it there,
// or reports why it can go nowhere.
using ProgramCommand = std::move_only_function<std::optional<LinkCommand>(
    const CommandContext&, std::span<const std::string>)>;

// Reads the design and makes its objects, with what the link reads of the
// design and what reading it showed. `settle_place` is asked, with the design's
// tops, whether the program has a place to go, once the design is read and
// before any of it is lowered, so a refusal costs no compile.
auto ReadDesign(
    const Invocation& invocation, const Request& request,
    const CommandContext& ctx, const driver::HostBuild& host,
    const driver::RuntimeLocation& runtime,
    const std::filesystem::path& scratch, driver::ActionCache& actions,
    std::move_only_function<bool(std::span<const std::string>)> settle_place)
    -> std::optional<DesignRead> {
  auto elaborated = Elaborate(invocation, request);
  if (!elaborated) {
    return std::nullopt;
  }
  // Read before the design is lowered, which takes the front end's account of
  // it.
  std::vector<std::string> tops = TopNames(*elaborated->compilation);
  if (!settle_place(tops)) {
    return std::nullopt;
  }
  std::vector<std::string> uvm_names =
      UvmForeignNames(*elaborated->compilation);
  auto design = ProgramObjectsFor(
      ctx, *elaborated, ctx.args->backend, host, runtime, scratch, actions);
  if (!design) {
    return std::nullopt;
  }
  invocation.report->ListUnusedWaivers();
  return DesignRead{
      .design = *std::move(design),
      .tops = std::move(tops),
      .uvm_names = std::move(uvm_names),
      .shown = invocation.report->Shown()};
}

// Where a build of the program works: the store it keeps what it builds in,
// and the directory of this invocation's own.
struct BuildPlace {
  std::filesystem::path store;
  std::filesystem::path scratch;
};

// What a build of the program writes: where it works, the store, the lock of
// its project, and each file its command line names for it to write.
auto WrittenBy(
    const Invocation& invocation, const Request& request,
    const BuildPlace& place) -> std::vector<std::filesystem::path> {
  std::vector<std::filesystem::path> written = {place.scratch, place.store};
  if (request.args.out) {
    written.push_back(*request.args.out);
  }
  if (request.lock) {
    written.push_back(request.lock->path);
  }
  for (const std::optional<std::string>& file :
       {invocation.options->stats_file, invocation.options->time_trace}) {
    if (file) {
      written.emplace_back(*file);
    }
  }
  return written;
}

// Builds the design's program at `place` and hands it to `command` to place.
// Where an earlier build of the same name read inputs that all answer now as
// they did, what it cached of reading the design is used in place of reading
// it, and what that build showed then is shown again; otherwise the design is
// read, and where the whole build succeeds, what reading the design made is
// cached for the next under the inputs it observed. Those are settled once the
// design is read, before the link, which is an action of its own named by what
// it reads. A build that missed and does not get as far as storing counts in
// the statistics as having failed, however it ended.
auto BuildProgram(
    const Invocation& invocation, const Request& request,
    const BuildPlace& place, ProgramCommand command) -> int {
  const std::filesystem::path& scratch = place.scratch;
  const observed::Inputs& inputs = *invocation.inputs;
  diag::DiagnosticSink sink = SinkFor(invocation);
  const CommandContext ctx = ContextFor(invocation, request, sink);
  const int exit_code = Attempt(
      [&]() -> int {
        auto host = ResolveHostBuild(ctx, request.args.backend);
        if (!host) {
          return 1;
        }
        auto runtime = ResolveRuntime(ctx);
        if (!runtime) {
          return 1;
        }
        driver::ActionCache actions(
            place.store, scratch, request.args.cache_mode);
        const driver::Action name = BuildName(invocation, request);
        std::optional<DesignRead> read = FindDesignRead(actions, name, inputs);
        // Absent where the read was found in the cache, so there is nothing
        // to store.
        std::optional<std::expected<
            std::vector<observed::ObservedInput>, statistics::InputModified>>
            observed_inputs;
        std::optional<LinkCommand> link;
        const auto settle_place = [&](std::span<const std::string> tops) {
          link = command(ctx, tops);
          return link.has_value();
        };
        if (read) {
          invocation.report->ShowAgain(read->shown);
          if (!settle_place(read->tops)) {
            return 1;
          }
        } else {
          // No design changes what the link's own libraries hold, so what a
          // shared library lacks of them is said before one is read.
          if (const auto missing = driver::FindMissingVersions(
                  ctx.dpi_inputs, scratch / "trial", host->cxx);
              !missing.empty()) {
            sink.Report(MissingVersionsReport(missing));
            return 1;
          }
          read = ReadDesign(
              invocation, request, ctx, *host, *runtime, scratch, actions,
              settle_place);
          if (!read) {
            return 1;
          }
          observed_inputs =
              inputs.Settled(WrittenBy(invocation, request, place));
        }
        const int placed = (*link)(
            ctx, ProgramToLink{
                     .read = &*read,
                     .host = &*host,
                     .runtime = &*runtime,
                     .actions = &actions,
                     .scratch = scratch});
        if (placed == 0 && observed_inputs && !sink.HasErrors()) {
          KeepDesignRead(actions, name, *observed_inputs, *read);
        }
        return placed;
      },
      sink);
  return CloseRun(invocation, exit_code);
}

// The same for a command that asks nothing of the request before the design is
// read.
auto RunOnDesign(const Invocation& invocation, DesignCommand command) -> int {
  const auto request = ResolveRequest(invocation);
  if (!request) {
    return 1;
  }
  return RunOnRequest(invocation, *request, std::move(command));
}

// The opened store a command that builds keeps what it builds in, or nothing
// once the reason there is none is reported.
auto OpenStoreFor(const Invocation& invocation, const Request& request)
    -> std::optional<std::filesystem::path> {
  auto store = driver::OpenStore(request.args.store);
  if (!store) {
    (*invocation.report)(std::move(store.error()));
    return std::nullopt;
  }
  return *std::move(store);
}

// Resolves the request of a command that builds the program, opens the store
// before the design is read, so a store that cannot be written costs no
// compile, and hands both to `command` with this invocation's own directory.
auto RunWithBuildPlace(
    const Invocation& invocation,
    std::move_only_function<int(const Request&, const BuildPlace&)> command)
    -> int {
  auto scratch = ScratchDir(*invocation.report);
  if (!scratch) {
    return 1;
  }
  const auto request = ResolveRequest(invocation);
  if (!request) {
    return 1;
  }
  const auto store = OpenStoreFor(invocation, *request);
  if (!store) {
    return 1;
  }
  return command(
      *request, BuildPlace{.store = *store, .scratch = scratch->Path()});
}

// The place `build` writes the program: the one claimed as `named`, or, where
// the request named none, the design's own name, which is known only now and is
// claimed here.
auto ClaimProgramPlace(
    const Request& request, const CommandContext& ctx,
    std::span<const std::string> tops, std::optional<driver::ClaimedFile> named)
    -> std::optional<driver::ClaimedFile> {
  if (named) {
    return named;
  }
  const auto destination = DefaultProgramPath(ctx, tops);
  if (!destination) {
    return std::nullopt;
  }
  auto claimed = ClaimProgram(
      "the program, named after the design,", *destination, request);
  if (!claimed) {
    ctx.sink->Report(std::move(claimed.error()));
    return std::nullopt;
  }
  return *std::move(claimed);
}

// The program a build was asked to write is claimed before the design is read,
// so a place that cannot be written costs no compile.
auto RunBuildCommand(const Invocation& invocation) -> int {
  return RunWithBuildPlace(
      invocation, [&](const Request& request, const BuildPlace& place) {
        std::optional<driver::ClaimedFile> named;
        if (request.args.out) {
          auto claimed = ClaimProgram("'-o'", *request.args.out, request);
          if (!claimed) {
            (*invocation.report)(std::move(claimed.error()));
            return 1;
          }
          named = *std::move(claimed);
        }
        return BuildProgram(
            invocation, request, place,
            [&, named = std::move(named)](
                const CommandContext& settling,
                std::span<const std::string> tops) mutable {
              return ClaimProgramPlace(
                         request, settling, tops, std::move(named))
                  .transform([](driver::ClaimedFile claimed) -> LinkCommand {
                    return [claimed = std::move(claimed)](
                               const CommandContext& ctx,
                               const ProgramToLink& program) mutable {
                      return RunBuild(ctx, program, std::move(claimed));
                    };
                  });
            });
      });
}

// A run leaves its user no program, so the store keeps the one it linked and
// the next run of the same design links nothing. It starts a copy in this
// invocation's own directory, which belongs to this run alone, so nothing
// another process does to what is kept in the store can reach it. The build's
// account of itself is closed before the program starts, so none of it lands
// among what the program prints, as Cargo's `run` ends its build's output
// before it starts the program.
auto RunRunCommand(const Invocation& invocation) -> int {
  return RunWithBuildPlace(
      invocation, [&](const Request& request, const BuildPlace& place) {
        std::optional<driver::ProcessRequest> to_run;
        const auto link_to_run = [&](const CommandContext& ctx,
                                     const ProgramToLink& program) {
          auto link = LinkActionOf(ctx, program);
          if (!link) {
            return 1;
          }
          std::filesystem::path copy = place.scratch / "run";
          auto copied =
              program.actions->Execute(link->action, std::move(link->step))
                  .and_then([&](const driver::ActionResult& kept) {
                    return driver::CopyOut(kept.path, copy);
                  });
          if (!copied) {
            ctx.sink->Report(std::move(copied.error()));
            return 1;
          }
          to_run = driver::ProcessRequest{
              .exe = std::move(copy),
              .args = ctx.args->simulation_args,
              .environment = ProgramEnvironment(ctx, *program.runtime),
              .working_directory = std::nullopt};
          return 0;
        };
        const int built = BuildProgram(
            invocation, request, place,
            [&](const CommandContext&, std::span<const std::string>) {
              return std::optional<LinkCommand>(link_to_run);
            });
        if (!to_run || built != 0) {
          return built;
        }
        auto exit_code = driver::RunProcessStreaming(*to_run);
        if (!exit_code) {
          (*invocation.report)(diag::Make(
              diag::DiagCode::kHostIoError, std::move(exit_code.error())));
          return 1;
        }
        return *exit_code;
      });
}

// The directory a project is emitted into is made before the design is read, so
// a place that cannot be written costs no compile.
auto RunEmitCommand(const Invocation& invocation) -> int {
  const auto request = ResolveRequest(invocation);
  if (!request) {
    return 1;
  }
  const std::filesystem::path& dir = *request->args.out;
  // Every other file of a project has a name no foreign source is given.
  const std::filesystem::path entry = dir / backend::cpp::kEntryFile;
  if (IsForeignInput(*request, entry)) {
    (*invocation.report)(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "the project would write its '{}' over '{}', which the program "
            "links",
            backend::cpp::kEntryFile, entry.string())
            .WithNote("name another directory with '-o'"));
    return 1;
  }
  std::error_code ec;
  std::filesystem::create_directories(dir, ec);
  if (ec) {
    (*invocation.report)(diag::Make(
        diag::DiagCode::kHostIoError, "cannot write '{}' ({})", dir.string(),
        ec.message()));
    return 1;
  }
  return RunOnRequest(invocation, *request, RunEmitCpp);
}

// Runs a command that acts on the store alone, `act`, and prints the line it
// answers with. It consults no design and never reaches the compiler, so no
// declaration anywhere on the machine can be read by it or stop it.
template <typename Act>
auto RunOnStore(const Invocation& invocation, Act act) -> int {
  frontend::Reporter& report = *invocation.report;
  auto parsed = ResolveCliOptions(
      *invocation.options, nullptr, std::string_view{}, invocation.command,
      invocation.simulation_args);
  if (!parsed) {
    report(parsed.error());
    return 1;
  }
  const diag::Result<std::string> said = act(parsed->store);
  if (!said) {
    report(said.error());
    return 1;
  }
  fmt::print("{}\n", *said);
  return 0;
}

auto RunCacheClear(const std::optional<std::filesystem::path>& store)
    -> diag::Result<std::string> {
  return driver::ClearStore(store).transform([&](std::size_t cleared) {
    return std::format(
        "cleared {} cached file{} from {}", cleared, cleared == 1 ? "" : "s",
        store->string());
  });
}

// `bytes` in the largest unit it holds one of, to one decimal place.
auto ShownSize(std::uintmax_t bytes) -> std::string {
  constexpr double kStep = 1024;
  auto size = static_cast<double>(bytes);
  std::string_view shown = "KiB";
  size /= kStep;
  for (const std::string_view unit : {"MiB", "GiB", "TiB"}) {
    if (size < kStep) {
      break;
    }
    size /= kStep;
    shown = unit;
  }
  return std::format("{:.1f} {}", size, shown);
}

auto RunCacheShow(const std::optional<std::filesystem::path>& store)
    -> diag::Result<std::string> {
  return driver::UsageOf(store).transform([&](const driver::StoreUsage& usage) {
    return std::format(
        "{} holds {}; past {}, what is least recently used is removed once "
        "unused for an hour",
        store->string(), ShownSize(usage.size), ShownSize(usage.limit));
  });
}

auto RunCacheLimit(
    const std::optional<std::filesystem::path>& store,
    std::span<const std::string> operands) -> diag::Result<std::string> {
  const diag::Result<std::uintmax_t> limit = ParseCacheLimit(operands);
  if (!limit) {
    return std::unexpected(limit.error());
  }
  if (auto limited = driver::LimitStore(store, *limit); !limited) {
    return std::unexpected(std::move(limited.error()));
  }
  return RunCacheShow(store);
}

// Moves the project's lock to the latest port of each release the libraries
// named take, or every release where none is named, as `cargo update` does, and
// prints each port that moved. It builds nothing.
auto RunUpdate(const Invocation& invocation) -> int {
  frontend::Reporter& report = *invocation.report;
  const std::vector<std::string>& named = invocation.options->libraries;
  const LibrariesToUpdate to_update =
      named.empty() ? LibrariesToUpdate{EveryLibrary{}}
                    : LibrariesToUpdate{NamedLibraries{.names = named}};
  source::SpanTableBuilder numbering;
  auto declaration = ResolveDesignDeclaration(
      *invocation.options, *invocation.driver, invocation.program_path,
      to_update, numbering);
  if (!declaration) {
    report(numbering.Table(), std::move(declaration.error()));
    return 1;
  }
  const auto no_project = [] {
    return diag::Make(
        diag::DiagCode::kHostInvalidCliArgs,
        "'update' found no 'lyra.toml' whose lock to update");
  };
  return std::visit(
      Overloaded{
          [&](const Declarations& declared) {
            for (const ports::PortMetadata& taken : declared.lock.libraries) {
              const ports::PortIdentity& now = taken.identity;
              const ports::PortMetadata* before =
                  declared.lock_found.Find(now.name);
              if (before != nullptr && before->identity == now) {
                continue;
              }
              fmt::print(
                  "{}\n", before == nullptr
                              ? ports::ShownPort(now)
                              : std::format(
                                    "{} (was {})", ports::ShownPort(now),
                                    ports::ShownPort(before->identity)));
            }
            return 0;
          },
          [&](const ManifestAbsent& absent) {
            report(
                no_project().WithNote(
                    "searched for 'lyra.toml' from '{}' up to '{}'",
                    absent.started.string(), absent.stopped.string()));
            return 1;
          },
          // The command's line takes no source, so only a working directory
          // that cannot be read reaches this.
          [&](NoSearchNeeded) {
            report(no_project());
            return 1;
          }},
      *declaration);
}

}  // namespace

auto RunCommand(const Invocation& invocation) -> int {
  switch (invocation.command) {
    case CommandKind::kCheck:
      // Arriving at a design is the whole of what `check` asks.
      return RunOnDesign(
          invocation,
          [](const CommandContext&, frontend::ParseResult&) { return 0; });
    case CommandKind::kDumpAst:
      return RunOnDesign(
          invocation,
          [](const CommandContext&, frontend::ParseResult& elaborated) {
            return RunDumpAst(elaborated);
          });
    case CommandKind::kDumpHir:
      return RunOnDesign(invocation, RunDumpHir);
    case CommandKind::kDumpMir:
      return RunOnDesign(invocation, RunDumpMir);
    case CommandKind::kDumpLir:
      return RunOnDesign(invocation, RunDumpLir);
    case CommandKind::kDumpLlvm:
      return RunOnDesign(invocation, RunDumpLlvm);
    case CommandKind::kEmitCpp:
      return RunEmitCommand(invocation);
    case CommandKind::kBuild:
      return RunBuildCommand(invocation);
    case CommandKind::kRun:
      return RunRunCommand(invocation);
    case CommandKind::kCacheClear:
      return RunOnStore(invocation, RunCacheClear);
    case CommandKind::kCacheShow:
      return RunOnStore(invocation, RunCacheShow);
    case CommandKind::kCacheLimit:
      return RunOnStore(
          invocation, [&](const std::optional<std::filesystem::path>& store) {
            return RunCacheLimit(store, invocation.options->cache_limit);
          });
    case CommandKind::kUpdate:
      return RunUpdate(invocation);
  }
  throw InternalError("a command has no handler");
}

auto StartSelfReport(const CliOptions& options) -> diag::Result<SelfReport> {
  if (options.time_trace_granularity.has_value() && !options.time_trace) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "'--time-trace-granularity' has no time trace to apply to")
            .WithNote("name one with '--time-trace'"));
  }
  SelfReport report;
  if (options.time_trace) {
    // The default is clang's, so a trace of either reads at the same grain.
    constexpr std::int32_t kGranularityUs = 500;
    const std::int32_t granularity =
        options.time_trace_granularity.value_or(kGranularityUs);
    if (granularity < 0) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "'{}' given to '--time-trace-granularity' is not a duration",
          granularity);
    }
    auto claimed =
        ClaimOutput("'--time-trace'", *options.time_trace, OutputKind::kJson);
    if (!claimed) {
      return std::unexpected(std::move(claimed.error()));
    }
    report.time_trace = *std::move(claimed);
    profiling::TimeTraceStart(static_cast<unsigned>(granularity));
  }
  if (options.stats_file) {
    auto claimed =
        ClaimOutput("'--stats-file'", *options.stats_file, OutputKind::kJson);
    if (!claimed) {
      return std::unexpected(std::move(claimed.error()));
    }
    report.statistics = *std::move(claimed);
    statistics::Enable();
  }
  return report;
}

auto WriteSelfReport(SelfReport& report) -> diag::Result<void> {
  using Write = auto (*)(const std::filesystem::path&)
                    ->std::expected<void, base::DiagMessage>;
  const auto write = [](std::optional<driver::ClaimedFile>& file,
                        Write how) -> diag::Result<void> {
    if (!file) {
      return {};
    }
    if (auto written = how(file->WorkingPath()); !written) {
      return diag::Fail(
          diag::DiagCode::kHostIoError, std::move(written.error()));
    }
    return file->Finish();
  };
  if (auto written = write(report.time_trace, profiling::TimeTraceWrite);
      !written) {
    return written;
  }
  return write(report.statistics, statistics::Write);
}

}  // namespace lyra::cli
