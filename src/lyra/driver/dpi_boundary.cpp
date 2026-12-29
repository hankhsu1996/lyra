#include "lyra/driver/dpi_boundary.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <filesystem>
#include <format>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <variant>
#include <vector>

#include <llvm/ADT/StringRef.h>
#include <llvm/BinaryFormat/ELF.h>
#include <llvm/Object/Archive.h>
#include <llvm/Object/Binary.h>
#include <llvm/Object/ELF.h>
#include <llvm/Object/ELFObjectFile.h>
#include <llvm/Object/ObjectFile.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/Error.h>
#include <llvm/Support/MemoryBuffer.h>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/dpi/abi_header.hpp"
#include "lyra/driver/file_output.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/driver/runtime_export.hpp"
#include "lyra/driver/subprocess.hpp"
#include "lyra/status/status.hpp"

namespace lyra::driver {

namespace {

auto UnrecognizedInput(const std::filesystem::path& path)
    -> diag::Result<DpiLinkInput> {
  return diag::Fail(
      diag::DiagCode::kHostInvalidCliArgs,
      "DPI-C link input '{}' is neither a C or C++ source nor an ELF "
      "object, archive or shared library",
      path.string());
}

// The soname a shared library declares in its dynamic section, which is the
// name the dynamic loader looks for it by. The section's strings are the table
// its header links it to.
template <class ELFT>
auto SonameIn(
    const std::filesystem::path& path, const llvm::object::ELFFile<ELFT>& elf)
    -> diag::Result<std::optional<std::string>> {
  const auto unreadable = [&](llvm::Error error) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidCliArgs,
        "cannot read the dynamic section of '{}' ({})", path.string(),
        llvm::toString(std::move(error)));
  };
  auto sections = elf.sections();
  if (!sections) {
    return unreadable(sections.takeError());
  }
  const auto dynamic = std::ranges::find(
      *sections, llvm::ELF::SHT_DYNAMIC,
      [](const auto& section) { return section.sh_type; });
  if (dynamic == sections->end()) {
    return std::nullopt;
  }
  auto strings = elf.getLinkAsStrtab(*dynamic);
  if (!strings) {
    return unreadable(strings.takeError());
  }
  auto entries = elf.dynamicEntries();
  if (!entries) {
    return unreadable(entries.takeError());
  }
  const auto soname = std::ranges::find(
      *entries, llvm::ELF::DT_SONAME,
      [](const auto& entry) { return entry.getTag(); });
  if (soname == entries->end()) {
    return std::nullopt;
  }
  if (soname->getVal() >= strings->size()) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidCliArgs,
        "'{}' names a soname outside its dynamic string table", path.string());
  }
  return strings->drop_front(soname->getVal())
      .take_until([](char c) { return c == '\0'; })
      .str();
}

auto SonameOf(
    const std::filesystem::path& path,
    const llvm::object::ELFObjectFileBase& object)
    -> diag::Result<std::optional<std::string>> {
  using llvm::object::ELF32BEObjectFile;
  using llvm::object::ELF32LEObjectFile;
  using llvm::object::ELF64BEObjectFile;
  using llvm::object::ELF64LEObjectFile;
  if (const auto* elf = llvm::dyn_cast<ELF64LEObjectFile>(&object)) {
    return SonameIn(path, elf->getELFFile());
  }
  if (const auto* elf = llvm::dyn_cast<ELF64BEObjectFile>(&object)) {
    return SonameIn(path, elf->getELFFile());
  }
  if (const auto* elf = llvm::dyn_cast<ELF32LEObjectFile>(&object)) {
    return SonameIn(path, elf->getELFFile());
  }
  return SonameIn(path, llvm::cast<ELF32BEObjectFile>(object).getELFFile());
}

// What a file handed over compiled is, read from its contents, so a file is
// taken for what it holds whatever it is called -- a versioned shared library
// like `libfoo.so.1` included. Only what the link reads as itself is taken:
// whether it suits the machine and the linker is the linker's to say, but a
// file the linker would read as a script, or a thin archive whose members lie
// elsewhere, brings files into the program that neither the kept program nor
// an emitted project's copies would know of.
auto ClassifyCompiled(const std::filesystem::path& path)
    -> diag::Result<DpiLinkInput> {
  auto buffer = llvm::MemoryBuffer::getFile(path.string(), false, false);
  if (!buffer) {
    return diag::Fail(
        diag::DiagCode::kHostInvalidCliArgs,
        "DPI-C link input '{}' is not a readable file", path.string());
  }
  auto binary = llvm::object::createBinary((*buffer)->getMemBufferRef());
  if (!binary) {
    llvm::consumeError(binary.takeError());
    return UnrecognizedInput(path);
  }
  if (const auto* archive =
          llvm::dyn_cast<llvm::object::Archive>(binary->get())) {
    if (archive->isThin()) {
      return std::unexpected(
          diag::Make(
              diag::DiagCode::kHostInvalidCliArgs,
              "DPI-C link input '{}' is a thin archive, which names its "
              "members rather than holding them",
              path.string())
              .WithNote("give an archive that holds its members"));
    }
    return DpiCompiledCode{.path = path};
  }
  const auto* object =
      llvm::dyn_cast<llvm::object::ELFObjectFileBase>(binary->get());
  if (object == nullptr) {
    return UnrecognizedInput(path);
  }
  if (object->getEType() == llvm::ELF::ET_REL) {
    return DpiCompiledCode{.path = path};
  }
  if (object->getEType() == llvm::ELF::ET_DYN) {
    auto soname = SonameOf(path, *object);
    if (!soname) {
      return std::unexpected(std::move(soname.error()));
    }
    // The program finds it here whenever it runs, wherever it is run from.
    std::error_code ec;
    std::filesystem::path loaded_from = std::filesystem::absolute(path, ec);
    if (ec) {
      return diag::Fail(
          diag::DiagCode::kHostIoError, "cannot tell where '{}' lies ({})",
          path.string(), ec.message());
    }
    return DpiSharedLibrary{
        .path = std::move(loaded_from), .soname = *std::move(soname)};
  }
  return UnrecognizedInput(path);
}

// A source is told by its extension, as a compiler driver tells one; anything
// else by its contents.
auto Classify(const DpiLinkRequest& request) -> diag::Result<DpiLinkInput> {
  const std::string ext = request.path.extension().string();
  if (ext == ".c") {
    return DpiSource{
        .path = request.path,
        .compile_as_c = true,
        .preprocessing = request.preprocessing};
  }
  if (ext == ".cpp" || ext == ".cc" || ext == ".cxx") {
    return DpiSource{
        .path = request.path,
        .compile_as_c = false,
        .preprocessing = request.preprocessing};
  }
  return ClassifyCompiled(request.path);
}

// Whether the dynamic loader looks for `library` along the program's run path.
// It opens any other by the path the program records for it: the soname where
// that holds a '/', and the library's own path where it declares none.
auto IsLookedForAlongTheRunPath(const DpiSharedLibrary& library) -> bool {
  return library.soname && !library.soname->contains('/');
}

// What the dynamic loader reads in `directory` as something other than part of
// a name, if anything: a token it puts a value of its own in place of, and, in
// a run path, the ':' that ends one directory. A token is '$' and a whole word,
// braced or not, so '$LIBRARY' holds none (ld.so(8)).
auto ReadOtherwiseByTheLoader(const std::string& directory, bool in_run_path)
    -> std::optional<std::string> {
  constexpr std::string_view kWordCharacters =
      "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_";
  for (std::size_t at = directory.find('$'); at != std::string::npos;
       at = directory.find('$', at + 1)) {
    const std::string_view rest = std::string_view(directory).substr(at + 1);
    for (const std::string_view word : {"ORIGIN", "LIB", "PLATFORM"}) {
      const std::string braced = std::format("{{{}}}", word);
      if (rest.starts_with(braced)) return "$" + braced;
      if (rest.substr(0, rest.find_first_not_of(kWordCharacters)) == word) {
        return std::format("${}", word);
      }
    }
  }
  if (in_run_path && directory.contains(':')) return ":";
  return std::nullopt;
}

// Refuses `library` where what the program records of it names another file to
// the dynamic loader, or none (LRM J.4).
auto CheckLibraryIsRecordedAsItself(const DpiSharedLibrary& library)
    -> diag::Result<void> {
  const bool looked_for = IsLookedForAlongTheRunPath(library);
  const std::filesystem::path found_at =
      looked_for ? library.path
                 : std::filesystem::path(
                       library.soname.value_or(library.path.string()));
  std::error_code absent;
  if (!found_at.is_absolute() ||
      !std::filesystem::equivalent(found_at, library.path, absent)) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "the program would not load the shared library '{}', which it "
            "opens as '{}'",
            library.path.string(), found_at.string())
            .WithNote("link the library with a soname that holds no '/'"));
  }
  if (const auto otherwise = ReadOtherwiseByTheLoader(
          found_at.parent_path().string(), looked_for)) {
    return std::unexpected(
        diag::Make(
            diag::DiagCode::kHostInvalidCliArgs,
            "the program would not find the shared library '{}', since the "
            "path of its directory holds '{}'",
            library.path.string(), *otherwise)
            .WithNote("move the library to a directory whose path does not"));
  }
  return {};
}

// The dynamic loader looks for a library along the program's run path, the
// directory of each library looked for so in the order they were given, and
// takes the first file of its soname; past the run path it goes on to the
// system's own directories. The directories of `LD_LIBRARY_PATH` come before
// all of them, which is whoever runs the program asking for other files.
// Refuses an input whose first file along the run path is another, or that has
// none there, since the program would run with that other file or with whatever
// the system holds under the name in place of the library named (LRM J.4).
auto CheckEachLibraryIsFoundFirst(std::span<const DpiLinkInput> inputs)
    -> diag::Result<void> {
  std::vector<const DpiSharedLibrary*> looked_for;
  for (const DpiLinkInput& input : inputs) {
    const auto* library = std::get_if<DpiSharedLibrary>(&input);
    if (library == nullptr) continue;
    if (auto recorded = CheckLibraryIsRecordedAsItself(*library); !recorded) {
      return recorded;
    }
    if (IsLookedForAlongTheRunPath(*library)) {
      looked_for.push_back(library);
    }
  }
  for (const DpiSharedLibrary* library : looked_for) {
    std::error_code absent;
    const auto holder =
        std::ranges::find_if(looked_for, [&](const DpiSharedLibrary* beside) {
          return std::filesystem::exists(
              beside->path.parent_path() / *library->soname, absent);
        });
    if (holder == looked_for.end()) {
      return std::unexpected(
          diag::Make(
              diag::DiagCode::kHostInvalidCliArgs,
              "the program would not find the shared library '{}', which it "
              "looks for as '{}'",
              library->path.string(), *library->soname)
              .WithNote(
                  "a program looks for '{}' beside each shared library named "
                  "for it; make a link of that name to '{}' beside it",
                  *library->soname, library->path.string()));
    }
    const std::filesystem::path found =
        (*holder)->path.parent_path() / *library->soname;
    if (!std::filesystem::equivalent(found, library->path, absent)) {
      return std::unexpected(
          diag::Make(
              diag::DiagCode::kHostInvalidCliArgs,
              "the program would load '{}' in place of the shared library "
              "'{}', since both are known as '{}'",
              found.string(), library->path.string(), *library->soname)
              .WithNote(
                  "a program takes the first '{}' that lies beside a shared "
                  "library named for it, in the order they are named; make "
                  "that one '{}' or a link to it",
                  *library->soname, library->path.string()));
    }
  }
  return {};
}

}  // namespace

auto DpiInputPath(const DpiLinkInput& input) -> const std::filesystem::path& {
  return std::visit(
      [](const auto& kind) -> const std::filesystem::path& {
        return kind.path;
      },
      input);
}

auto GatheredNameOf(const DpiLinkInput& input) -> std::string {
  return std::visit(
      Overloaded{
          [](const DpiSource& source) {
            return source.path.filename().string();
          },
          [](const DpiCompiledCode& code) {
            return code.path.filename().string();
          },
          [](const DpiSharedLibrary& library) {
            return library.soname ? std::filesystem::path(*library.soname)
                                        .filename()
                                        .string()
                                  : library.path.filename().string();
          }},
      input);
}

auto ValidateDpiLinkInputs(std::span<const DpiLinkRequest> inputs)
    -> diag::Result<std::vector<DpiLinkInput>> {
  std::vector<DpiLinkInput> classified;
  classified.reserve(inputs.size());
  for (const DpiLinkRequest& input : inputs) {
    const std::filesystem::path& path = input.path;
    std::error_code ec;
    if (!std::filesystem::is_regular_file(path, ec)) {
      return diag::Fail(
          diag::DiagCode::kHostInvalidCliArgs,
          "DPI-C link input '{}' is not a readable file", path.string());
    }
    // LRM J.4: any library is loaded once, and a file reached by two names --
    // a link, a second spelling of its path -- is the same file.
    const auto same_file = [&](const DpiLinkInput& seen) {
      std::error_code unequal;
      return std::filesystem::equivalent(DpiInputPath(seen), path, unequal);
    };
    if (const auto seen = std::ranges::find_if(classified, same_file);
        seen != classified.end()) {
      // A source compiled once cannot be compiled under two declarations'
      // macros, so a second naming of it has to state the same ones.
      const bool restated = std::visit(
          Overloaded{
              [&](const DpiSource& source) {
                return source.preprocessing == input.preprocessing;
              },
              [](const DpiCompiledCode&) { return true; },
              [](const DpiSharedLibrary&) { return true; }},
          *seen);
      if (!restated) {
        return std::unexpected(
            diag::Make(
                diag::DiagCode::kHostInvalidCliArgs,
                "the DPI-C source '{}' is named twice, with different macros "
                "or include directories",
                path.string())
                .WithNote(
                    "name it once, in the source set whose macros and include "
                    "directories it is compiled with"));
      }
      continue;
    }
    auto kind = Classify(input);
    if (!kind) {
      return std::unexpected(std::move(kind.error()));
    }
    // Every path that consumes these inputs names what it derives from them
    // by this name -- an object, a copy, the file the dynamic loader looks
    // for -- so two inputs sharing one would stand for each other rather than
    // both reach the program. Reject the ambiguity here instead of letting
    // each consumer discover it -- or, worse, not discover it.
    const std::string name = GatheredNameOf(*kind);
    const auto same_name = [&](const DpiLinkInput& seen) {
      return GatheredNameOf(seen) == name;
    };
    if (std::ranges::any_of(classified, same_name)) {
      return std::unexpected(
          diag::Make(
              diag::DiagCode::kHostInvalidCliArgs,
              "two DPI-C link inputs are both known as '{}'", name)
              .WithNote(
                  "give each input a file name of its own, and each shared "
                  "library a soname of its own"));
    }
    classified.push_back(*std::move(kind));
  }
  return classified;
}

auto WriteDpiSurface(
    const RuntimeLocation& runtime, std::span<const dpi::AbiFragment> fragments,
    const std::filesystem::path& dir)
    -> diag::Result<std::vector<std::filesystem::path>> {
  std::vector<std::filesystem::path> written;
  for (const dpi::AbiFragment& fragment : fragments) {
    written.push_back(dir / fragment.relpath);
    if (auto r = WriteFile(written.back(), fragment.text); !r) {
      return std::unexpected(std::move(r.error()));
    }
  }
  written.push_back(dir / kDpiAbiHeader);
  if (auto r = WriteFile(written.back(), dpi::RenderAbiHeader(fragments)); !r) {
    return std::unexpected(std::move(r.error()));
  }
  for (const std::filesystem::path& standard : runtime.standard_headers) {
    written.push_back(dir / standard.filename());
    if (auto r = CopyFile(standard, written.back()); !r) {
      return std::unexpected(std::move(r.error()));
    }
  }
  written.push_back(dir / kTfRoutinesHeader);
  if (auto r = WriteFile(
          written.back(),
          "/* The TF routines are not part of IEEE 1800 (LRM 36.1, C.2.1); "
          "this\n   header declares none of them. */\n");
      !r) {
    return std::unexpected(std::move(r.error()));
  }
  return written;
}

auto ForeignCompileFlags(
    const DpiSource& source, const std::filesystem::path& boundary,
    const CodeGenOptions& options) -> std::vector<std::string> {
  std::vector<std::string> flags =
      source.compile_as_c ? std::vector<std::string>{"-x", "c"}
                          : std::vector<std::string>{
                                std::string(kCxxStandardFlag), "-x", "c++"};
  for (const std::string& define : source.preprocessing.defines) {
    flags.push_back("-D" + define);
  }
  for (const std::filesystem::path& dir : source.preprocessing.incdir) {
    flags.push_back("-I" + dir.string());
  }
  flags.push_back("-I" + boundary.string());
  std::ranges::move(CodeGenCompileFlags(options), std::back_inserter(flags));
  return flags;
}

auto CompileDpiLink(
    std::span<const DpiLinkInput> inputs, const std::filesystem::path& cxx,
    const CodeGenOptions& options, std::size_t width,
    const std::filesystem::path& root_dir,
    const std::filesystem::path& header_dir,
    const std::filesystem::path& work_dir)
    -> diag::Result<std::vector<DpiLinked>> {
  if (auto found = CheckEachLibraryIsFoundFirst(inputs); !found) {
    return std::unexpected(std::move(found.error()));
  }
  std::error_code created;
  std::filesystem::create_directories(work_dir, created);
  if (created) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot create '{}' ({})",
        work_dir.string(), created.message());
  }
  std::vector<DpiLinked> linked;
  linked.reserve(inputs.size());
  std::vector<ProcessRequest> requests;
  std::vector<std::string> names;
  std::vector<const DpiSource*> sources;
  for (const DpiLinkInput& input : inputs) {
    linked.push_back(
        std::visit(
            Overloaded{
                [&](const DpiSource& source) -> DpiLinked {
                  // One compilation per source, because the language each is
                  // compiled as is its own and a driver invocation carries one
                  // output path. The object's name extends the source's whole
                  // file name, which is the thing two inputs are already
                  // required to differ in; taking the stem instead would let
                  // one source and another of a different language overwrite
                  // each other.
                  const std::filesystem::path object =
                      work_dir / (GatheredNameOf(input) + ".o");
                  std::vector<std::string> args =
                      ForeignCompileFlags(source, header_dir, options);
                  // The names start at the directory the compiler runs in, so
                  // it runs where they are named from.
                  args.insert(
                      args.end(),
                      {std::format(
                           "-ffile-prefix-map={}=", (root_dir / "").string()),
                       "-c", std::filesystem::absolute(source.path).string(),
                       "-o", object.string()});
                  requests.push_back(
                      ProcessRequest{
                          .exe = cxx,
                          .args = std::move(args),
                          .environment = {},
                          .working_directory = root_dir});
                  names.push_back(source.path.filename().string());
                  sources.push_back(&source);
                  return DpiCompiledCode{.path = object};
                },
                [](const DpiCompiledCode& code) -> DpiLinked { return code; },
                [](const DpiSharedLibrary& library) -> DpiLinked {
                  return library;
                }},
            input));
  }

  const status::Phase phase("Compiling DPI sources");
  auto compiled = RunProcessesCaptured(requests, width, names);
  if (!compiled) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, std::move(compiled.error()));
  }
  // Every source that failed is reported, the first as the error and each
  // later one as notes of it.
  std::optional<diag::Diagnostic> failures;
  for (std::size_t i = 0; i < sources.size(); ++i) {
    const ProcessResult& result = (*compiled)[i];
    if (result.exit_code == 0) {
      continue;
    }
    const std::string source = sources[i]->path.string();
    if (!failures) {
      failures = diag::Make(
          diag::DiagCode::kHostBuildFailed,
          "compiling the DPI-C link input '{}' failed", source);
    } else {
      failures = std::move(*failures).WithNote(
          "compiling the DPI-C link input '{}' failed", source);
    }
    failures = std::move(*failures).WithNote("{}", result.stderr_text);
  }
  if (failures) {
    return std::unexpected(*std::move(failures));
  }
  return linked;
}

auto DpiLinkArguments(std::span<const DpiLinked> linked)
    -> std::vector<std::string> {
  std::vector<std::string> arguments;
  for (const DpiLinked& file : linked) {
    std::visit(
        Overloaded{
            [&](const DpiCompiledCode& code) {
              arguments.push_back(code.path.string());
            },
            // Handed over by its path, so a library declaring no soname is
            // recorded by that path and no search can find another file of
            // its name first.
            [&](const DpiSharedLibrary& library) {
              arguments.insert(
                  arguments.end(), {"-Wl,--push-state,--no-as-needed",
                                    library.path.string(), "-Wl,--pop-state"});
              // Passed whole, since a driver splits a -Wl, list at its
              // commas and a directory may hold one.
              if (IsLookedForAlongTheRunPath(library)) {
                arguments.insert(
                    arguments.end(), {"-Xlinker", "-rpath", "-Xlinker",
                                      library.path.parent_path().string()});
              }
            }},
        file);
  }
  return arguments;
}

}  // namespace lyra::driver
