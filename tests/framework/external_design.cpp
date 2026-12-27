#include "tests/framework/external_design.hpp"

#include <algorithm>
#include <cctype>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <fstream>
#include <iterator>
#include <limits>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <vector>
#include <yaml-cpp/yaml.h>

#include "conformance/framework/case.hpp"
#include "tools/cpp/runfiles/runfiles.h"

namespace lyra::test {

namespace {

auto StepNamed(std::string_view name) -> std::optional<DesignStep> {
  for (const DesignStep step :
       {DesignStep::kBuild, DesignStep::kRun, DesignStep::kCheck}) {
    if (NameOf(step) == name) {
      return step;
    }
  }
  return std::nullopt;
}

// The suite states a part of a design in up to four places -- for the design,
// for one test of it, and for either within one configuration -- and reads them
// in that order: a list is every place's entries one after another, a map takes
// a later place's value for a key, and a single value is the last one given.
using Sections = std::vector<YAML::Node>;

auto Section(const YAML::Node& node, const std::string& key) -> YAML::Node {
  if (!node.IsMap()) {
    return {};
  }
  const YAML::Node found = node[key];
  return found.IsDefined() ? found : YAML::Node{};
}

auto ListOf(const Sections& sections, const std::string& key)
    -> std::vector<std::string> {
  std::vector<std::string> all;
  for (const YAML::Node& section : sections) {
    const YAML::Node entries = Section(section, key);
    if (!entries.IsSequence()) continue;
    for (const YAML::Node& entry : entries) {
      all.push_back(entry.as<std::string>());
    }
  }
  return all;
}

auto MapOf(const Sections& sections, const std::string& key)
    -> std::map<std::string, std::string> {
  std::map<std::string, std::string> merged;
  for (const YAML::Node& section : sections) {
    const YAML::Node entries = Section(section, key);
    if (!entries.IsMap()) continue;
    for (const auto& entry : entries) {
      merged[entry.first.as<std::string>()] = entry.second.as<std::string>();
    }
  }
  return merged;
}

auto LastOf(const Sections& sections, const std::string& key)
    -> std::optional<std::string> {
  std::optional<std::string> last;
  for (const YAML::Node& section : sections) {
    const YAML::Node value = Section(section, key);
    if (value.IsScalar()) {
      last = value.as<std::string>();
    }
  }
  return last;
}

auto TomlString(std::string_view text) -> std::string {
  std::string out = "\"";
  for (const char c : text) {
    if (c == '"' || c == '\\') {
      out += '\\';
    }
    out += c;
  }
  out += '"';
  return out;
}

auto TomlArray(const std::vector<std::string>& entries) -> std::string {
  std::string out = "[\n";
  for (const std::string& entry : entries) {
    out += std::format("    {},\n", TomlString(entry));
  }
  out += "]";
  return out;
}

// A library is named by an identifier, which a design's directory need not be.
auto LibraryNameOf(std::string_view design) -> std::string {
  std::string name;
  for (const char c : design) {
    const auto u = static_cast<unsigned char>(c);
    name += std::isalnum(u) != 0 ? static_cast<char>(std::tolower(u)) : '_';
  }
  return name;
}

// Every time scale a `timescale directive in these files gives, spelled with no
// space in it.
auto TimeScalesStatedIn(const std::vector<std::string>& files)
    -> std::set<std::string> {
  constexpr std::string_view kDirective = "`timescale";
  std::set<std::string> stated;
  for (const std::string& file : files) {
    std::ifstream in(file);
    for (std::string line; std::getline(in, line);) {
      const std::size_t at = line.find(kDirective);
      if (at == std::string::npos) continue;
      std::string scale;
      for (const char c :
           std::string_view(line).substr(at + kDirective.size())) {
        if (std::isalnum(static_cast<unsigned char>(c)) != 0 || c == '/') {
          scale += c;
        } else if (
            !scale.empty() && scale.contains('/') && scale.back() != '/') {
          break;
        }
      }
      stated.insert(scale);
    }
  }
  return stated;
}

// What `tests/external_designs.yaml` says of one design of the benchmark suite
// beyond its descriptor.
struct ToldOfDesign {
  // Each `<configuration>:<test>`.
  std::set<std::string> cases;
  // Macros defined beside the descriptor's, and macros of the descriptor's that
  // are not.
  std::vector<std::string> defines;
  std::vector<std::string> without;
  std::vector<std::string> options;
  std::vector<std::string> build_options;
};

// Reads what is said of `design`. A key nothing reads would be a statement that
// takes no effect, so it is a problem.
auto ReadTold(
    const std::string& design, const YAML::Node& entry,
    std::vector<std::string>& problems) -> ToldOfDesign {
  ToldOfDesign told;
  const std::vector<std::string> cases = ListOf({entry}, "cases");
  told.cases.insert(cases.begin(), cases.end());
  const std::map<std::string, std::vector<std::string>*> lists = {
      {"defines", &told.defines},
      {"without", &told.without},
      {"options", &told.options},
      {"build_options", &told.build_options}};
  for (const auto& [key, list] : lists) {
    *list = ListOf({entry}, key);
  }
  for (const auto& stated : entry) {
    const auto key = stated.first.as<std::string>();
    if (key != "cases" && !lists.contains(key)) {
      problems.push_back(
          std::format(
              "'{}' is said of '{}', which nothing reads", key, design));
    }
  }
  return told;
}

// The macros a design is read with: the descriptor's but those `told` takes
// away, then those it adds. One it takes away that the descriptor does not
// define is a problem.
auto DefinesOf(
    const std::string& design, const Sections& compile,
    const ToldOfDesign& told, std::vector<std::string>& problems)
    -> std::vector<std::string> {
  std::map<std::string, std::string> described =
      MapOf(compile, "verilogDefines");
  for (const std::string& macro : told.without) {
    if (described.erase(macro) == 0) {
      problems.push_back(
          std::format(
              "'{}' is taken away from '{}', whose descriptor does not define "
              "it",
              macro, design));
    }
  }
  std::vector<std::string> defines;
  for (const auto& [macro, value] : described) {
    defines.push_back(std::format("{}={}", macro, value));
  }
  std::ranges::copy(told.defines, std::back_inserter(defines));
  return defines;
}

// The design as its descriptor's compile sections state it, in the form Lyra
// reads, with the macros `defines`. The suite's own module, which counts the
// clock the descriptor names, is one more source, as it is for every simulator
// the suite runs. Every file is one compilation unit, as the files of one
// command line are to the simulators these designs are written for, so a macro
// an early file defines reaches a later one.
auto DeclarationOf(
    std::string_view design, const std::filesystem::path& design_dir,
    const std::filesystem::path& suite, const Sections& compile,
    std::vector<std::string> defines) -> std::string {
  std::vector<std::string> files;
  for (const std::string& file : ListOf(compile, "verilogSourceFiles")) {
    files.push_back((design_dir / file).string());
  }
  files.push_back((suite / "rtl" / "__rtlmeter_utils.sv").string());

  // A directory searched for includes, named once however many files lie in it.
  const auto searched = [](std::vector<std::string>& dirs,
                           const std::filesystem::path& dir) {
    if (std::ranges::find(dirs, dir.string()) == dirs.end()) {
      dirs.push_back(dir.string());
    }
  };
  std::vector<std::string> incdir;
  for (const std::string& file : ListOf(compile, "verilogIncludeFiles")) {
    searched(incdir, (design_dir / file).parent_path());
  }
  searched(incdir, suite / "rtl");

  defines.push_back(
      std::format(
          "__RTLMETER_MAIN_CLOCK={}",
          LastOf(compile, "mainClock").value_or("")));

  // The design's native code, with the macros the descriptor compiles it with
  // and the directory of each header it lists for it.
  std::vector<std::string> native;
  for (const std::string& file : ListOf(compile, "cppSourceFiles")) {
    native.push_back((design_dir / file).string());
  }
  std::vector<std::string> native_defines;
  for (const auto& [macro, value] : MapOf(compile, "cppDefines")) {
    native_defines.push_back(std::format("{}={}", macro, value));
  }
  std::vector<std::string> native_incdir;
  for (const std::string& file : ListOf(compile, "cppIncludeFiles")) {
    searched(native_incdir, (design_dir / file).parent_path());
  }

  // A time scale and a value for a parameter of the top are facts about the
  // design that the descriptor has no place for of their own, so they are
  // written among the reference simulator's options. A design built without
  // its values is another design: a clock whose period is left at a default
  // of zero never lets time advance.
  const std::vector<std::string> options = ListOf(compile, "verilatorArgs");
  std::vector<std::string> values;
  for (const std::string& option : options) {
    if (option.starts_with("-G")) {
      values.push_back(option.substr(2));
    }
  }

  // Where no time scale is among them, and the sources state exactly one, that
  // one is it: the reference simulator reads an element stating none at the
  // time scale the rest of the design states, where the standard has a design
  // that states one for some elements and not others be an error (LRM
  // 3.14.2.3). Where the sources state none, an element takes the reference
  // simulator's own default, 1ps/1ps, which the standard leaves to the tool
  // (LRM 3.14.2.3), so every time the design reports reads as it does there.
  std::string time_scale;
  if (const auto flag = std::ranges::find(options, "--timescale");
      flag != options.end() && std::next(flag) != options.end()) {
    time_scale = std::format("timescale = {}\n", TomlString(*std::next(flag)));
  } else if (const std::set<std::string> stated = TimeScalesStatedIn(files);
             stated.size() == 1) {
    time_scale = std::format("timescale = {}\n", TomlString(*stated.begin()));
  } else if (stated.empty()) {
    time_scale = std::format("timescale = {}\n", TomlString("1ps/1ps"));
  }

  return std::format(
      "[library]\nname = {}\nfiles = {}\nincdir = {}\ndefines = {}\ndpi = {}\n"
      "dpi_defines = {}\ndpi_incdir = {}\n"
      "\n[design]\ntop = [{}]\nparams = {}\n"
      "\n[compile]\n{}single_unit = true\n",
      TomlString(LibraryNameOf(design)), TomlArray(files), TomlArray(incdir),
      TomlArray(defines), TomlArray(native), TomlArray(native_defines),
      TomlArray(native_incdir),
      TomlString(LastOf(compile, "topModule").value_or("")), TomlArray(values),
      time_scale);
}

// The cases `told` lists of one design. A listed case the suite does not have,
// or whose cycle count the suite states as something other than a count, is a
// problem rather than a case.
auto ListedCasesOf(
    const std::string& design, const std::filesystem::path& design_dir,
    const std::filesystem::path& suite, const ToldOfDesign& told,
    std::vector<std::string>& problems) -> std::vector<DesignCase> {
  std::set<std::string> listed = told.cases;
  const YAML::Node descriptor =
      YAML::LoadFile((design_dir / "descriptor.yaml").string());
  const YAML::Node execute = Section(descriptor, "execute");
  // A design that names no configuration has one, which the suite calls this.
  std::map<std::string, YAML::Node> configurations;
  if (const YAML::Node stated = Section(descriptor, "configurations");
      stated.IsMap()) {
    for (const auto& entry : stated) {
      configurations.emplace(entry.first.as<std::string>(), entry.second);
    }
  } else {
    configurations.emplace("default", YAML::Node{});
  }

  std::vector<DesignCase> cases;
  for (const auto& [configuration, stated] : configurations) {
    const YAML::Node configured = Section(stated, "execute");
    std::set<std::string> tests;
    for (const YAML::Node& from :
         {Section(execute, "tests"), Section(configured, "tests")}) {
      if (!from.IsMap()) continue;
      for (const auto& entry : from) {
        tests.insert(entry.first.as<std::string>());
      }
    }
    for (const std::string& test : tests) {
      if (listed.erase(std::format("{}:{}", configuration, test)) == 0) {
        continue;
      }
      const Sections run = {
          Section(execute, "common"), Section(Section(execute, "tests"), test),
          Section(configured, "common"),
          Section(Section(configured, "tests"), test)};
      const Sections compile = {
          Section(descriptor, "compile"), Section(stated, "compile")};

      DesignCase chosen{
          .name = std::format("{}:{}:{}", design, configuration, test),
          .declaration = DeclarationOf(
              design, design_dir, suite, compile,
              DefinesOf(design, compile, told, problems)),
          .files = {},
          .arguments = ListOf(run, "args"),
          .check = std::nullopt,
          .cycles = std::nullopt,
          .options = told.options,
          .build_options = told.build_options};
      for (const std::string& file : ListOf(run, "files")) {
        chosen.files.push_back(design_dir / file);
      }
      if (const auto hook = LastOf(run, "postHook")) {
        chosen.check = std::vector{(design_dir / *hook).string()};
      }
      if (const auto written = LastOf(run, "expectedCycles")) {
        const std::optional<std::uint64_t> count =
            conformance::framework::ReadDecimal(*written);
        if (!count) {
          problems.push_back(
              std::format(
                  "the suite states '{}' as the cycles '{}' runs, which is not "
                  "a count",
                  *written, chosen.name));
          continue;
        }
        // The count is what one simulator reached, and an order of processes
        // the standard leaves open (IEEE 1800-2023 4.7) moves where a run ends
        // by a clock.
        chosen.cycles = CycleRange{
            .fewest = std::max<std::uint64_t>(*count, 1) - 1,
            .most = std::min(
                        *count, std::numeric_limits<std::uint64_t>::max() - 1) +
                    1};
      }
      cases.push_back(std::move(chosen));
    }
  }
  for (const std::string& missing : listed) {
    problems.push_back(
        std::format(
            "a case '{}' is listed for '{}', which the suite does not have",
            missing, design));
  }
  return cases;
}

// Where `relative`, a path under the inputs `root` names, really is, so a
// path a diagnostic or a declaration names is one that outlives this run; and
// with it the directory `root` names, which is that path with `relative` taken
// off its end.
struct Located {
  std::filesystem::path path;
  std::filesystem::path root;
};

auto Locate(
    const bazel::tools::cpp::runfiles::Runfiles& runfiles,
    const std::string& root, const std::filesystem::path& relative)
    -> std::optional<Located> {
  // A case may name a file beside its own directory, so `..` is taken out
  // before what is left is counted off the real path.
  const std::filesystem::path within = relative.lexically_normal();
  std::error_code missing;
  const std::filesystem::path path = std::filesystem::canonical(
      runfiles.Rlocation(std::format("{}/{}", root, within.string())), missing);
  if (missing) return std::nullopt;
  std::filesystem::path base = path;
  for (auto part = within.begin(); part != within.end(); ++part) {
    base = base.parent_path();
  }
  return Located{.path = path, .root = base};
}

// Where a description names an input of this run by its whole path, the
// repository the input is of at its head; nothing where the run does not have
// it.
auto LocateInput(
    const bazel::tools::cpp::runfiles::Runfiles& runfiles,
    const std::string& named) -> std::optional<std::filesystem::path> {
  const std::size_t slash = named.find('/');
  if (slash == std::string::npos) return std::nullopt;
  const auto located =
      Locate(runfiles, named.substr(0, slash), named.substr(slash + 1));
  if (!located) return std::nullopt;
  return located->path;
}

// The cases `tests/external_designs.yaml` lists of the designs the benchmark
// suite holds. A design of the suite it lists no case of would be left out of
// every run with nothing saying so, and a design it names that the suite does
// not hold names nothing, so each is a problem of the run's inputs.
auto BenchmarkSuiteCases(
    const bazel::tools::cpp::runfiles::Runfiles& runfiles,
    std::vector<std::string>& problems) -> std::vector<DesignCase> {
  std::map<std::string, ToldOfDesign> told;
  for (const auto& entry : YAML::LoadFile(
           runfiles.Rlocation("_main/tests/external_designs.yaml"))) {
    const auto design = entry.first.as<std::string>();
    told.emplace(design, ReadTold(design, entry.second, problems));
  }
  const auto located = Locate(runfiles, "rtlmeter", "rtl/__rtlmeter_utils.sv");
  if (!located) {
    problems.emplace_back("the benchmark suite is not among this run's inputs");
    return {};
  }
  const std::filesystem::path& suite = located->root;
  std::set<std::filesystem::path> design_dirs;
  for (const auto& entry :
       std::filesystem::directory_iterator(suite / "designs")) {
    if (std::filesystem::exists(entry.path() / "descriptor.yaml")) {
      design_dirs.insert(entry.path());
    }
  }
  std::vector<DesignCase> cases;
  for (const std::filesystem::path& dir : design_dirs) {
    const std::string design = dir.filename().string();
    const auto of_design = told.find(design);
    if (of_design == told.end() || of_design->second.cases.empty()) {
      problems.push_back(
          std::format(
              "no case is listed for '{}', a design of the suite", design));
    } else {
      std::ranges::move(
          ListedCasesOf(design, dir, suite, of_design->second, problems),
          std::back_inserter(cases));
    }
    told.erase(design);
  }
  for (const std::string& design : std::views::keys(told)) {
    problems.push_back(
        std::format(
            "'{}' is described, which is not a design of the suite", design));
  }
  return cases;
}

// The cases of one suite `tests/external_design_suites.yaml` describes, as
// Lyra is told of them. Where the description names an input this run does
// not have, or cannot be read as it says, a problem says so and the cases it
// reaches are left out.
auto DescribedSuiteCases(
    const bazel::tools::cpp::runfiles::Runfiles& runfiles,
    const std::string& suite, const YAML::Node& described,
    std::vector<std::string>& problems) -> std::vector<DesignCase> {
  const std::string cases_in = LastOf({described}, "cases_in").value_or("");
  std::string dependencies;
  if (const YAML::Node supported = Section(described, "dependencies");
      supported.IsMap()) {
    for (const auto& library : supported) {
      dependencies += std::format(
          "{} = {{ version = {} }}\n", library.first.as<std::string>(),
          TomlString(library.second.as<std::string>()));
    }
  }
  std::string compile;
  if (const auto scale = LastOf({described}, "timescale")) {
    compile += std::format("timescale = {}\n", TomlString(*scale));
  }
  if (const YAML::Node single = Section(described, "single_unit");
      single.IsDefined() && single.as<bool>()) {
    compile += "single_unit = true\n";
  }

  std::vector<DesignCase> cases;
  for (const YAML::Node& entry : Section(described, "cases")) {
    const Sections both = {described, entry};
    const std::string dir_name = LastOf({entry}, "dir").value_or("");
    const std::vector<std::string> own = ListOf({entry}, "files");
    const auto first = own.empty()
                           ? std::nullopt
                           : Locate(
                                 runfiles, cases_in,
                                 std::filesystem::path(dir_name) / own.front());
    if (!first) {
      problems.push_back(
          std::format(
              "'{}' names the case '{}', whose first file is not among this "
              "run's inputs",
              suite, dir_name));
      continue;
    }
    const std::filesystem::path dir = first->root / dir_name;
    std::vector<std::string> files;
    for (const std::string& file : own) {
      files.push_back((dir / file).lexically_normal().string());
    }
    std::vector<std::string> incdir = {dir.string()};
    for (const std::string& path : ListOf({entry}, "incdir")) {
      incdir.push_back((dir / path).lexically_normal().string());
    }
    // What a case names no top for is elaborated from every module nothing
    // instantiates.
    std::string design;
    if (const std::vector<std::string> top = ListOf({entry}, "top");
        !top.empty()) {
      design = std::format(
          "\n[design]\ntop = {}\nparams = {}\n", TomlArray(top),
          TomlArray(ListOf({entry}, "params")));
    }
    const std::string declaration = std::format(
        "[library]\nname = {}\nfiles = {}\nincdir = {}\ndefines = {}\n"
        "\n[dependencies]\n{}{}\n[compile]\n{}",
        TomlString(LibraryNameOf(std::format("{}_{}", suite, dir_name))),
        TomlArray(files), TomlArray(incdir), TomlArray(ListOf(both, "defines")),
        dependencies, design, compile);

    // What a run reads from the directory it starts in.
    std::vector<std::filesystem::path> reads;
    for (const std::string& named : ListOf({entry}, "reads")) {
      if (auto located = LocateInput(runfiles, named)) {
        reads.push_back(*std::move(located));
      } else {
        problems.push_back(
            std::format(
                "a run of '{}' reads '{}', which is not among this run's "
                "inputs",
                suite, named));
      }
    }

    // A case's own check replaces the suite's; the program it names is an
    // input of this run.
    const YAML::Node check_node = Section(entry, "check").IsSequence()
                                      ? Section(entry, "check")
                                      : Section(described, "check");
    std::optional<std::vector<std::string>> check;
    if (check_node.IsSequence()) {
      std::vector<std::string> command;
      for (const YAML::Node& word : check_node) {
        command.push_back(word.as<std::string>());
      }
      const std::string program = command.empty() ? "" : command.front();
      const auto located = LocateInput(runfiles, program);
      if (!located) {
        problems.push_back(
            std::format(
                "'{}' checks a run with '{}', which is not among this run's "
                "inputs",
                suite, program));
        continue;
      }
      command.front() = located->string();
      check = std::move(command);
    }

    // A case that names no runs makes one, handed nothing of its own.
    std::map<std::string, std::vector<std::string>> runs;
    if (const YAML::Node named = Section(entry, "runs"); named.IsMap()) {
      for (const auto& run : named) {
        std::vector<std::string>& handed = runs[run.first.as<std::string>()];
        for (const YAML::Node& argument : run.second) {
          handed.push_back(argument.as<std::string>());
        }
      }
    } else {
      runs.emplace("default", std::vector<std::string>{});
    }
    for (const auto& [run, handed] : runs) {
      std::vector<std::string> arguments = ListOf({described}, "arguments");
      std::ranges::copy(handed, std::back_inserter(arguments));
      cases.push_back(
          DesignCase{
              .name = std::format("{}:{}:{}", suite, dir_name, run),
              .declaration = declaration,
              .files = reads,
              .arguments = std::move(arguments),
              .check = check,
              .cycles = std::nullopt,
              .options = {},
              .build_options = {}});
    }
  }
  return cases;
}

}  // namespace

auto NameOf(DesignStep step) -> std::string_view {
  switch (step) {
    case DesignStep::kBuild:
      return "build";
    case DesignStep::kRun:
      return "run";
    case DesignStep::kCheck:
      return "check";
  }
  std::unreachable();
}

auto LoadDesignCorpus(const bazel::tools::cpp::runfiles::Runfiles& runfiles)
    -> DesignCorpus {
  DesignCorpus corpus;
  corpus.cases = BenchmarkSuiteCases(runfiles, corpus.problems);
  const YAML::Node suites = YAML::LoadFile(
      runfiles.Rlocation("_main/tests/external_design_suites.yaml"));
  for (const auto& suite : suites) {
    std::ranges::move(
        DescribedSuiteCases(
            runfiles, suite.first.as<std::string>(), suite.second,
            corpus.problems),
        std::back_inserter(corpus.cases));
  }

  const YAML::Node record = YAML::LoadFile(
      runfiles.Rlocation("_main/tests/paths/llvm.external_designs.yaml"));
  for (const auto& entry : record) {
    const auto name = entry.first.as<std::string>();
    const auto at = StepNamed(LastOf({entry.second}, "stops").value_or(""));
    if (!at) {
      corpus.problems.push_back(
          std::format("the record of '{}' names no step it stops at", name));
      continue;
    }
    const auto is_named = [&](const DesignCase& design) {
      return design.name == name;
    };
    if (std::ranges::none_of(corpus.cases, is_named)) {
      corpus.problems.push_back(
          std::format("the record names '{}', which is not a case", name));
      continue;
    }
    corpus.recorded.emplace(
        name,
        DesignStop{
            .at = *at, .said = LastOf({entry.second}, "says").value_or("")});
  }
  return corpus;
}

auto CycleCountOutside(
    const std::filesystem::path& run, const CycleRange& allowed)
    -> std::optional<std::string> {
  std::ifstream in(run / kCyclesFile);
  const std::optional<std::uint64_t> cycles =
      conformance::framework::ReadDecimal(
          std::string(std::istreambuf_iterator<char>(in), {}));
  if (!cycles) {
    return std::format(
        "The run wrote no count of its cycles to {}", kCyclesFile);
  }
  if (*cycles < allowed.fewest || *cycles > allowed.most) {
    return std::format(
        "Simulated {} cycles, but expected {} to {}", *cycles, allowed.fewest,
        allowed.most);
  }
  return std::nullopt;
}

auto LayOutDesign(const DesignCase& design, const std::filesystem::path& work)
    -> std::filesystem::path {
  std::ofstream(work / "lyra.toml") << design.declaration;
  const std::filesystem::path run = work / "run";
  std::filesystem::create_directories(run / "_execute");
  for (const std::filesystem::path& file : design.files) {
    std::filesystem::create_symlink(file, run / file.filename());
  }
  return run;
}

}  // namespace lyra::test
