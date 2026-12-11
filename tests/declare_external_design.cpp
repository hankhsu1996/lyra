// Writes one case of the external design suite into a directory as Lyra is
// told of it, for whatever measures the case outside the test that holds how
// far it gets: its declaration, the directory its run starts in, and a
// `case.json` naming that directory, the options its design is built with, the
// arguments its run is given, the command that checks the run, and the fewest
// and most cycles of its main clock a finished run may simulate, with the file
// in which the run writes them.
//
// Only a case that builds, runs and passes its check is written. What measures
// one is counting the work of a design that works, and a case recorded as
// stopping has no such work to count.
//
// Usage: declare_external_design <case> <directory>

#include <algorithm>
#include <cstddef>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <iterator>
#include <memory>
#include <nlohmann/json.hpp>
#include <span>
#include <string>
#include <vector>

#include "tests/framework/external_design.hpp"
#include "tools/cpp/runfiles/runfiles.h"

using bazel::tools::cpp::runfiles::Runfiles;

auto main(int argc, char** argv) -> int {
  const std::span<char* const> raw_args{argv, static_cast<std::size_t>(argc)};
  const std::vector<std::string> args(raw_args.begin(), raw_args.end());
  if (args.size() != 3) {
    std::cerr << "usage: declare_external_design <case> <directory>\n";
    return 2;
  }
  const std::string& name = args[1];
  const std::filesystem::path work = args[2];

  std::string error;
  const std::unique_ptr<Runfiles> runfiles{Runfiles::Create(args[0], &error)};
  if (!runfiles) {
    std::cerr << "error: failed to create runfiles: " << error << "\n";
    return 1;
  }
  const lyra::test::DesignCorpus corpus =
      lyra::test::LoadDesignCorpus(*runfiles);
  for (const std::string& problem : corpus.problems) {
    std::cerr << "error: " << problem << "\n";
  }
  if (!corpus.problems.empty()) {
    return 1;
  }

  const auto found =
      std::ranges::find(corpus.cases, name, &lyra::test::DesignCase::name);
  if (found == corpus.cases.end()) {
    std::cerr << "error: '" << name
              << "' is no case the external design test runs\n";
    return 1;
  }
  if (const auto recorded = corpus.recorded.find(name);
      recorded != corpus.recorded.end()) {
    std::cerr << "error: '" << name << "' is recorded as stopping at its "
              << lyra::test::NameOf(recorded->second.at) << "\n";
    return 1;
  }

  std::filesystem::create_directories(work);
  const std::filesystem::path run = lyra::test::LayOutDesign(*found, work);
  // What the build is handed: Lyra's own options for the design, then the
  // front end's, as the test hands them.
  std::vector<std::string> options;
  for (const auto* listed : {&corpus.build_options, &corpus.options}) {
    if (const auto of_design = listed->find(found->design_name);
        of_design != listed->end()) {
      std::ranges::copy(of_design->second, std::back_inserter(options));
    }
  }
  const nlohmann::json described = {
      {"name", found->name},
      {"run", run.lexically_relative(work).string()},
      {"options", options},
      {"arguments", found->arguments},
      {"check", found->check ? nlohmann::json(*found->check) : nullptr},
      {"cycles_file", lyra::test::kCyclesFile},
      {"cycles", found->cycles
                     .transform([](const lyra::test::CycleRange& allowed) {
                       return nlohmann::json{
                           {"fewest", allowed.fewest}, {"most", allowed.most}};
                     })
                     .value_or(nullptr)},
  };
  std::ofstream(work / "case.json") << described.dump(2) << "\n";
  return 0;
}
