// Looks for classes that `randomize()` does not draw as their constraints ask,
// among the classes that a run of numbers stands for. Each one that draws
// wrongly is cut down for as long as it still draws wrongly the same way, and
// what was found is printed by what the classes have in common -- the kinds of
// constraint in them, or what a program that did not run said -- the commonest
// first with one of each written out.
//
// Which numbers are looked at is the caller's to say, so a run that is meant
// to see something new is given numbers no run was given before.
//
// Exits with 1 where anything was found.
//
// Usage: search_randomize <first number> <how many> <programs at once>

#include <algorithm>
#include <array>
#include <atomic>
#include <charconv>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <filesystem>
#include <format>
#include <functional>
#include <iostream>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <thread>
#include <utility>
#include <variant>
#include <vector>

#include "tests/framework/legal_draws.hpp"
#include "tests/framework/random_class.hpp"
#include "tests/framework/randomize_check.hpp"
#include "tools/cpp/runfiles/runfiles.h"

using bazel::tools::cpp::runfiles::Runfiles;
using lyra::test::DidNotRun;
using lyra::test::Disagreement;
using lyra::test::Finding;
using lyra::test::kClassesAProgram;
using lyra::test::RandomClass;

namespace {

auto NumberIn(std::string_view text) -> std::optional<std::uint64_t> {
  std::uint64_t number = 0;
  const auto [end, error] = std::from_chars(text.begin(), text.end(), number);
  if (error != std::errc{} || end != text.end()) {
    return std::nullopt;
  }
  return number;
}

// Does `work` for each of 0 to `count`, `width` of them at once.
void ForEach(
    std::size_t count, std::size_t width,
    const std::function<void(std::size_t)>& work) {
  std::atomic<std::size_t> next = 0;
  std::vector<std::jthread> threads;
  for (std::size_t n = 0; n < width; ++n) {
    threads.emplace_back([&] {
      for (std::size_t at = next++; at < count; at = next++) {
        work(at);
      }
    });
  }
}

struct Found {
  std::uint64_t number = 0;
  RandomClass drawn;
  std::variant<DidNotRun, Disagreement> what;
};

auto Search(
    const std::filesystem::path& lyra, std::uint64_t first, std::size_t count,
    std::size_t width) -> std::vector<Found> {
  const std::size_t programs =
      (count + kClassesAProgram - 1) / kClassesAProgram;
  std::vector<std::vector<Found>> by_program(programs);
  ForEach(programs, width, [&](std::size_t program) {
    const std::size_t from = program * kClassesAProgram;
    const std::size_t to = std::min(from + kClassesAProgram, count);
    std::vector<RandomClass> classes;
    for (std::size_t n = from; n < to; ++n) {
      classes.push_back(lyra::test::RandomClassOf(first + n));
    }
    const std::vector<Finding> findings =
        lyra::test::CheckRandomize(lyra, classes);
    for (std::size_t n = 0; n < findings.size(); ++n) {
      if (findings[n]) {
        by_program[program].push_back(
            {.number = first + from + n,
             .drawn = classes[n],
             .what = *findings[n]});
      }
    }
  });
  std::vector<Found> all;
  for (std::vector<Found>& of_program : by_program) {
    std::ranges::move(of_program, std::back_inserter(all));
  }
  // One whose program did not run stays as it was drawn: what the program said
  // is of that class, and one that never ends takes all its time at every step.
  ForEach(all.size(), width, [&](std::size_t n) {
    if (const auto* disagreement = std::get_if<Disagreement>(&all[n].what)) {
      all[n].drawn =
          lyra::test::Shrink(lyra, std::move(all[n].drawn), *disagreement);
    }
  });
  return all;
}

void Report(const std::vector<Found>& all) {
  std::map<std::string, std::vector<const Found*>> alike;
  for (const Found& one : all) {
    const auto* stopped = std::get_if<DidNotRun>(&one.what);
    alike[std::format(
              "{}: {}", NameOf(one.what),
              stopped != nullptr ? stopped->said : KindsOf(one.drawn))]
        .push_back(&one);
  }
  std::vector<std::pair<std::string, std::vector<const Found*>>> commonest(
      alike.begin(), alike.end());
  std::ranges::stable_sort(
      commonest, std::ranges::greater{},
      [](const auto& kind) { return kind.second.size(); });
  for (const auto& [kind, found] : commonest) {
    const Found& least = *std::ranges::min(found, {}, [](const Found* one) {
      return std::pair{
          one->drawn.constraints.size(), AssignmentBits(one->drawn)};
    });
    std::cout << std::format(
        "{} found: {}\n  such as number {}\n", found.size(), kind,
        least.number);
    std::cout << TextOf(least.drawn, std::format("C{}", least.number)) << "\n";
  }
}

}  // namespace

auto main(int argc, char** argv) -> int {
  const std::span<char* const> args{argv, static_cast<std::size_t>(argc)};
  std::array<std::uint64_t, 3> asked{};
  bool understood = args.size() == asked.size() + 1;
  for (std::size_t n = 0; understood && n < asked.size(); ++n) {
    const std::optional<std::uint64_t> number = NumberIn(args[n + 1]);
    understood = number.has_value();
    asked.at(n) = number.value_or(0);
  }
  const auto [first, count, width] = asked;
  if (!understood || width == 0) {
    std::cerr << "usage: search_randomize <first number> <how many> "
                 "<programs at once>\n";
    return 2;
  }
  // Each Lyra runs in a directory of its own, where a relative path to the
  // files it is told of would name nothing.
  std::string error;
  const std::unique_ptr<Runfiles> runfiles{
      Runfiles::Create(std::filesystem::absolute(args[0]).string(), &error)};
  if (!runfiles) {
    std::cerr << "error: failed to create runfiles: " << error << "\n";
    return 2;
  }
  // Lyra looks for the files it needs beside itself, where a program Bazel
  // built to be run by another has none, so it is told where this one's are.
  for (const auto& [name, value] : runfiles->EnvVars()) {
    if (setenv(name.c_str(), value.c_str(), 1) != 0) {
      std::cerr << std::format("error: failed to set {}\n", name);
      return 2;
    }
  }
  const std::vector<Found> found =
      Search(runfiles->Rlocation("_main/lyra_unstamped"), first, count, width);
  Report(found);
  const auto not_run = std::ranges::count_if(found, [](const Found& one) {
    return std::holds_alternative<DidNotRun>(one.what);
  });
  std::cout << std::format(
      "Of {} classes from number {}, {} did not run and {} are not drawn as "
      "their constraints ask\n",
      count, first, not_run, std::ssize(found) - not_run);
  return found.empty() ? 0 : 1;
}
