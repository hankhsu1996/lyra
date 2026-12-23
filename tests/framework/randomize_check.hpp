#pragma once

#include <cstddef>
#include <filesystem>
#include <optional>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "tests/framework/legal_draws.hpp"
#include "tests/framework/random_class.hpp"

namespace lyra::test {

// The program holding the class did not run to its end: it did not build, or
// stopped, or never ended, and what it said.
struct DidNotRun {
  std::string said;
};

// What was found of one class: that it did not run, or how what it drew
// disagrees with its constraints; nothing where it agrees.
using Finding = std::optional<std::variant<DidNotRun, Disagreement>>;

// A finding in words, one line, the same for every class it is found of but
// for what a program that did not run said.
auto NameOf(const std::variant<DidNotRun, Disagreement>& found)
    -> std::string_view;

// How many classes one program holds, so that building it is a small part of
// what each costs.
inline constexpr std::size_t kClassesAProgram = 30;

// Runs `classes` in one program Lyra builds, and answers what is found of each
// in their order. Where the program does not run to its end, each half of the
// classes is run by itself, down to the one that stops it.
auto CheckRandomize(
    const std::filesystem::path& lyra, const std::vector<RandomClass>& classes)
    -> std::vector<Finding>;

// `drawn` with one thing after another left out, for as long as what is left
// still disagrees with its constraints the same way.
auto Shrink(
    const std::filesystem::path& lyra, RandomClass drawn,
    Disagreement disagreement) -> RandomClass;

}  // namespace lyra::test
