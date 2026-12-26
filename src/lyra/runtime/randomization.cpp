#include "lyra/runtime/randomization.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/plusargs.hpp"
#include "lyra/runtime/randomize_work.hpp"

namespace lyra::runtime {

RandomizeSettings::RandomizeSettings(std::span<const std::string> plusargs) {
  for (const std::string& argument : plusargs) {
    const std::string_view text(argument);
    if (text == kUniformOnlyOption) {
      uniform_only_ = true;
    }
    if (!text.starts_with(kNodeBudgetOption)) {
      continue;
    }
    const std::string_view given = text.substr(kNodeBudgetOption.size());
    if (const std::optional<std::uint64_t> count = CountOf(given)) {
      node_budget_ = *count;
      unread_node_budget_ = std::nullopt;
    } else {
      unread_node_budget_ = std::string(given);
    }
  }
}

auto RandomizeSettings::WorkOfACall() const -> RandomizeWork {
  constexpr std::size_t kVisitsOfAQuestion = 32;
  constexpr std::size_t kVisitsOfACall = 4 * kVisitsOfAQuestion;
  constexpr std::size_t kMostNodes =
      std::numeric_limits<std::size_t>::max() / kVisitsOfACall;
  const std::size_t nodes =
      std::clamp(node_budget_, kDefaultNodeBudget, kMostNodes);
  return {
      {.nodes = node_budget_, .work = nodes * kVisitsOfAQuestion},
      nodes * kVisitsOfACall};
}

auto RandomVariablePath::Hash::operator()(const RandomVariablePath& path) const
    -> std::size_t {
  constexpr std::size_t kPrime = 0x100000001b3ULL;
  std::size_t h = std::hash<std::uintptr_t>{}(path.declared);
  const auto mix = [&](std::size_t word) { h = (h ^ word) * kPrime; };
  for (const Step& step : path.steps) {
    mix(step.index());
    std::visit(
        Overloaded{
            [&](const Member& member) { mix(member.member); },
            [&](const Element& element) { mix(element.position); },
            [&](const Entry& entry) {
              for (const std::uint64_t word : entry.index) {
                mix(word);
              }
            }},
        step);
  }
  return h;
}

auto RandomPart::Hash::operator()(const RandomPart& part) const -> std::size_t {
  return RandomVariablePath::Hash{}(part.path) ^
         std::hash<RandomizationModes*>{}(part.owner);
}

auto RandomizationModes::RandEnabled(const RandomVariablePath& part) const
    -> bool {
  bool enabled = rand_default_;
  RandomVariablePath around{.declared = part.declared, .steps = {}};
  around.steps.reserve(part.steps.size());
  for (std::size_t depth = 0;; ++depth) {
    if (const auto it = rand_settings_.find(around);
        it != rand_settings_.end()) {
      enabled = it->second;
    }
    if (depth == part.steps.size()) {
      return enabled;
    }
    around.steps.push_back(part.steps[depth]);
  }
}

void RandomizationModes::SetRand(const RandomVariablePath& part, bool on) {
  std::erase_if(rand_settings_, [&](const auto& setting) {
    return setting.first.Within(part);
  });
  rand_settings_.emplace(part, on);
}

void RandomizationModes::SetAllRand(bool on) {
  rand_default_ = on;
  rand_settings_.clear();
}

void RandomizationModes::ForgetFrom(
    const RandomVariablePath& array, std::size_t count) {
  const auto removed = [&](const RandomVariablePath& part) {
    if (!part.Within(array) || part.steps.size() == array.steps.size()) {
      return false;
    }
    const auto* element = std::get_if<RandomVariablePath::Element>(
        &part.steps[array.steps.size()]);
    return element != nullptr && element->position >= count;
  };
  std::erase_if(rand_settings_, [&](const auto& setting) {
    return removed(setting.first);
  });
  std::erase_if(
      cycles_, [&](const auto& cycle) { return removed(cycle.first); });
}

auto RandomizationModes::ConstraintEnabled(const std::string& block) const
    -> bool {
  const auto it = constraint_settings_.find(block);
  return it == constraint_settings_.end() ? constraint_default_ : it->second;
}

void RandomizationModes::SetConstraint(const std::string& block, bool on) {
  constraint_settings_.insert_or_assign(block, on);
}

void RandomizationModes::SetAllConstraints(bool on) {
  constraint_default_ = on;
  constraint_settings_.clear();
}

auto RandomizationModes::CycleOf(
    const RandomVariablePath& part, std::uint64_t width,
    std::optional<std::uint64_t> count) -> ConstraintCycle& {
  return cycles_.try_emplace(part, width, count).first->second;
}

auto StaticRandomizationModes() -> RandomizationModes& {
  static RandomizationModes& modes = *new RandomizationModes();
  return modes;
}

}  // namespace lyra::runtime
