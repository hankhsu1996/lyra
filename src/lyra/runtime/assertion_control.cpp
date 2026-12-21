#include "lyra/runtime/assertion_control.hpp"

#include <cstddef>
#include <cstdint>
#include <format>
#include <map>
#include <new>
#include <string>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/deferred_effects.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/evaluation_attempts.hpp"
#include "lyra/runtime/hierarchy_levels.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/support/assertion_control.hpp"

namespace lyra::runtime {

namespace {

// Whether `control` reaches a statement of `type` at all (LRM 20.11): On, Off
// and Kill reach what checks, and the action controls what acts.
auto Reaches(support::AssertionControlType control, support::AssertionType type)
    -> bool {
  const support::AssertionTypeInfo info = support::InfoOf(type);
  switch (control) {
    case support::AssertionControlType::kLock:
    case support::AssertionControlType::kUnlock:
      return true;
    case support::AssertionControlType::kOn:
    case support::AssertionControlType::kOff:
    case support::AssertionControlType::kKill:
      return info.checks;
    case support::AssertionControlType::kPassOn:
    case support::AssertionControlType::kPassOff:
    case support::AssertionControlType::kFailOn:
    case support::AssertionControlType::kFailOff:
    case support::AssertionControlType::kNonvacuousOn:
    case support::AssertionControlType::kVacuousOff:
      return info.acts;
  }
  throw InternalError("AssertionControl: unknown control type");
}

}  // namespace

AssertionControl::AssertionControl() = default;
AssertionControl::~AssertionControl() = default;

void AssertionControl::Describe(
    std::uint64_t type, std::uint64_t directive,
    base::SourceLocation written_at) {
  type_ = static_cast<support::AssertionType>(type);
  directive_ = directive;
  written_at_ = written_at;
}

void AssertionControl::RegisterIn(RuntimeEffects& effects, Scope* in) {
  effects.AssertionControlsOfTheRun().AddIn(*this, *in);
}

void AssertionControl::Register(RuntimeEffects& effects) {
  effects.AssertionControlsOfTheRun().Add(*this);
}

void AssertionControl::RegisterWithin(
    RuntimeEffects& effects, const CancellationTarget* block) {
  effects.AssertionControlsOfTheRun().AddWithin(*this, *block);
}

void AssertionControl::Watch(EvaluationAttempts& attempts) {
  attempts_ = &attempts;
}

auto AssertionControl::SelectedBy(
    std::uint64_t types, std::uint64_t directives) const -> bool {
  if ((types & static_cast<std::uint64_t>(type_)) == 0) {
    return false;
  }
  return !support::InfoOf(type_).states_directive ||
         (directives & directive_) != 0;
}

void AssertionControl::Apply(support::AssertionControlType control) {
  if (!Reaches(control, type_)) {
    return;
  }
  if (control == support::AssertionControlType::kUnlock) {
    locked_ = false;
    return;
  }
  if (locked_) {
    return;
  }
  const auto set = [&](std::uint64_t bits, bool on) {
    allowed_ = on ? (allowed_ | bits) : (allowed_ & ~bits);
  };
  switch (control) {
    case support::AssertionControlType::kLock:
      locked_ = true;
      return;
    case support::AssertionControlType::kUnlock:
      return;
    case support::AssertionControlType::kOn:
      set(support::kAssertionChecks, true);
      return;
    case support::AssertionControlType::kOff:
      set(support::kAssertionChecks, false);
      return;
    case support::AssertionControlType::kKill:
      set(support::kAssertionChecks, false);
      ++generation_;
      if (attempts_ != nullptr) {
        attempts_->Discard();
      }
      return;
    case support::AssertionControlType::kPassOn:
      set(support::kAssertionPasses, true);
      return;
    case support::AssertionControlType::kPassOff:
      set(support::kAssertionPasses, false);
      return;
    case support::AssertionControlType::kFailOn:
      set(support::kAssertionFails, true);
      return;
    case support::AssertionControlType::kFailOff:
      set(support::kAssertionFails, false);
      return;
    case support::AssertionControlType::kNonvacuousOn:
      set(support::kAssertionPassesNonvacuously, true);
      return;
    case support::AssertionControlType::kVacuousOff:
      set(support::kAssertionPassesVacuously, false);
      return;
  }
  throw InternalError("AssertionControl::Apply: unknown control type");
}

void AssertionControl::SubmitObserved(Coroutine<void> body) const {
  current_runtime().SubmitDeferredObserved(std::move(body), *this);
}

void AssertionControl::SubmitFinal(Coroutine<void> body) const {
  current_runtime().SubmitDeferredFinal(std::move(body), *this);
}

void AssertionControl::RecordCoverage(bool succeeded) {
  ++evaluated_;
  if (succeeded) {
    ++succeeded_;
  }
}

auto AssertionControl::IsImmediateCover() const -> bool {
  const bool cover = directive_ == static_cast<std::uint64_t>(
                                       support::AssertionDirectiveType::kCover);
  switch (type_) {
    case support::AssertionType::kSimpleImmediate:
    case support::AssertionType::kObservedDeferredImmediate:
    case support::AssertionType::kFinalDeferredImmediate:
      return cover;
    case support::AssertionType::kConcurrent:
    case support::AssertionType::kExpect:
    case support::AssertionType::kUnique:
    case support::AssertionType::kUnique0:
    case support::AssertionType::kPriority:
      return false;
  }
  throw InternalError("AssertionControl: unknown assertion type");
}

auto AssertionControl::KeptIn() const -> DeferredEffects* {
  switch (type_) {
    case support::AssertionType::kConcurrent:
    case support::AssertionType::kObservedDeferredImmediate:
      return current_runtime().ObservedEffects();
    case support::AssertionType::kFinalDeferredImmediate:
      return current_runtime().PostponedEffects();
    case support::AssertionType::kUnique:
    case support::AssertionType::kUnique0:
    case support::AssertionType::kPriority:
      return current_runtime().ViolationReportEffects();
    case support::AssertionType::kSimpleImmediate:
    case support::AssertionType::kExpect:
      break;
  }
  throw InternalError(
      "AssertionControl: a simple immediate assertion or an expect runs its "
      "action where it is, and makes nothing in its control");
}

auto AssertionControl::Allocate(std::size_t size, std::size_t alignment)
    -> void* {
  return KeptIn()->Allocate(size, alignment);
}

void AssertionControl::Commit(void* made) const {
  DeferredEffects& kept_in = *KeptIn();
  // LRM 20.11: with checking off nothing new is queued -- no violation report,
  // no pending procedural instance -- so what was just made is ended unqueued.
  if ((allowed_ & support::kAssertionChecks) == 0) {
    const OwnedEffect dropped = kept_in.Take(made);
    return;
  }
  switch (type_) {
    case support::AssertionType::kConcurrent:
      current_runtime().KeepPendingInstance(made, kept_in, *this);
      return;
    case support::AssertionType::kObservedDeferredImmediate:
      current_runtime().KeepDeferredObserved(made, kept_in, *this);
      return;
    case support::AssertionType::kFinalDeferredImmediate:
      current_runtime().KeepDeferredFinal(made, kept_in, *this);
      return;
    case support::AssertionType::kUnique:
    case support::AssertionType::kUnique0:
    case support::AssertionType::kPriority:
      current_runtime().KeepViolationReport(made, kept_in, *this);
      return;
    case support::AssertionType::kSimpleImmediate:
    case support::AssertionType::kExpect:
      break;
  }
  throw InternalError(
      "AssertionControl::Commit: a simple immediate assertion or an expect "
      "runs its action where it is, and makes nothing in its control");
}

void AssertionControls::AddIn(AssertionControl& control, const Scope& in) {
  registered_.push_back({.control = &control, .holder = &in});
  // A scope named is the first level (LRM 20.11, 21.7.1.2), and each instance
  // between it and `in`, `in` included, is one more.
  std::int64_t levels = 0;
  for (const Scope* at = &in; at != nullptr; at = at->Parent()) {
    under_[at].push_back({.control = &control, .levels = levels});
    if (CountsAsLevel(*at)) ++levels;
  }
}

void AssertionControls::Add(AssertionControl& control) {
  registered_.push_back({.control = &control, .holder = nullptr});
}

void AssertionControls::AddWithin(
    AssertionControl& control, const CancellationTarget& block) {
  by_block_[&block].push_back(&control);
}

void AssertionControls::ApplyToDesign(
    Scope& root, support::AssertionControlType control, std::uint64_t types,
    std::uint64_t directives, std::int64_t levels) {
  for (const Registered& each : registered_) {
    if (each.holder == nullptr && each.control->SelectedBy(types, directives)) {
      each.control->Apply(control);
    }
  }
  // A top's own scope is the outermost the design declares: the root above the
  // tops is no instance of it (LRM 23.3.1).
  root.ForEachChild([&](const Scope& top) {
    ApplyToScope(top, control, types, directives, levels);
  });
}

void AssertionControls::ApplyToScope(
    const Scope& scope, support::AssertionControlType control,
    std::uint64_t types, std::uint64_t directives, std::int64_t levels) {
  const auto found = under_.find(&scope);
  if (found == under_.end()) return;
  const std::int64_t allowed = LevelsNamed(levels);
  for (const Below& below : found->second) {
    if (below.levels < allowed &&
        below.control->SelectedBy(types, directives)) {
      below.control->Apply(control);
    }
  }
}

void AssertionControls::ApplyToBlock(
    const CancellationTarget& block, support::AssertionControlType control,
    std::uint64_t types, std::uint64_t directives) {
  if (const auto found = by_block_.find(&block); found != by_block_.end()) {
    ApplyEach(found->second, control, types, directives);
  }
}

auto AssertionControls::CoverReport() const -> std::vector<std::string> {
  struct Goal {
    const Registered* registered;
    std::string place;
  };
  std::vector<Goal> goals;
  std::map<std::pair<const Scope*, std::string>, std::size_t> sharing;
  for (const Registered& each : registered_) {
    if (!each.control->IsImmediateCover()) continue;
    std::string place = SourceLocationText(each.control->WrittenAt());
    ++sharing[{each.holder, place}];
    goals.push_back({.registered = &each, .place = std::move(place)});
  }

  std::vector<std::string> lines;
  lines.reserve(goals.size());
  std::map<std::pair<const Scope*, std::string>, std::size_t> numbered;
  for (const Goal& goal : goals) {
    const Registered& each = *goal.registered;
    const std::pair key{each.holder, goal.place};
    const std::size_t shared = sharing.at(key);
    const std::size_t number = ++numbered[key];
    lines.push_back(
        std::format(
            "{}: cover{}{} evaluated {}, succeeded {}", goal.place,
            shared > 1 ? std::format(" {} of {}", number, shared) : "",
            each.holder != nullptr
                ? std::format(
                      " in '{}'", each.holder->HierarchicalPath().View())
                : "",
            each.control->Evaluated(), each.control->Succeeded()));
  }
  return lines;
}

void AssertionControls::ApplyEach(
    const std::vector<AssertionControl*>& controls,
    support::AssertionControlType control, std::uint64_t types,
    std::uint64_t directives) {
  for (AssertionControl* each : controls) {
    if (each->SelectedBy(types, directives)) {
      each->Apply(control);
    }
  }
}

}  // namespace lyra::runtime

auto operator new(std::size_t size, lyra::runtime::AssertionControl* control)
    -> void* {
  return control->Allocate(size, __STDCPP_DEFAULT_NEW_ALIGNMENT__);
}

auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::AssertionControl* control) -> void* {
  return control->Allocate(size, static_cast<std::size_t>(alignment));
}
