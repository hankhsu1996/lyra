#include "lyra/runtime/observation.hpp"

#include <memory>
#include <optional>
#include <utility>

#include "lyra/runtime/scope_exit.hpp"
#include "lyra/value/array_report.hpp"

namespace lyra::runtime {

ArmedObservation::ArmedObservation(
    OwnedClosure<support::WatchSignature> watch,
    std::optional<OwnedClosure<support::ConditionSignature>> condition,
    Reader reader)
    : watch_(std::move(watch)),
      condition_(std::move(condition)),
      reader_(reader) {
}

ArmedObservation::~ArmedObservation() = default;

auto ArmedObservation::Watch(bool arming) -> bool {
  switch (reader_) {
    case Reader::kTheDesign:
      return watch_(arming);
    case Reader::kTheTool: {
      const value::ArrayReportListener listening =
          value::ListenForArrayReports(nullptr);
      const ScopeExit listen_again(
          [&] { value::ListenForArrayReports(listening); });
      return watch_(arming);
    }
  }
  std::unreachable();
}

Observation::Observation() = default;
Observation::Observation(const Observation&) = default;
auto Observation::operator=(const Observation&) -> Observation& = default;
Observation::Observation(Observation&&) noexcept = default;
auto Observation::operator=(Observation&&) noexcept -> Observation& = default;
Observation::~Observation() = default;

auto Observation::OnReaching() -> Observation {
  return Observation{};
}

auto Observation::OfWatch(OwnedClosure<support::WatchSignature> watch)
    -> Observation {
  return Observation{std::make_shared<ArmedObservation>(
      std::move(watch), std::nullopt, ArmedObservation::Reader::kTheDesign)};
}

auto Observation::OfWatchQualified(
    OwnedClosure<support::WatchSignature> watch,
    OwnedClosure<support::ConditionSignature> condition) -> Observation {
  return Observation{std::make_shared<ArmedObservation>(
      std::move(watch), std::move(condition),
      ArmedObservation::Reader::kTheDesign)};
}

auto Observation::OfPart(OwnedClosure<support::WatchSignature> watch)
    -> Observation {
  return Observation{std::make_shared<ArmedObservation>(
      std::move(watch), std::nullopt, ArmedObservation::Reader::kTheTool)};
}

void Observation::Arm() const {
  if (held_ != nullptr) {
    held_->Arm();
  }
}

void Observation::Disarm() const {
  if (held_ != nullptr) {
    held_->Disarm();
  }
}

auto Observation::Fires() const -> bool {
  return held_ == nullptr || held_->Fires();
}

auto Observation::QualifierHolds() const -> bool {
  return held_ == nullptr || held_->QualifierHolds();
}

Observation::Observation(std::shared_ptr<ArmedObservation> held)
    : held_(std::move(held)) {
}

}  // namespace lyra::runtime
