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

Observation::Observation(const Observation& other) noexcept
    : Observation(other.held_) {
}

auto Observation::operator=(const Observation& other) noexcept -> Observation& {
  if (this != &other) {
    Release();
    *this = Observation(other.held_);
  }
  return *this;
}

Observation::Observation(Observation&& other) noexcept
    : held_(std::exchange(other.held_, nullptr)) {
}

auto Observation::operator=(Observation&& other) noexcept -> Observation& {
  if (this != &other) {
    Release();
    held_ = std::exchange(other.held_, nullptr);
  }
  return *this;
}

Observation::~Observation() {
  Release();
}

Observation::Observation(std::unique_ptr<ArmedObservation> made) noexcept
    : Observation(made.release()) {
}

Observation::Observation(ArmedObservation* shared) noexcept : held_(shared) {
  if (held_ != nullptr) {
    ++held_->holders_;
  }
}

void Observation::Release() noexcept {
  if (held_ != nullptr) {
    LetGoOf(std::exchange(held_, nullptr));
  }
}

void Observation::LetGoOf(ArmedObservation* share) noexcept {
  if (--share->holders_ == 0) {
    const std::unique_ptr<ArmedObservation> last(share);
  }
}

auto Observation::IntoRaw() && noexcept -> ArmedObservation* {
  return std::exchange(held_, nullptr);
}

auto Observation::FromRaw(ArmedObservation* share) noexcept -> Observation {
  Observation adopted;
  adopted.held_ = share;
  return adopted;
}

auto Observation::OnReaching() -> Observation {
  return Observation{};
}

auto Observation::OfWatch(OwnedClosure<support::WatchSignature> watch)
    -> Observation {
  return Observation{std::make_unique<ArmedObservation>(
      std::move(watch), std::nullopt, ArmedObservation::Reader::kTheDesign)};
}

auto Observation::OfWatchQualified(
    OwnedClosure<support::WatchSignature> watch,
    OwnedClosure<support::ConditionSignature> condition) -> Observation {
  return Observation{std::make_unique<ArmedObservation>(
      std::move(watch), std::move(condition),
      ArmedObservation::Reader::kTheDesign)};
}

auto Observation::OfPart(OwnedClosure<support::WatchSignature> watch)
    -> Observation {
  return Observation{std::make_unique<ArmedObservation>(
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

}  // namespace lyra::runtime
