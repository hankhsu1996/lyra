#include "lyra/runtime/fanout.hpp"

#include <algorithm>
#include <cstddef>
#include <iterator>
#include <memory>
#include <utility>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/bound_members.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

void CountValueWritten() {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.connected_values_written;
  }
}

// Whether a waiter run at the occurrence waits on what `own` names, the value
// one name alone is ever kept in.
auto WatchedAtTheOccurrence(const ErasedReference& own) -> bool {
  bool watched = false;
  auto look = [&](const VariablePart&, const WaitMembership& membership) {
    watched = watched || membership.RunsAtTheOccurrence();
  };
  own.ReportsTo()->ForEachEnrolled(
      base::FunctionRef<void(const VariablePart&, WaitMembership&)>(look));
  return watched;
}

// Has what `into` names answer for what `from` held as the current time slot
// began, where that is asked of `from` (LRM 16.5.1).
void CarryPreponed(const ErasedReference& from, const ErasedReference& into) {
  if (!from.ReportsTo()->Sampled()) {
    return;
  }
  into.ArmSampling();
  into.ReportsTo()->AnswerPreponed(from.Preponed(), CurrentRuntime().Now());
}

}  // namespace

Fanout::Fanout(ConnectedName& source)
    : Schedulable(SchedulableKind::kFanout), source_(&source) {
}
Fanout::~Fanout() = default;

void Fanout::Add(ConnectedName& target) {
  targets_.push_back(&target);
  unshared_.push_back(&target);
}

// What a target is given can run a waiter of foreign code, which can change the
// source, so the source is listened to from before the first is given.
void Fanout::GiveFirst(RuntimeEffects& effects, ConnectedName& target) {
  SettleWhatIsWritten();
  target.driver(effects, source_->reference->storage);
  // A name sampled from before time zero has a default of its own then (LRM
  // 16.5.1), whatever the source's is.
  if (!ActedOn(target) && !target.object->Own().ReportsTo()->Sampled()) {
    Share(target);
  }
}

void Fanout::EndTurn() {
  unshared_.clear();
  std::ranges::copy_if(
      targets_, std::back_inserter(unshared_), &ConnectedName::unshared);
  SettleWhatIsWritten();
}

// What a target is given can run a waiter of foreign code, which can act on any
// other, so one may join those kept apart while they are given. It joins at
// their end holding what it showed, and is given with them.
auto Fanout::RunQueued(RuntimeEffects& effects) -> bool {
  std::size_t given = 0;
  while (given < unshared_.size()) {
    CountValueWritten();
    unshared_[given]->driver(effects, source_->reference->storage);
    ++given;
  }
  if (writes_shared_value_) {
    CountValueWritten();
    shared_value_->Set(source_->reference->storage);
  }
  // With no target apart, and a source that never goes back, nothing is left
  // to return.
  if (!unshared_.empty() || !source_->pinned) {
    ShareAgain(effects.Now());
  }
  return false;
}

void Fanout::ShareAgain(SimTime now) {
  for (ConnectedName* const target : unshared_) {
    if (MayShareAgain(*target, now)) {
      Share(*target);
    }
  }
  std::erase_if(
      unshared_, [](const ConnectedName* target) { return !target->unshared; });
  // A source some drive gives is asked at the end of that drive's update.
  if (source_->source == nullptr && source_->unshared &&
      MayShareAgain(*source_, now)) {
    source_->unshared = false;
  }
  LeaveSharedValue();
  SettleWhatIsWritten();
}

auto Fanout::ActedOn(ConnectedName& name) -> bool {
  return name.pinned || name.object->OverridesWrites() ||
         WatchedAtTheOccurrence(name.object->Own());
}

void Fanout::Unshare(ConnectedName& name) {
  name.equal_since.reset();
  name.remaining_skips = name.skips;
  if (name.unshared) {
    return;
  }
  name.unshared = true;
  const ErasedReference left = *name.reference;
  if (name.fanout != nullptr) {
    Fanout& gives = *name.fanout;
    const bool read_with_it =
        std::ranges::any_of(gives.targets_, [&](const ConnectedName* target) {
          return !target->unshared &&
                 target->reference->storage == left.storage;
        });
    if (read_with_it) {
      gives.FillSharedValue(left);
      gives.MoveSharers(left, gives.shared_value_->Reference());
      gives.SettleWhatIsWritten();
    }
  }
  if (name.source != nullptr) {
    // Nothing waits on the value before it holds what the name showed, so
    // nobody is told of a change nobody could see.
    const ErasedReference& own = name.object->Own();
    CarryPreponed(left, own);
    name.driver(CurrentRuntime(), left.storage);
    own.ReportsTo()->ForgetWhenChanged();
    CurrentRuntime().Bound().MoveTo({left.member}, left, own);
    Fanout& given_by = *name.source->fanout;
    given_by.unshared_.push_back(&name);
    given_by.SettleWhatIsWritten();
  }
}

void Fanout::ForEachWritten(
    base::FunctionRef<void(const WrittenStorage&)> visit) const {
  if (writes_shared_value_) {
    visit(shared_value_->Reference().WrittenTo());
  }
  for (const ConnectedName* target : unshared_) {
    visit(target->object->Own().WrittenTo());
  }
}

// The targets kept together are all kept in one place, so the first says where.
auto Fanout::SharedValueInUse() const -> bool {
  if (shared_value_ == nullptr) {
    return false;
  }
  const auto kept_together =
      std::ranges::find(targets_, false, &ConnectedName::unshared);
  return kept_together != targets_.end() &&
         (*kept_together)->reference->storage ==
             shared_value_->Reference().storage;
}

void Fanout::FillSharedValue(const ErasedReference& holding) {
  if (shared_value_ == nullptr) {
    shared_value_ = std::make_unique<SharedValue>(
        targets_.front()->object->MakeSharedValue());
  }
  // Nothing waits on the value before it holds what the names showed, so what
  // fills it is no change of theirs.
  shared_value_->Set(holding.storage);
  shared_value_->Reference().ReportsTo()->ForgetWhenChanged();
  CarryPreponed(holding, shared_value_->Reference());
}

// They leave together, so the waits at the storage left are walked once however
// many names were kept there.
void Fanout::MoveSharers(
    const ErasedReference& left, const ErasedReference& to) const {
  std::vector<ErasedReference*> sharers;
  std::vector<const Fanout*> pending{this};
  while (!pending.empty()) {
    const Fanout& gives = *pending.back();
    pending.pop_back();
    for (const ConnectedName* target : gives.targets_) {
      if (target->unshared || target->reference->storage != left.storage) {
        continue;
      }
      sharers.push_back(target->reference->member);
      if (target->fanout != nullptr) {
        pending.push_back(target->fanout.get());
      }
    }
  }
  CurrentRuntime().Bound().MoveTo(std::move(sharers), left, to);
}

auto Fanout::MayShareAgain(ConnectedName& name, SimTime now) const -> bool {
  if (name.pinned) {
    return false;
  }
  if (name.object->OverridesWrites()) {
    name.equal_since.reset();
    name.remaining_skips = name.skips;
    return false;
  }
  const ErasedReference& own = name.object->Own();
  if (!name.equal_since.has_value()) {
    if (name.object->Type().BitIdentical(
            own.storage, source_->reference->storage)) {
      name.equal_since = now;
    }
    return false;
  }
  if (*name.equal_since == now) {
    return false;
  }
  if (name.remaining_skips > 1) {
    --name.remaining_skips;
    return false;
  }
  // Looking for a waiter walks every wait on the name, so finding one puts the
  // next look off as a return puts off the next return.
  name.skips *= 2;
  name.remaining_skips = name.skips;
  return !WatchedAtTheOccurrence(own);
}

void Fanout::Share(ConnectedName& target) {
  const ErasedReference& own = target.object->Own();
  const bool in_use = SharedValueInUse();
  if (!in_use && source_->unshared) {
    FillSharedValue(own);
  }
  const ErasedReference shared = in_use || source_->unshared
                                     ? shared_value_->Reference()
                                     : *source_->reference;
  // What a waiter did while the targets were given can have changed either.
  if (!target.object->Type().BitIdentical(own.storage, shared.storage)) {
    target.equal_since.reset();
    return;
  }
  CarryPreponed(own, shared);
  CurrentRuntime().Bound().MoveTo({target.reference->member}, own, shared);
  target.unshared = false;
}

void Fanout::LeaveSharedValue() {
  if (source_->unshared || !SharedValueInUse()) {
    return;
  }
  const ErasedReference shared = shared_value_->Reference();
  const ErasedReference to = *source_->reference;
  if (!targets_.front()->object->Type().BitIdentical(
          shared.storage, to.storage)) {
    return;
  }
  CarryPreponed(shared, to);
  MoveSharers(shared, to);
}

// The source is watched through its own reference, so what is told of its
// changes follows it wherever it is kept.
void Fanout::SettleWhatIsWritten() {
  writes_shared_value_ = SharedValueInUse();
  if (unshared_.empty() && !writes_shared_value_) {
    membership_.Unlink();
    return;
  }
  if (membership_.Linked()) {
    return;
  }
  const ErasedReference& source = *source_->reference;
  Trigger watched = Trigger::OfWhole(WatchedPlace{source.ReportsTo()});
  watched.through = &source;
  watched.part.path = source.path;
  EnrolOnPlace(membership_, Observer(this), WritesTold::kEach, watched);
}

}  // namespace lyra::runtime
