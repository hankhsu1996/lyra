#include "lyra/runtime/joined_reactions.hpp"

#include <algorithm>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/net.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/reaction_order.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/scope_holder.hpp"
#include "lyra/runtime/trigger.hpp"

namespace lyra::runtime {

JoinedReactions::JoinedReactions(Runtime& runtime) : runtime_(&runtime) {
}

auto JoinedReactions::DecidesWhatItWrites(
    const abi::ReactionDefinition& joined, Scope* object) -> bool {
  AccessReport writes = AccessReport::ForWrites();
  writes.ReportAccesses(joined.process->summary, object);
  return std::ranges::all_of(
      writes.Written(), [](const AccessReport::PartOfStorage& write) {
        return std::visit(
            Overloaded{
                [](std::monostate) { return true; },
                [](const Observable*) { return true; },
                [&](const ConnectableNet* net) {
                  return net->OneDriverDecides(write.part);
                }},
            write.storage);
      });
}

void JoinedReactions::Add(Reaction& joined) {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.reactions_running_several;
  }
  joined_.push_back(&joined);
}

auto JoinedReactions::WritersByPlace() const -> ByPlace {
  ByPlace writers;
  AccessReport writes = AccessReport::ForWrites();
  for (Reaction* const joined : joined_) {
    writes.Clear();
    writes.ReportAccesses(joined->Summary(), joined->Object());
    const auto writes_place = [&](const Observable& place) {
      std::vector<Reaction*>& of_place = writers[&place];
      if (of_place.empty() || of_place.back() != joined) {
        of_place.push_back(joined);
      }
    };
    for (const AccessReport::PartOfStorage& write : writes.Written()) {
      std::visit(
          Overloaded{
              [](std::monostate) {},
              [&](const Observable* place) { writes_place(*place); },
              [&](const ConnectableNet* net) {
                auto writes_net = [&](const ConnectableNet& named) {
                  writes_place(named);
                };
                net->ForEachNetSharing(
                    write.part,
                    base::FunctionRef<void(const ConnectableNet&)>(writes_net));
              }},
          write.storage);
    }
  }
  return writers;
}

void JoinedReactions::TakeApartWritersOfWhatMayBeTakenOver() {
  if (joined_.empty()) {
    return;
  }
  auto of_holder = [&](const ScopeHolder& holder) {
    for (const abi::StaticPrefix* const declared :
         ScopeDeclarationsOf(holder).may_be_taken_over.Entries()) {
      const Trigger whole = AccessReport::LeafOf(*declared, InstanceOf(holder));
      if (whole.observable != nullptr) {
        AnotherDecides(
            *whole.observable, RunsApartBecause::kAStatementMayTakeItOver);
      }
    }
  };
  ForEachScopeHolder(
      *runtime_, base::FunctionRef<void(const ScopeHolder&)>(of_holder));
}

void JoinedReactions::TakeApart(Reaction& joined, RunsApartBecause why) {
  if (joined.HasEnded()) {
    return;
  }
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.reactions_taken_apart.at(std::to_underlying(why));
  }
  joined.TakeApart(*runtime_);
}

void JoinedReactions::AllAreAdded() {
  const std::vector<DecidedByAnother> decided =
      std::exchange(decided_before_all_are_added_, std::nullopt)
          .value_or(std::vector<DecidedByAnother>());
  for (const auto& [place, why] : decided) {
    AnotherDecides(*place, why);
  }
  TakeApartWritersOfWhatMayBeTakenOver();
  std::erase_if(
      joined_, [](const Reaction* joined) { return joined->HasEnded(); });
  for (Reaction* const joined : joined_) {
    joined->WaitBeforeItRuns();
  }
  for (Reaction* const joined : ReactionOrder::WaitingWhereTheyWrite(joined_)) {
    TakeApart(*joined, RunsApartBecause::kTheyWriteWhatTheyWaitFor);
  }
}

void JoinedReactions::AnotherDecides(
    const Observable& place, RunsApartBecause why) {
  if (decided_before_all_are_added_.has_value()) {
    decided_before_all_are_added_->push_back({.place = &place, .why = why});
    return;
  }
  if (joined_.empty()) {
    return;
  }
  if (!writers_.has_value()) {
    writers_ = WritersByPlace();
  }
  const auto found = writers_->find(&place);
  if (found == writers_->end()) {
    return;
  }
  for (Reaction* const joined :
       std::exchange(found->second, std::vector<Reaction*>())) {
    TakeApart(*joined, why);
  }
}

}  // namespace lyra::runtime
