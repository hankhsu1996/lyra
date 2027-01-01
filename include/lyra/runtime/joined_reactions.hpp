#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <unordered_map>
#include <utility>
#include <vector>

namespace lyra::abi {
struct ReactionDefinition;
}  // namespace lyra::abi

namespace lyra::runtime {

class Observable;
class Reaction;
class Runtime;
class Scope;

// Why processes the compiler had run as one run each by itself on some object.
enum class RunsApartBecause : std::uint8_t {
  // Another driver reaches a net one of them drives.
  kAnotherDrivesTheirNet,
  // One of them writes, under another name, what they wait for.
  kTheyWriteWhatTheyWaitFor,
  // A statement of the design may force a value one of them writes, or assign
  // it by a procedural `assign`.
  kAStatementMayTakeItOver,
  // Foreign code puts a value where one of them writes.
  kForeignCodeDecides,
  // Something runs inside a change of a value one of them writes.
  kSomethingRunsAtTheChange,
};
inline constexpr std::size_t kRunsApartCount =
    std::to_underlying(RunsApartBecause::kSomethingRunsAtTheChange) + 1;

// The reactions that each run several processes of the source as one. Such a
// reaction waits for nothing its own processes write by the name they write it
// under. Which names are one storage is settled only once the design is built
// -- by net ports, an alias and `ref` ports (LRM 23.3.3.7, 10.11, 23.3.3.2) --
// so one whose own write reaches its own wait is found then, before anything
// runs, and its processes run each by itself on that object and wake each
// other, as the source writes them. So are those writing a value the scope
// declaring it says a statement of the design may take over (LRM 10.6).
//
// The rest run as one while nobody else decides one of the values they write,
// or runs inside a change of one. From the moment somebody does -- a value put
// through the VPI (LRM 38.34), a callback or a covergroup's sampling at the
// change itself (LRM 38.36.1, 19.3) -- the processes run each by itself on that
// object, for the rest of the run.
//
// So whoever is about to do so says it here first. An initializer may do so
// before any process is created (LRM 6.8), and what it said is answered once
// they all are. What each reaction writes is stated by its definition, so which
// one writes a place is worked out from those the first time anybody asks, and
// a run in which nobody does keeps nothing but the reactions.
class JoinedReactions {
 public:
  explicit JoinedReactions(Runtime& runtime);

  // Whether each value `joined` writes on `object` is decided by it alone as
  // the design has resolved: a net another driver reaches is not (LRM 6.6).
  [[nodiscard]] static auto DecidesWhatItWrites(
      const abi::ReactionDefinition& joined, Scope* object) -> bool;

  void Add(Reaction& joined);

  // Every process of the design is created and none has run, so what each
  // reaction waits for and what its writes reach is settled.
  void AllAreAdded();

  // Somebody else is about to decide what `place` holds, or to run inside a
  // change of it, as `why` says.
  void AnotherDecides(const Observable& place, RunsApartBecause why);

 private:
  using ByPlace = std::unordered_map<const Observable*, std::vector<Reaction*>>;
  struct DecidedByAnother {
    const Observable* place = nullptr;
    RunsApartBecause why{};
  };

  [[nodiscard]] auto WritersByPlace() const -> ByPlace;
  // Those writing a variable or a net, in any object holding one, whose
  // declaring scope says a statement may take it over.
  void TakeApartWritersOfWhatMayBeTakenOver();
  void TakeApart(Reaction& joined, RunsApartBecause why);

  Runtime* runtime_;
  std::vector<Reaction*> joined_;
  // What somebody else came to decide while reactions were still to be added;
  // none once they all are.
  std::optional<std::vector<DecidedByAnother>> decided_before_all_are_added_{
      std::in_place};
  // The reactions writing each place, a net's under every name its positions
  // have; none until it is first asked.
  std::optional<ByPlace> writers_;
};

}  // namespace lyra::runtime
