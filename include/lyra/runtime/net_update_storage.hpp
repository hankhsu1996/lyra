#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/trigger.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/kept_copy.hpp"

namespace lyra::runtime {

class NetName;

// What writing some positions into one name changed, kept from when the name
// holds them until whoever waits on it is told, so that every name an
// occurrence changes holds what it now shows before any wait reads one (LRM
// 10.11, 23.3.3.7): the change, none where nothing moved, and, where the
// change reads the value before and after where each lies, the value the name
// showed before, which has to stay until the change is told.
struct UntoldChange {
  // Defined in the library, as a change's are.
  UntoldChange();
  UntoldChange(const UntoldChange&) = delete;
  auto operator=(const UntoldChange&) -> UntoldChange& = delete;
  UntoldChange(UntoldChange&&) = delete;
  auto operator=(UntoldChange&&) -> UntoldChange& = delete;
  ~UntoldChange();

  std::optional<Change> change;
  std::optional<value::KeptCopy> before;
};

// Where a net's update keeps what it works on, for every net of one run: which
// positions changed, what they now show, and what that changed in each name
// until it is told. A net is updated many times in a time slot and each update
// is over before the next begins, so one storage serves them all and allocates
// only for an update larger than every one before it. One thread uses it, the
// one running the scheduler.
class NetUpdateStorage {
 public:
  // Positions of one reach of the name being updated, from the first that
  // changed to the last, counted among those of the physical net there.
  struct ChangedReach {
    std::size_t reach = 0;
    value::BitPositions positions{};
  };

  // A name that shows something new, and what changed in it.
  struct ChangedName {
    NetName* name = nullptr;
    UntoldChange untold;
  };

  // Defined in the library, as what it holds is.
  NetUpdateStorage();
  NetUpdateStorage(const NetUpdateStorage&) = delete;
  auto operator=(const NetUpdateStorage&) -> NetUpdateStorage& = delete;
  NetUpdateStorage(NetUpdateStorage&&) = delete;
  auto operator=(NetUpdateStorage&&) -> NetUpdateStorage& = delete;
  ~NetUpdateStorage();

  // What changed of the name being updated, in the order its reaches stand.
  // The next update starts it over, so it is read before anything is told.
  [[nodiscard]] auto Reaches() -> std::vector<ChangedReach>& {
    return reaches_;
  }

  // Room for `count` positions, holding whatever the last use of it left.
  [[nodiscard]] auto RoomForPositions(std::uint64_t count)
      -> value::IntegralView {
    const std::size_t words = value::WordCountForBits(count);
    if (positions_.size() < 2 * words) [[unlikely]] {
      GrowRoomTo(2 * words);
    }
    const std::span<std::uint64_t> all(positions_);
    return value::IntegralView{
        .value = all.first(words),
        .unknown = all.subspan(words, words),
        .width = count};
  }

  // How many names are kept, each of which has yet to be told.
  [[nodiscard]] auto NamesKept() const -> std::size_t {
    return names_kept_;
  }
  [[nodiscard]] auto Name(std::size_t index) -> ChangedName& {
    return *names_[index];
  }

  // An entry for `name`, holding no change, which `KeepName` keeps and which
  // is otherwise the next one handed out again.
  [[nodiscard]] auto EntryFor(NetName& name) -> ChangedName& {
    if (names_kept_ == names_.size()) [[unlikely]] {
      AddEntry();
    }
    ChangedName& entry = *names_[names_kept_];
    entry.name = &name;
    return entry;
  }
  void KeepName() {
    ++names_kept_;
  }

  // Forgets every name kept, each having been told.
  void ForgetNames() {
    for (; names_kept_ > 0; --names_kept_) {
      UntoldChange& told = names_[names_kept_ - 1]->untold;
      told.change.reset();
      told.before.reset();
    }
  }

 private:
  void GrowRoomTo(std::size_t words);
  void AddEntry();

  std::vector<ChangedReach> reaches_;
  // The value plane's words, then the unknown plane's.
  std::vector<std::uint64_t> positions_;
  // An entry stays where it is made, since a change may read what is kept
  // beside it. Those past the ones kept hold nothing.
  std::vector<std::unique_ptr<ChangedName>> names_;
  std::size_t names_kept_ = 0;
};

}  // namespace lyra::runtime
