#include "lyra/runtime/net_update_storage.hpp"

#include <cstddef>
#include <memory>

namespace lyra::runtime {

UntoldChange::UntoldChange() = default;
UntoldChange::~UntoldChange() = default;

NetUpdateStorage::NetUpdateStorage() = default;
NetUpdateStorage::~NetUpdateStorage() = default;

void NetUpdateStorage::GrowRoomTo(std::size_t words) {
  positions_.resize(words);
}

void NetUpdateStorage::AddEntry() {
  names_.push_back(std::make_unique<ChangedName>());
}

}  // namespace lyra::runtime
