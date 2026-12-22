#include "lyra/stable_hash/stable_hasher.hpp"

#include <cstdint>
#include <string_view>

#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/StringRef.h>
#include <llvm/Support/BLAKE3.h>

#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::stable_hash {

// A text longer than the buffer goes to the hash function directly, after
// what is buffered before it.
void StableHasher::AddText(std::string_view text) {
  AddNumber(text.size());
  MakeRoomFor(text.size());
  if (text.size() > buffer_.size()) {
    hasher_.update(llvm::StringRef(text.data(), text.size()));
    return;
  }
  Buffer(text.data(), text.size());
}

void StableHasher::AddFingerprint(const Fingerprint& fingerprint) {
  MakeRoomFor(fingerprint.bytes.size());
  Buffer(fingerprint.bytes.data(), fingerprint.bytes.size());
}

void StableHasher::Drain() {
  hasher_.update(llvm::ArrayRef<std::uint8_t>(buffer_.data(), buffered_));
  buffered_ = 0;
}

// Finishing reads the state without ending it, so a hasher can be finished
// and still be added to.
auto StableHasher::Finish() const -> Fingerprint {
  llvm::BLAKE3 finished = hasher_;
  finished.update(llvm::ArrayRef<std::uint8_t>(buffer_.data(), buffered_));
  return Fingerprint{.bytes = finished.final<sizeof(Fingerprint::bytes)>()};
}

auto FingerprintOfText(std::string_view text) -> Fingerprint {
  StableHasher hasher;
  hasher.AddText(text);
  return hasher.Finish();
}

}  // namespace lyra::stable_hash
