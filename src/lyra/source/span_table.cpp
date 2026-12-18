#include "lyra/source/span_table.hpp"

#include <algorithm>
#include <vector>

#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::source {

auto SpanTable::SpanOf(SpanId id) const -> Span {
  if (!id.IsValid()) {
    return Span{};
  }
  return by_owner_.Get(id.owner).Get(id.local_id);
}

auto SpanTable::SuppliedPieces() const -> std::vector<SpanId> {
  std::vector<SpanId> pieces;
  for (const OwnerId owner : supplied_) {
    for (const LocalSpanId piece : by_owner_.Get(owner).Ids()) {
      pieces.push_back(SpanId{.owner = owner, .local_id = piece});
    }
  }
  return pieces;
}

auto SpanTable::Pieces() const -> std::vector<SpanId> {
  std::vector<SpanId> pieces;
  for (const OwnerId owner : by_owner_.Ids()) {
    for (const LocalSpanId piece : by_owner_.Get(owner).Ids()) {
      pieces.push_back(SpanId{.owner = owner, .local_id = piece});
    }
  }
  return pieces;
}

auto SpanTable::operator==(const SpanTable& other) const -> bool {
  if (by_owner_.size() != other.by_owner_.size() ||
      supplied_ != other.supplied_) {
    return false;
  }
  return std::ranges::all_of(by_owner_.Ids(), [&](OwnerId owner) {
    const PiecesOfOwner& mine = by_owner_.Get(owner);
    const PiecesOfOwner& theirs = other.by_owner_.Get(owner);
    return supplied_.contains(owner) ? mine.size() == theirs.size()
                                     : mine == theirs;
  });
}

auto SpanTableBuilder::Enter(Span declared) -> EnteredOwner {
  const auto [found, added] = owners_.try_emplace(declared);
  if (added) {
    found->second = table_->by_owner_.Add({});
  }
  return EnteredOwner{
      .owner = found->second, .declared_at = Intern(found->second, declared)};
}

auto SpanTableBuilder::EnterSupplied(Span written) -> EnteredOwner {
  const auto [found, added] = supplied_owners_.try_emplace(written);
  if (added) {
    found->second = table_->by_owner_.Add({});
    table_->supplied_.insert(found->second);
  }
  return EnteredOwner{
      .owner = found->second, .declared_at = Intern(found->second, written)};
}

auto SpanTableBuilder::Intern(OwnerId owner, Span span) -> SpanId {
  if (span == Span{}) {
    return SpanId{};
  }
  return SpanId{
      .owner = owner, .local_id = table_->by_owner_.Get(owner).Intern(span)};
}

}  // namespace lyra::source
