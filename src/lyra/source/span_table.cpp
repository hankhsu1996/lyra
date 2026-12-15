#include "lyra/source/span_table.hpp"

#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::source {

auto SpanTable::SpanOf(SpanId id) const -> Span {
  if (!id.IsValid()) {
    return Span{};
  }
  return by_owner_.Get(id.owner).Get(id.local_id);
}

auto SpanTableBuilder::Enter(Span declared) -> EnteredOwner {
  const auto [found, added] = owners_.try_emplace(declared);
  if (added) {
    found->second = table_->by_owner_.Add({});
  }
  return EnteredOwner{
      .owner = found->second, .declared_at = Intern(found->second, declared)};
}

auto SpanTableBuilder::Intern(OwnerId owner, Span span) -> SpanId {
  if (span == Span{}) {
    return SpanId{};
  }
  return SpanId{
      .owner = owner, .local_id = table_->by_owner_.Get(owner).Intern(span)};
}

}  // namespace lyra::source
