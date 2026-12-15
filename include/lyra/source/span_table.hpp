#pragma once

#include <memory>
#include <unordered_map>

#include "lyra/base/arena.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::source {

// Where each piece of source one numbering names lies, as the front end gave
// it. It is made anew by every run that reads the source, since nothing else
// can say where a piece lies, and it is held by everything that may still ask:
// the lowering it numbers, and every message standing at one of its pieces
// until that message is shown.
class SpanTable {
 public:
  // The front end's span of `id`, or the span that is none where `id` is
  // none.
  [[nodiscard]] auto SpanOf(SpanId id) const -> Span;

  // Two lowerings stating the same code are one body only where their pieces
  // lie alike too, since a body reports where its own pieces are.
  auto operator==(const SpanTable&) const -> bool = default;

 private:
  friend class SpanTableBuilder;

  // One span is one piece however many times it is met, which is what keeps
  // one text lowered with two different structures numbered alike. An edit
  // that keeps what the text means keeps which of its spans are equal, so it
  // keeps every number too.
  using PiecesOfOwner = base::Interner<Span, LocalSpanId, Span::Hash>;

  base::Arena<PiecesOfOwner, OwnerId> by_owner_;
};

// A declaration entered as an owner, and its own span, the first piece of
// source it names. The two are apart because a declaration made at no span is
// still the owner of what is lowered inside it, while its own span is none.
struct EnteredOwner {
  OwnerId owner;
  SpanId declared_at;
};

// Numbers the pieces of source of one lowering as the lowering meets them,
// each within the declaration holding the code it is in, as rustc's lowering
// numbers each node within the item that owns it. Work outside every lowering
// that reports where the source says something numbers what it reports the
// same way.
class SpanTableBuilder {
 public:
  SpanTableBuilder() : table_(std::make_shared<SpanTable>()) {
  }

  // The declaration lying at `declared` as an owner. A declaration replicated
  // from one text -- each block a generate loop counts out, each specialization
  // of a class -- is declared where that text is, so its replications are one
  // owner, number their pieces alike, and can be one body. Declarations made at
  // no span share one owner.
  auto Enter(Span declared) -> EnteredOwner;

  // The piece of `owner` lying at `span`. The span that is none is no
  // piece.
  auto Intern(OwnerId owner, Span span) -> SpanId;

  // Where each piece numbered so far lies, and every piece numbered later, as
  // a message raised before the numbering is done reads it.
  [[nodiscard]] auto Table() const -> std::shared_ptr<const SpanTable> {
    return table_;
  }

 private:
  std::shared_ptr<SpanTable> table_;
  std::unordered_map<Span, OwnerId, Span::Hash> owners_;
};

}  // namespace lyra::source
