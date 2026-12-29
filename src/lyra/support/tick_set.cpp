#include "lyra/support/tick_set.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <numeric>
#include <utility>

#include "lyra/support/evaluation_words.hpp"

namespace lyra::support {

void TickSet::AddBetween(std::uint64_t first, std::uint64_t last) {
  if (last == kNoLastTick) {
    Add(Progression{.first = first, .step = 1, .count = kEndless});
  } else if (first <= last) {
    Add(Progression{.first = first, .step = 1, .count = last - first + 1});
  }
}

auto TickSet::Has(std::uint64_t tick) const -> bool {
  return std::ranges::any_of(
      parts_, [tick](const Progression& part) { return part.Has(tick); });
}

auto TickSet::Progression::GoesOn(const Progression& other) const -> bool {
  const Progression& early = first <= other.first ? *this : other;
  const Progression& late = first <= other.first ? other : *this;
  return early.step == late.step &&
         (late.first - early.first) % early.step == 0 &&
         (early.count == kEndless || late.first <= early.Last() + early.step);
}

// One that adds nothing is left out, and those it covers or goes on with are
// made one with it, so what combines sets does not grow what they say.
void TickSet::Add(Progression part) {
  if (part.count == 1) part.step = 1;
  for (std::size_t at = 0; at < parts_.size();) {
    const Progression& other = parts_[at];
    if (other.Covers(part)) return;
    if (part.Covers(other)) {
      parts_[at] = parts_.back();
      parts_.pop_back();
      continue;
    }
    if (part.GoesOn(other)) {
      const std::uint64_t first = std::min(part.first, other.first);
      const std::uint64_t last = std::max(part.Last(), other.Last());
      part = Progression{
          .first = first,
          .step = part.step,
          .count = last == kNoLastTick ? kEndless
                                       : ((last - first) / part.step) + 1};
      parts_[at] = parts_.back();
      parts_.pop_back();
      at = 0;
      continue;
    }
    ++at;
  }
  parts_.push_back(part);
}

void TickSet::Add(const TickSet& other) {
  for (const Progression& part : other.parts_) Add(part);
}

// The ticks `a + s*i + t*j`. Taking `lcm(s, t) / t` more of `t` is taking
// `lcm(s, t) / s` more of `s`, so where there are that many of `s` the sums
// with `j` in one class are one progression, going on from each other.
void TickSet::AddSum(const Progression& lhs, const Progression& rhs) {
  const std::uint64_t first = lhs.first + rhs.first;
  const std::uint64_t common = std::gcd(lhs.step, rhs.step);
  const std::uint64_t traded = rhs.step / common;
  const std::uint64_t classes = lhs.step / common;
  if (rhs.count != 1 && lhs.count >= traded) {
    for (std::uint64_t at = 0; at < std::min(rhs.count, classes); ++at) {
      const bool endless = lhs.count == kEndless || rhs.count == kEndless;
      Add(Progression{
          .first = first + (rhs.step * at),
          .step = lhs.step,
          .count = endless ? kEndless
                           : lhs.count +
                                 (traded * ((rhs.count - 1 - at) / classes))});
    }
    return;
  }
  const Progression& each = rhs.count == 1 ? rhs : lhs;
  const Progression& run = rhs.count == 1 ? lhs : rhs;
  for (std::uint64_t at = 0; at < each.count; ++at) {
    Add(Progression{
        .first = first + (each.step * at),
        .step = run.step,
        .count = run.count});
  }
}

void TickSet::AddSum(const TickSet& lhs, const TickSet& rhs) {
  for (const Progression& left : lhs.parts_) {
    for (const Progression& right : rhs.parts_) AddSum(left, right);
  }
}

// `k` ticks of `a, a + s, ..., a + s*(n - 1)` come to `k*a` and `s` more up to
// `k*(n - 1)` times. Taking `s / gcd(a, s)` more of them moves where that
// begins by a multiple of `s`, so from the first `k` whose sums reach the next
// ones of their class on, each class is one progression without end. The sums
// of a union are sums of one of each part's.
void TickSet::AddRepeated(const TickSet& of) {
  TickSet all;
  all.AddBetween(0, 0);
  for (const Progression& part : of.parts_) {
    // What sums of the parts before come to already makes no new one.
    const bool made = std::ranges::any_of(
        all.parts_,
        [&part](const Progression& sum) { return sum.Covers(part); });
    if (made) continue;
    TickSet sums;
    if (part.count == 1) {
      sums.Add(Progression{.first = 0, .step = part.first, .count = kEndless});
    } else {
      const std::uint64_t common = std::gcd(part.first, part.step);
      const std::uint64_t classes = part.step / common;
      const std::uint64_t to_next = (part.first / common) - 1;
      const std::uint64_t more = part.count - 1;
      const std::uint64_t apart =
          (to_next / more) + (to_next % more == 0 ? 0 : 1);
      for (std::uint64_t taken = 0; taken < apart + classes; ++taken) {
        const bool endless =
            taken >= apart || (taken != 0 && part.count == kEndless);
        sums.Add(
            Progression{
                .first = part.first * taken,
                .step = part.step,
                .count = endless ? kEndless : (more * taken) + 1});
      }
    }
    TickSet with_part;
    with_part.AddSum(all, sums);
    all = std::move(with_part);
  }
  Add(all);
}

void TickSet::AddRepeated(TickSet of, std::uint64_t times) {
  const auto sum = [](const TickSet& lhs, const TickSet& rhs) {
    TickSet both;
    both.AddSum(lhs, rhs);
    return both;
  };
  TickSet sums;
  sums.AddBetween(0, 0);
  for (; times != 0; times /= 2) {
    if (times % 2 != 0) sums = sum(sums, of);
    if (times > 1) of = sum(of, of);
  }
  Add(sums);
}

void TickSet::AddRepeated(
    const TickSet& of, std::uint64_t done, std::uint64_t least,
    std::uint64_t most) {
  if (done > most) return;
  const std::uint64_t needed = std::max(least, done) - done;
  TickSet more;
  if (most == kNoLastTick) {
    more.AddRepeated(of);
  } else {
    TickSet or_none = of;
    or_none.AddBetween(0, 0);
    more.AddRepeated(std::move(or_none), most - done - needed);
  }
  TickSet first;
  first.AddRepeated(of, needed);
  AddSum(first, more);
}

auto TickSet::FirstShared(const Progression& lhs, const Progression& rhs)
    -> std::uint64_t {
  const Progression& wide = lhs.step >= rhs.step ? lhs : rhs;
  const Progression& narrow = lhs.step >= rhs.step ? rhs : lhs;
  std::uint64_t at = wide.first;
  if (at < narrow.first) {
    const std::uint64_t short_by = narrow.first - at;
    at += (short_by + wide.step - 1) / wide.step * wide.step;
  }
  const std::uint64_t last = std::min(wide.Last(), narrow.Last());
  // What is left over by the narrower step comes round after as many.
  const std::uint64_t round = narrow.step / std::gcd(wide.step, narrow.step);
  for (std::uint64_t tried = 0; tried < round && at <= last; ++tried) {
    if ((at - narrow.first) % narrow.step == 0) return at;
    at += wide.step;
  }
  return kNoLastTick;
}

void TickSet::AddShared(const TickSet& lhs, const TickSet& rhs) {
  for (const Progression& left : lhs.parts_) {
    for (const Progression& right : rhs.parts_) {
      const std::uint64_t first = FirstShared(left, right);
      if (first == kNoLastTick) continue;
      const std::uint64_t last = std::min(left.Last(), right.Last());
      const std::uint64_t more = right.step / std::gcd(left.step, right.step);
      // One more is past every tick there can be.
      if (left.step > kNoLastTick / more) {
        Add(Progression{.first = first, .step = 1, .count = 1});
        continue;
      }
      const std::uint64_t step = left.step * more;
      Add(Progression{
          .first = first,
          .step = step,
          .count =
              last == kNoLastTick ? kEndless : ((last - first) / step) + 1});
    }
  }
}

auto TickSet::ShareAny(const TickSet& lhs, const TickSet& rhs) -> bool {
  return std::ranges::any_of(lhs.parts_, [&rhs](const Progression& left) {
    return std::ranges::any_of(rhs.parts_, [&left](const Progression& right) {
      return FirstShared(left, right) != kNoLastTick;
    });
  });
}

auto TickSet::Least() const -> std::uint64_t {
  return std::ranges::min(parts_, {}, &Progression::first).first;
}

void TickSet::AddFrom(std::uint64_t from, const TickSet& of) {
  for (Progression part : of.parts_) {
    if (part.Last() < from) continue;
    if (part.first < from) {
      const std::uint64_t passed =
          (from - part.first + part.step - 1) / part.step;
      part.first += part.step * passed;
      if (part.count != kEndless) part.count -= passed;
      if (part.count == 0) continue;
    }
    Add(part);
  }
}

void TickSet::AddLater(const TickSet& lhs, const TickSet& rhs) {
  if (lhs.IsEmpty() || rhs.IsEmpty()) return;
  AddFrom(rhs.Least(), lhs);
  AddFrom(lhs.Least(), rhs);
}

}  // namespace lyra::support
