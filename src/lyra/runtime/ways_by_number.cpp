#include "lyra/runtime/ways_by_number.hpp"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

using Words = std::span<const std::uint64_t>;

[[noreturn]] void FailNoNumber() {
  throw InternalError(
      "WaysByNumber: a rank past the ways there are -- please report this as "
      "a bug");
}

// The words of `number`, which is not below zero.
auto WordsOf(Integer number) -> std::array<std::uint64_t, 2> {
  return {
      static_cast<std::uint64_t>(number),
      static_cast<std::uint64_t>(number >> kWordBits)};
}

auto CountOf(const IntegerRange& range) -> Integer {
  return range.high - range.low + 1;
}

auto NaturalOf(Integer number) -> Natural {
  return Natural::FromWords(WordsOf(number));
}

// A number of any size about as a double times a power of two.
struct Scaled {
  double value = 0;
  int exponent = 0;

  // As a part of two to the power `of`.
  [[nodiscard]] auto PartOf(int of) const -> double {
    return std::ldexp(value, exponent - of);
  }
};

auto ScaledOf(Words words) -> Scaled {
  while (!words.empty() && words.back() == 0) {
    words = words.first(words.size() - 1);
  }
  if (words.empty()) {
    return {};
  }
  const std::size_t top = words.size() - 1;
  const double below =
      top == 0 ? 0.0 : std::ldexp(static_cast<double>(words[top - 1]), -64);
  return {
      .value = static_cast<double>(words[top]) + below,
      .exponent = static_cast<int>(top * kWordBits)};
}

// The same of a number whose words wrap below zero.
auto ScaledOfWrapped(Words words) -> Scaled {
  if ((words.back() >> (kWordBits - 1)) == 0) {
    return ScaledOf(words);
  }
  constexpr std::array<std::uint64_t, 1> kZero{0};
  std::vector<std::uint64_t> negated(words.size());
  value::detail::SubWords(
      std::span<const std::uint64_t>(kZero), words,
      std::span<std::uint64_t>(negated), words.size() * kWordBits);
  Scaled out = ScaledOf(negated);
  out.value = -out.value;
  return out;
}

// About what a sum is `at` strides above the least of its range, and how much
// it grows by there for each one more: its terms at the range's greatest are
// `near`, each times how a choice of so many of the strides compares with one
// of so many of `length`.
struct Guess {
  double sum = 0;
  double slope = 0;
};
auto GuessAt(std::span<const double> near, double length, double at) -> Guess {
  Guess out;
  for (std::size_t k = near.size(); k-- > 0;) {
    const double part = (at - static_cast<double>(k)) / length;
    out.slope = (out.slope * part) + (out.sum / length);
    out.sum = near[k] + (out.sum * part);
  }
  return out;
}

}  // namespace

auto WaysInWindows::WindowsThatReach(IntegerRange numbers) const
    -> std::vector<std::size_t> {
  // Where a sum wraps, the pieces are a few far apart and most windows lie
  // between them; many pieces are taken as one that reaches over them all.
  constexpr std::size_t kPiecesLookedUp = 8;
  const std::vector<WaysByNumber::Piece>& pieces = of->pieces_;
  const IntegerRange moved = Times(numbers, scale);
  std::vector<std::size_t> out;
  auto next = windows.begin();
  const auto add = [&](Integer low, Integer high) {
    next = std::partition_point(next, windows.end(), [&](const Window& window) {
      return window.range.high < low - moved.high;
    });
    for (; next != windows.end() && next->range.low <= high - moved.low;
         ++next) {
      out.push_back(static_cast<std::size_t>(next - windows.begin()));
    }
  };
  if (pieces.size() <= kPiecesLookedUp) {
    for (const WaysByNumber::Piece& piece : pieces) {
      add(piece.range.low, piece.range.high);
    }
  } else {
    add(pieces.front().range.low, pieces.back().range.high);
  }
  return out;
}

auto WaysInWindows::At(Integer number) const -> Natural {
  // Most windows count once, and they may be many, so those are added in place:
  // each is no more than one count of `of`, and all of them take a word more.
  std::vector<std::uint64_t> once(of->words_ + 1, 0);
  Natural more;
  for (const std::size_t i :
       WindowsThatReach({.low = number, .high = number})) {
    const IntegerRange window = WindowAt(i, number);
    if (windows[i].times == Natural{1}) {
      of->AddOver(window, once);
    } else {
      more = more + (windows[i].times * of->SumOver(window));
    }
  }
  return more + Natural::FromWords(once);
}

auto WaysInWindows::AtEach(IntegerRange numbers, std::size_t& words) const
    -> std::optional<std::vector<Natural>> {
  const auto count = static_cast<std::size_t>(CountOf(numbers));
  const std::size_t width = of->words_ + 1;
  const auto of_number = [&](const std::vector<std::uint64_t>& sums,
                             std::size_t i) {
    return Natural::FromWords(Words(sums).subspan(i * width, width));
  };
  std::vector<Natural> ways(count);
  // Most windows count once, and they may be many, so those are added first.
  std::vector<std::uint64_t> once(count * width, 0);
  for (const std::size_t i : WindowsThatReach(numbers)) {
    const bool counts_once = windows[i].times == Natural{1};
    std::vector<std::uint64_t> alone(counts_once ? 0 : count * width, 0);
    if (!AddEach(i, numbers, counts_once ? once : alone, words)) {
      return std::nullopt;
    }
    for (std::size_t at = 0; !counts_once && at < count; ++at) {
      ways[at] = ways[at] + (windows[i].times * of_number(alone, at));
    }
  }
  for (std::size_t at = 0; at < count; ++at) {
    ways[at] = ways[at].IsZero() ? of_number(once, at)
                                 : ways[at] + of_number(once, at);
  }
  return ways;
}

auto WaysInWindows::AddEach(
    std::size_t window, IntegerRange numbers, std::span<std::uint64_t> ways,
    std::size_t& words) const -> bool {
  const std::size_t width = of->words_ + 1;
  const std::size_t to_one = of->WordsReadOver(windows[window].range);
  for (Integer number = numbers.low; number <= numbers.high;) {
    const IntegerRange here = WindowAt(window, number);
    // Of windows that are single numbers most may have none, and that is one
    // step to find.
    if (!of->Meets(here)) {
      if (words == 0) {
        return false;
      }
      --words;
      ++number;
      continue;
    }
    const auto out =
        ways.subspan(static_cast<std::size_t>(number - numbers.low) * width);
    // While the window stays within what one piece lists, the sums at its two
    // edges are read one after another.
    const WaysByNumber::Piece* const piece = of->PieceWith(here.low);
    const auto* const listed =
        piece != nullptr && here.high <= piece->range.high
            ? std::get_if<WaysByNumber::Listed>(&piece->sums)
            : nullptr;
    Integer count = 1;
    if (listed == nullptr) {
      of->AddOver(here, out.first(width));
    } else {
      const Integer room = scale > 0 ? piece->range.high - here.high
                                     : here.low - piece->range.low;
      count = numbers.high - number + 1;
      if (scale != 0) {
        count = std::min(count, (room / (scale > 0 ? scale : -scale)) + 1);
      }
      of->AddRunOver(
          *piece, *listed, here, scale,
          out.first(static_cast<std::size_t>(count) * width));
    }
    const std::size_t read =
        to_one + (static_cast<std::size_t>(count) * of->words_ / 2);
    if (read > words) {
      return false;
    }
    words -= read;
    number += count;
  }
  return true;
}

auto WaysInWindows::Most() const -> Natural {
  Natural most;
  for (const auto& [range, times] : windows) {
    const Natural numbers =
        NaturalOf(((range.high - range.low) / of->Stride()) + 1);
    most = most + (times * std::min(of->Total(), of->Most() * numbers));
  }
  return most;
}

auto WaysInWindows::Draw(Integer number, DrawRng& rng) const -> Taken {
  Natural rank = Natural::DrawBelow(rng, At(number));
  const auto reach = WindowsThatReach({.low = number, .high = number});
  for (const std::size_t i : reach) {
    const IntegerRange window = WindowAt(i, number);
    const bool counts_once = windows[i].times == Natural{1};
    // What no window before the last has is one of its own.
    if (counts_once && i == reach.back()) {
      return {.window = i, .number = of->NumberAt(window, std::move(rank))};
    }
    const Natural once = of->SumOver(window);
    const Natural ways = windows[i].times * once;
    if (rank < ways) {
      return {
          .window = i,
          .number = of->NumberAt(
              window,
              counts_once ? std::move(rank) : Natural::DrawBelow(rng, once))};
    }
    rank = rank - ways;
  }
  FailNoNumber();
}

auto WaysByNumber::Of(
    std::span<const IntegerRange> numbers,
    std::span<const WaysInWindows> factors, Integer stride,
    CountingBudget& budget) -> std::optional<WaysByNumber> {
  // About how many words finding what the factors have at one of `range` reads.
  const auto reads_at = [&](const IntegerRange& range) {
    std::size_t reads = 1;
    for (const WaysInWindows& factor : factors) {
      for (const std::size_t i : factor.WindowsThatReach(range)) {
        reads += factor.of->WordsReadOver(factor.windows[i].range);
      }
    }
    return reads;
  };
  const auto spend = [](std::size_t& left, std::size_t times,
                        std::size_t each) {
    if (times > left / each) {
      return false;
    }
    left -= times * each;
    return true;
  };

  WaysByNumber out;
  out.stride_ = stride;
  Natural count;
  for (const IntegerRange& range : numbers) {
    count = count + NaturalOf(CountOf(range));
  }
  out.most_ = Natural{1};
  for (const WaysInWindows& factor : factors) {
    out.most_ = out.most_ * factor.Most();
  }
  const auto stretches = StretchesOf(numbers, factors, stride, budget.read);
  if (!stretches.has_value()) {
    return std::nullopt;
  }
  std::size_t terms = 1;
  for (const Stretch& stretch : *stretches) {
    terms = std::max(terms, stretch.terms.value_or(1));
  }
  // A coefficient is at most as many times what the ways are as there are ways
  // to choose of its terms, and has a sign.
  out.words_ =
      ((out.most_ * count).BitLength() + terms + 2 + kWordBits - 1) / kWordBits;
  for (const Stretch& stretch : *stretches) {
    const Integer made = stretch.terms.has_value() ? Integer{*stretch.terms}
                                                   : CountOf(stretch.range);
    const Integer allowed = budget.kept;
    if (made > allowed) {
      return std::nullopt;
    }
    const auto values = static_cast<std::size_t>(made);
    if (!spend(budget.kept, values, out.words_)) {
      return std::nullopt;
    }
    if (!stretch.terms.has_value()) {
      if (!out.AddListed(stretch.range, factors, budget.read)) {
        return std::nullopt;
      }
      continue;
    }
    if (!spend(
            budget.read, values,
            reads_at(stretch.range) + (values * out.words_))) {
      return std::nullopt;
    }
    out.AddPolynomial(stretch, factors);
  }
  out.most_ = std::min(out.most_, out.total_);
  out.FindFormulas();
  out.FindCountsToASum();
  return out;
}

auto WaysByNumber::StretchesOf(
    std::span<const IntegerRange> numbers,
    std::span<const WaysInWindows> factors, Integer stride, std::size_t& words)
    -> std::optional<std::vector<Stretch>> {
  const auto is_listed = [](const IntegerRange& range) {
    return range.high - range.low < kNumbersListed;
  };
  const bool all_listed = std::ranges::all_of(numbers, is_listed);
  // How many ends of pieces the edges of the factors' windows may meet.
  std::size_t meetings = numbers.size();
  for (const WaysInWindows& factor : factors) {
    meetings +=
        all_listed ? 0 : factor.windows.size() * factor.of->pieces_.size();
  }
  if (meetings > words) {
    return std::nullopt;
  }
  words -= meetings;

  std::vector<Integer> cuts;
  for (const WaysInWindows& factor : factors) {
    if (factor.scale == 0 || all_listed) {
      continue;
    }
    // The least number whose window has `edge` on the other side of `end` than
    // the number below it has.
    const auto cut = [&](Integer edge, Integer end) {
      cuts.push_back(
          factor.scale > 0 ? CeilingOf(end - edge, factor.scale)
                           : FloorOf(edge - end, -factor.scale) + 1);
    };
    const Integer apart = factor.of->stride_;
    const bool by_strides = factor.scale % apart == 0;
    for (const auto& [window, times] : factor.windows) {
      if (by_strides) {
        for (const Formula& formula : factor.of->formulas_) {
          cut(window.low - apart, formula.from);
          cut(window.high, formula.from);
        }
        continue;
      }
      for (const Piece& piece : factor.of->pieces_) {
        for (const Integer edge : {window.low, window.high}) {
          cut(edge, piece.range.low);
          cut(edge, piece.range.high + 1);
        }
      }
    }
  }
  std::ranges::sort(cuts);
  const auto repeated = std::ranges::unique(cuts);
  cuts.erase(repeated.begin(), repeated.end());

  // How many terms the ways of a factor have as a polynomial of the number,
  // from `number` on to where an edge of a window next meets an end; `windows`
  // are those that reach where it has ways.
  const auto terms_of =
      [](const WaysInWindows& factor, Integer number,
         std::span<const std::size_t> windows) -> std::optional<std::size_t> {
    std::size_t terms = 1;
    const auto terms_at = [](const Piece& piece) {
      const auto* sums = std::get_if<Polynomial>(&piece.sums);
      return sums == nullptr ? std::nullopt : std::optional(sums->near.size());
    };
    const Integer apart = factor.of->stride_;
    const bool by_strides = factor.scale % apart == 0;
    if (factor.scale == 0) {
      return terms;
    }
    for (const std::size_t i : windows) {
      const IntegerRange window = factor.WindowAt(i, number);
      if (!by_strides) {
        // Which numbers lie whole strides above the least of the window changes
        // as it moves by less, but not how many of one piece do, which is all
        // there is to know where each has as many ways.
        const Piece* low = factor.of->PieceWith(window.low);
        const Piece* high = factor.of->PieceWith(window.high);
        const auto here =
            low != nullptr && low == high ? terms_at(*low) : std::nullopt;
        if (here != 2 && factor.of->Meets(window)) {
          return std::nullopt;
        }
        continue;
      }
      const Piece* low = factor.of->FormulaAt(window.low - apart);
      const Piece* high = factor.of->FormulaAt(window.high);
      for (const Piece* edge : {low, high}) {
        if (edge == nullptr) {
          continue;
        }
        const auto here = terms_at(*edge);
        if (!here.has_value()) {
          return std::nullopt;
        }
        // The difference of two sums of one polynomial has a term less.
        terms = std::max(terms, low == high ? *here - 1 : *here);
      }
    }
    return terms;
  };

  std::vector<Stretch> out;
  auto next = cuts.begin();
  for (const IntegerRange& range : numbers) {
    if (is_listed(range)) {
      out.push_back({.range = range, .terms = std::nullopt});
      continue;
    }
    next = std::ranges::upper_bound(next, cuts.end(), range.low);
    for (Integer from = range.low; from <= range.high;) {
      const bool cut = next != cuts.end() && *next <= range.high;
      const Integer to = cut ? *next - 1 : range.high;
      std::optional<std::size_t> terms = 1;
      for (const WaysInWindows& factor : factors) {
        const auto windows = factor.WindowsThatReach({.low = from, .high = to});
        // Each of them has two edges to look up.
        const std::size_t read = 1 + (2 * windows.size());
        if (read > words) {
          return std::nullopt;
        }
        words -= read;
        const auto of_factor = terms_of(factor, from, windows);
        if (!of_factor.has_value()) {
          terms.reset();
          break;
        }
        *terms += *of_factor - 1;
      }
      // Sums a stride apart are no polynomial unless every number adds alike.
      // One takes the square of its terms to find, and as many counts as it has
      // to read, where a listed sum is one count: fewer numbers are listed.
      if (terms.has_value()) {
        const auto of_terms = static_cast<Integer>(*terms);
        if (to - from < of_terms * of_terms || (stride > 1 && *terms > 1)) {
          terms.reset();
        }
      }
      if (!terms.has_value() && !out.empty() && !out.back().terms.has_value() &&
          out.back().range.high + 1 == from) {
        out.back().range.high = to;
      } else {
        out.push_back({.range = {.low = from, .high = to}, .terms = terms});
      }
      from = to + 1;
      if (cut) {
        ++next;
      }
    }
  }
  return out;
}

void WaysByNumber::FindFormulas() {
  for (const Piece& piece : pieces_) {
    // Sums listed up to the greatest number go on as what follows them does,
    // which is what they are there too; a polynomial's sums are none a stride
    // below its least number, so they start as early as what is before allows.
    const bool listed = std::holds_alternative<Listed>(piece.sums);
    Integer from = piece.range.low;
    if (!formulas_.empty()) {
      const Integer free = formulas_.back().from;
      if (!listed && free >= from - stride_) {
        from = free;
      }
      if (free == from) {
        formulas_.pop_back();
      }
    }
    const Integer to =
        listed ? std::max(piece.range.low, piece.range.high - stride_ + 1)
               : piece.range.high + 1;
    if (from < to) {
      formulas_.push_back(
          {.from = from,
           .piece = static_cast<std::size_t>(&piece - pieces_.data())});
    }
    formulas_.push_back({.from = to, .piece = std::nullopt});
  }
}

auto WaysByNumber::FormulaAt(Integer number) const -> const Piece* {
  const auto after =
      std::ranges::upper_bound(formulas_, number, {}, &Formula::from);
  if (after == formulas_.begin()) {
    return nullptr;
  }
  const std::optional<std::size_t> piece = std::prev(after)->piece;
  return piece.has_value() ? &pieces_[*piece] : nullptr;
}

void WaysByNumber::FindCountsToASum() {
  std::size_t kept = 1;
  std::size_t read = 1;
  for (const Piece& piece : pieces_) {
    std::visit(
        Overloaded{
            [&](const Listed& listed) {
              kept += listed.sums.size() / words_;
              read += listed.sums.size() / words_;
            },
            [&](const Polynomial& sums) {
              const std::size_t terms = sums.near.size();
              kept += terms;
              read += terms * terms;
            }},
        piece.sums);
  }
  counts_to_a_sum_ = (read + kept - 1) / kept;
}

auto WaysByNumber::WordsReadOver(IntegerRange range) const -> std::size_t {
  // A range meets no more pieces than it has numbers.
  const auto met = static_cast<std::size_t>(std::min(
      static_cast<Integer>(pieces_.size()),
      ((range.high - range.low) / stride_) + 1));
  return words_ * ((2 * counts_to_a_sum_) + met);
}

auto WaysByNumber::AddListed(
    IntegerRange range, std::span<const WaysInWindows> factors,
    std::size_t& words) -> bool {
  std::vector<Natural> ways;
  for (const WaysInWindows& factor : factors) {
    auto of_factor = factor.AtEach(range, words);
    if (!of_factor.has_value()) {
      return false;
    }
    if (ways.empty()) {
      ways = *std::move(of_factor);
    } else {
      std::ranges::transform(ways, *of_factor, ways.begin(), std::multiplies{});
    }
  }
  if (factors.empty()) {
    ways.assign(static_cast<std::size_t>(CountOf(range)), Natural{1});
  }
  Listed listed;
  listed.sums.reserve(ways.size() * words_);
  const auto stride = static_cast<std::size_t>(stride_);
  for (std::size_t i = 0; i < ways.size(); ++i) {
    total_ = total_ + ways[i];
    const Integer place = i;
    if (place >= stride_) {
      ways[i] = ways[i] + ways[i - stride];
    }
    const Words held = ways[i].Words();
    listed.sums.insert(listed.sums.end(), held.begin(), held.end());
    listed.sums.insert(listed.sums.end(), words_ - held.size(), 0);
  }
  pieces_.push_back(
      {.range = range,
       .sums = std::move(listed),
       .last = std::move(ways.back())});
  return true;
}

void WaysByNumber::AddPolynomial(
    const Stretch& stretch, std::span<const WaysInWindows> factors) {
  const std::size_t width = words_ * kWordBits;
  std::size_t terms = *stretch.terms;
  // The ways of the first numbers, one more word for each term the sums have.
  std::vector<std::uint64_t> words((terms + 1) * words_, 0);
  const auto term = [&](std::size_t k) {
    return std::span(words).subspan(k * words_, words_);
  };
  for (std::size_t k = 0; k < terms; ++k) {
    Natural ways{1};
    for (const WaysInWindows& factor : factors) {
      ways = ways * factor.At(stretch.range.low + static_cast<Integer>(k));
    }
    std::ranges::copy(ways.Words(), term(k).begin());
  }
  // Their differences, those of the differences and so on are the coefficients.
  for (std::size_t order = 1; order < terms; ++order) {
    for (std::size_t k = terms - 1; k >= order; --k) {
      value::detail::SubWords(
          Words(term(k)), Words(term(k - 1)), term(k), width);
    }
  }
  while (terms > 0 &&
         std::ranges::all_of(
             term(terms - 1), [](std::uint64_t word) { return word == 0; })) {
    --terms;
  }
  if (terms == 0) {
    return;
  }
  // Summing takes a choice of so many from a number to one of as many and one
  // of one more.
  for (std::size_t k = terms; k > 0; --k) {
    value::detail::AddWords(Words(term(k)), Words(term(k - 1)), term(k), width);
  }
  words.resize((terms + 1) * words_);

  Polynomial sums{.coefficients = std::move(words), .near = {}};
  const Integer strides = (CountOf(stretch.range) - 1) / stride_;
  Natural last = Evaluate(sums, strides);
  total_ = total_ + Evaluate(sums, CountOf(stretch.range) - 1);
  const auto length = static_cast<double>(strides + 1);
  const auto reached = static_cast<int>(last.BitLength());
  Scaled choices{.value = 1, .exponent = 0};
  for (std::size_t k = 0; k <= terms; ++k) {
    Scaled part =
        ScaledOfWrapped(Words(sums.coefficients).subspan(k * words_, words_));
    part.value *= choices.value;
    part.exponent += choices.exponent;
    sums.near.push_back(part.PartOf(reached));
    int exponent = 0;
    choices.value = std::frexp(
        choices.value * length / static_cast<double>(k + 1), &exponent);
    choices.exponent += exponent;
  }
  pieces_.push_back(
      {.range = stretch.range,
       .sums = std::move(sums),
       .last = std::move(last)});
}

auto WaysByNumber::PiecesFrom(Integer number) const -> std::span<const Piece> {
  const auto first = std::ranges::lower_bound(
      pieces_, number, {}, [](const Piece& each) { return each.range.high; });
  return {first, pieces_.end()};
}

auto WaysByNumber::PieceWith(Integer number) const -> const Piece* {
  const std::span<const Piece> from = PiecesFrom(number);
  return !from.empty() && from.front().range.low <= number ? from.data()
                                                           : nullptr;
}

auto WaysByNumber::Meets(IntegerRange range) const -> bool {
  const std::span<const Piece> from = PiecesFrom(range.low);
  return !from.empty() && from.front().range.low <= range.high;
}

auto WaysByNumber::PartIn(const Piece& piece, IntegerRange range) const
    -> std::optional<IntegerRange> {
  if (range.low < piece.range.low) {
    range.low += CeilingOf(piece.range.low - range.low, stride_) * stride_;
  }
  if (range.high > piece.range.high) {
    range.high =
        range.low + (FloorOf(piece.range.high - range.low, stride_) * stride_);
  }
  return range.low <= range.high ? std::optional(range) : std::nullopt;
}

auto WaysByNumber::SumOver(IntegerRange range) const -> Natural {
  std::vector<std::uint64_t> ways(words_, 0);
  AddOver(range, ways);
  return Natural::FromWords(ways);
}

void WaysByNumber::AddOver(
    IntegerRange range, std::span<std::uint64_t> ways) const {
  const std::size_t width = ways.size() * kWordBits;
  for (const Piece& piece : PiecesFrom(range.low)) {
    if (piece.range.low > range.high) {
      break;
    }
    const auto part = PartIn(piece, range);
    if (!part.has_value()) {
      continue;
    }
    const Integer below = part->low - stride_;
    if (const auto* listed = std::get_if<Listed>(&piece.sums)) {
      value::detail::AddWords(
          Words(ways), SumIn(*listed, part->high - piece.range.low), ways,
          width);
      if (below >= piece.range.low) {
        value::detail::SubWords(
            Words(ways), SumIn(*listed, below - piece.range.low), ways, width);
      }
      continue;
    }
    const Natural sum = SumTo(piece, part->high) - SumBelow(piece, part->low);
    value::detail::AddWords(Words(ways), sum.Words(), ways, width);
  }
}

void WaysByNumber::AddRunOver(
    const Piece& piece, const Listed& listed, IntegerRange range, Integer scale,
    std::span<std::uint64_t> ways) const {
  const std::vector<std::uint64_t> none(words_, 0);
  Integer above = range.high - piece.range.low;
  Integer below = range.low - stride_ - piece.range.low;
  for (; !ways.empty(); ways = ways.subspan(words_ + 1)) {
    const Words more = SumIn(listed, above);
    const Words less = below >= 0 ? SumIn(listed, below) : Words(none);
    // What a word leaves for the next one may be below zero.
    __int128 left = 0;
    for (std::size_t i = 0; i < words_; ++i) {
      left += static_cast<__int128>(ways[i]) + more[i] - less[i];
      ways[i] = static_cast<std::uint64_t>(left);
      left >>= kWordBits;
    }
    ways[words_] += static_cast<std::uint64_t>(left);
    above += scale;
    below += scale;
  }
}

auto WaysByNumber::SumIn(const Listed& listed, Integer above) const
    -> std::span<const std::uint64_t> {
  return Words(listed.sums)
      .subspan(static_cast<std::size_t>(above) * words_, words_);
}

auto WaysByNumber::NumberAt(IntegerRange range, Natural rank) const -> Integer {
  for (const Piece& piece : PiecesFrom(range.low)) {
    const auto part = PartIn(piece, range);
    if (!part.has_value()) {
      continue;
    }
    const Natural below = SumBelow(piece, part->low);
    const Natural ways = SumTo(piece, part->high) - below;
    if (rank < ways) {
      return FirstPast(piece, *part, rank + below);
    }
    rank = rank - ways;
  }
  FailNoNumber();
}

auto WaysByNumber::SumTo(const Piece& piece, Integer number) const -> Natural {
  if (number == piece.range.high) {
    return piece.last;
  }
  const Integer above = number - piece.range.low;
  return std::visit(
      Overloaded{
          [&](const Listed& listed) {
            return Natural::FromWords(SumIn(listed, above));
          },
          [&](const Polynomial& sums) {
            return Evaluate(sums, above / stride_);
          }},
      piece.sums);
}

auto WaysByNumber::SumBelow(const Piece& piece, Integer number) const
    -> Natural {
  return number - stride_ < piece.range.low ? Natural{}
                                            : SumTo(piece, number - stride_);
}

auto WaysByNumber::Evaluate(const Polynomial& sums, Integer strides) const
    -> Natural {
  const std::size_t width = words_ * kWordBits;
  const std::size_t terms = sums.coefficients.size() / words_;
  std::vector<std::uint64_t> out(words_, 0);
  std::vector<std::uint64_t> product(words_, 0);
  // How many ways there are to choose so many of the strides, whole.
  std::vector<std::uint64_t> choices{1};
  std::vector<std::uint64_t> more;
  for (std::size_t k = 0; k < terms; ++k) {
    value::detail::MulWords(
        choices, Words(sums.coefficients).subspan(k * words_, words_), product,
        width);
    value::detail::AddWords(Words(out), Words(product), std::span(out), width);
    const Integer left = strides - static_cast<Integer>(k);
    if (left <= 0 || k + 1 == terms) {
      break;
    }
    const std::array<std::uint64_t, 2> words = WordsOf(left);
    const Words by = Words(words).first(words[1] == 0 ? 1 : 2);
    more.resize(choices.size() + by.size());
    value::detail::MulWords(choices, by, more, more.size() * kWordBits);
    choices.resize(more.size());
    const std::array<std::uint64_t, 1> chosen{k + 1};
    std::array<std::uint64_t, 1> nothing{};
    value::detail::DivideMagnitudes(more, chosen, choices, nothing);
    while (choices.back() == 0) {
      choices.pop_back();
    }
  }
  return Natural::FromWords(out);
}

auto WaysByNumber::FirstPast(
    const Piece& piece, IntegerRange range, const Natural& rank) const
    -> Integer {
  const Integer strides = (range.high - range.low) / stride_;
  return std::visit(
      Overloaded{
          [&](const Listed&) {
            Integer low = 0;
            for (Integer high = strides; low < high;) {
              const Integer middle = low + ((high - low) / 2);
              if (rank < SumTo(piece, range.low + (middle * stride_))) {
                high = middle;
              } else {
                low = middle + 1;
              }
            }
            return range.low + (low * stride_);
          },
          [&](const Polynomial& sums) {
            const Integer above = range.low - piece.range.low;
            const Integer first = above / stride_;
            const Integer length = ((CountOf(piece.range) - 1) / stride_) + 1;
            const Integer at = FirstPast(
                sums, piece.last, length,
                {.low = first, .high = first + strides}, rank);
            return range.low + ((at - first) * stride_);
          }},
      piece.sums);
}

auto WaysByNumber::FirstPast(
    const Polynomial& sums, const Natural& last, Integer length,
    IntegerRange strides, const Natural& rank) const -> Integer {
  const auto reached = static_cast<int>(last.BitLength());
  const auto whole = static_cast<double>(length);
  // The guess is a zero of what is known in doubles, by Newton's steps kept
  // between two places on either side of it.
  double at = 0;
  {
    const double wanted = ScaledOf(rank.Words()).PartOf(reached);
    auto low = static_cast<double>(strides.low);
    auto high = static_cast<double>(strides.high);
    at = high;
    constexpr int kMostSteps = 64;
    for (int step = 0; step < kMostSteps && high - low > 0.5; ++step) {
      const Guess guess = GuessAt(sums.near, whole, at);
      (guess.sum > wanted ? high : low) = at;
      const double next = at - ((guess.sum - wanted) / guess.slope);
      const double before = at;
      at = next > low && next < high ? next : low + ((high - low) / 2);
      if (std::abs(at - before) < 0.5) {
        break;
      }
    }
  }
  // The sums themselves decide: each says which side of it the number lies on,
  // and by how much it is missed how far on to look.
  auto [low, high] = strides;
  auto next = static_cast<Integer>(at);
  Integer pace = 1;
  constexpr int kMostGuesses = 12;
  for (int guesses = 0; low < high; ++guesses) {
    const Integer here = guesses < kMostGuesses
                             ? std::clamp(next, low, high - 1)
                             : low + ((high - low) / 2);
    const Natural sum = Evaluate(sums, here);
    const bool past = rank < sum;
    const Natural missed = past ? sum - rank : rank - sum;
    const double slope =
        GuessAt(sums.near, whole, static_cast<double>(here)).slope;
    const double steps =
        slope > 0 ? ScaledOf(missed.Words()).PartOf(reached) / slope : 0;
    const Integer by =
        std::max(pace, static_cast<Integer>(std::min(steps, whole)));
    if (past) {
      high = here;
      next = here - by;
    } else {
      low = here + 1;
      next = here + by;
    }
    pace *= 2;
  }
  return low;
}

auto WaysByNumber::HeldBytes() const -> std::size_t {
  std::size_t bytes = total_.HeldBytes() + most_.HeldBytes();
  for (const Piece& piece : pieces_) {
    bytes +=
        sizeof(Piece) + piece.last.HeldBytes() +
        std::visit(
            Overloaded{
                [](const Listed& listed) {
                  return listed.sums.size() * sizeof(std::uint64_t);
                },
                [](const Polynomial& sums) {
                  return (sums.coefficients.size() * sizeof(std::uint64_t)) +
                         (sums.near.size() * sizeof(double));
                }},
            piece.sums);
  }
  return bytes;
}

}  // namespace lyra::runtime
