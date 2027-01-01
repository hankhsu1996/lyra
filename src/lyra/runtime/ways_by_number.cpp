#include "lyra/runtime/ways_by_number.hpp"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <limits>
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

// What `of` has of the one number that another decides as `at` says.
auto WaysOfNumber(const WaysByNumber* of, const MovingNumber& at)
    -> WaysInWindows {
  return {.of = of, .windows = {{.low = at, .high = at}}};
}

}  // namespace

template <class Visit>
void WaysInWindows::ForEachThatReaches(
    IntegerRange numbers, const Visit& visit) const {
  // Where a sum wraps, the pieces are a few far apart and most windows lie
  // between them; many pieces are taken as one that reaches over them all.
  constexpr std::size_t kPiecesLookedUp = 8;
  const std::vector<WaysByNumber::Piece>& pieces = of->pieces_;
  auto next = windows.begin();
  const auto add = [&](Integer low, Integer high) {
    next = std::partition_point(next, windows.end(), [&](const Window& window) {
      return std::max(
                 window.high.At(numbers.low), window.high.At(numbers.high)) <
             low;
    });
    for (; next != windows.end() &&
           std::min(next->low.At(numbers.low), next->low.At(numbers.high)) <=
               high;
         ++next) {
      if (!visit(static_cast<std::size_t>(next - windows.begin()))) {
        return false;
      }
    }
    return true;
  };
  if (pieces.size() <= kPiecesLookedUp) {
    for (const WaysByNumber::Piece& piece : pieces) {
      if (!add(piece.range.low, piece.range.high)) {
        return;
      }
    }
  } else {
    add(pieces.front().range.low, pieces.back().range.high);
  }
}

auto WaysInWindows::WindowsThatReach(IntegerRange numbers) const
    -> std::vector<std::size_t> {
  std::vector<std::size_t> out;
  ForEachThatReaches(numbers, [&](std::size_t i) {
    out.push_back(i);
    return true;
  });
  return out;
}

auto WaysInWindows::At(Integer number) const -> Natural {
  Natural ways;
  ForEachThatReaches({.low = number, .high = number}, [&](std::size_t i) {
    ways = ways + (windows[i].times * of->SumOver(windows[i].At(number)));
    return true;
  });
  return ways;
}

auto WaysInWindows::AtEach(IntegerRange numbers, std::size_t& words) const
    -> std::optional<std::vector<Natural>> {
  if (CountOf(numbers) > static_cast<Integer>(words)) {
    return std::nullopt;
  }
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
  const Window& each = windows[window];
  for (Integer number = numbers.low; number <= numbers.high;) {
    const IntegerRange here = each.At(number);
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
      count = numbers.high - number + 1;
      for (const MovingNumber& edge : {each.low, each.high}) {
        const Integer at = edge.At(number);
        if (edge.slope > 0) {
          count = std::min(count, ((piece->range.high - at) / edge.slope) + 1);
        } else if (edge.slope < 0) {
          count = std::min(count, ((at - piece->range.low) / -edge.slope) + 1);
        }
      }
      of->AddRunOver(
          *piece, *listed, each, number,
          out.first(static_cast<std::size_t>(count) * width));
    }
    const std::size_t read = of->WordsReadOver(here) +
                             (static_cast<std::size_t>(count) * of->words_ / 2);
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
  for (const auto& [low, high, times] : windows) {
    if (low.slope != high.slope) {
      most = most + (times * of->Total());
      continue;
    }
    const Natural numbers =
        NaturalOf(((high.at_zero - low.at_zero) / of->Stride()) + 1);
    most = most + (times * std::min(of->Total(), of->Most() * numbers));
  }
  return most;
}

auto WaysInWindows::MostOver(IntegerRange range) const -> Natural {
  if (of->Stride() != 1) {
    return Most();
  }
  // Whatever a window has at one of the numbers lies where it reaches over all
  // of them.
  Natural most;
  ForEachThatReaches(range, [&](std::size_t i) {
    const IntegerRange first = windows[i].At(range.low);
    const IntegerRange last = windows[i].At(range.high);
    most = most +
           (windows[i].times * of->SumOver(
                                   {.low = std::min(first.low, last.low),
                                    .high = std::max(first.high, last.high)}));
    return true;
  });
  return most;
}

auto WaysInWindows::Draw(
    Integer number, const Natural& ways, DrawRng& rng) const -> Taken {
  Natural rank = Natural::DrawBelow(rng, ways);
  std::optional<Taken> taken;
  ForEachThatReaches({.low = number, .high = number}, [&](std::size_t i) {
    const Window& window = windows[i];
    const IntegerRange here = window.At(number);
    const bool counts_once = window.times == Natural{1};
    // What is left after every other window is in the last one.
    if (i + 1 == windows.size() && counts_once) {
      taken = {.window = i, .number = of->NumberAt(here, rank)};
      return false;
    }
    const Natural once = of->SumOver(here);
    const Natural of_window = window.times * once;
    if (rank < of_window) {
      taken = {
          .window = i,
          .number = of->NumberAt(
              here, counts_once ? rank : Natural::DrawBelow(rng, once))};
      return false;
    }
    rank = rank - of_window;
    return true;
  });
  if (!taken.has_value()) {
    FailNoNumber();
  }
  return *taken;
}

auto WaysOfSum::AtEach(IntegerRange numbers, std::size_t& words) const
    -> std::optional<std::vector<Natural>> {
  if (CountOf(numbers) > static_cast<Integer>(words)) {
    return std::nullopt;
  }
  const auto count = static_cast<std::size_t>(CountOf(numbers));
  if (each->pieces_.empty() || rest->pieces_.empty()) {
    return std::vector<Natural>(count);
  }
  // What `rest` has is read from its far end back, the way the numbers of
  // `each` lead on, by how far before that end a number lies.
  const bool rises = times > 0;
  const IntegerRange reach{
      .low = rest->pieces_.front().range.low,
      .high = rest->pieces_.back().range.high};
  const auto before_end = [&](Integer number) {
    return rises ? reach.high - number : number - reach.low;
  };
  const Integer apart = rises ? times : -times;
  const Integer furthest = rises ? numbers.low : numbers.high;
  const Integer length = std::max<Integer>(
      before_end(furthest + (times * each->pieces_.front().range.low)) + 1, 0);

  // How many times a sum counts: a polynomial's coefficient, below zero too.
  struct Coefficient {
    std::vector<std::uint64_t> magnitude;
    bool negative = false;
  };
  const Natural most =
      std::min(each->Total() * rest->Most(), each->Most() * rest->Total());
  const std::size_t width = (most.BitLength() / kWordBits) + 1;
  const std::size_t bits = width * kWordBits;
  const auto coefficient_of = [&](Words wrapped) {
    Coefficient out{
        .magnitude = {wrapped.begin(), wrapped.end()},
        .negative = (wrapped.back() >> (kWordBits - 1)) != 0};
    if (out.negative) {
      value::detail::SubWords(Words{}, wrapped, std::span(out.magnitude), bits);
    }
    while (!out.magnitude.empty() && out.magnitude.back() == 0) {
      out.magnitude.pop_back();
    }
    return out;
  };

  // The ways of `each` from a number on, as what each term is times; and what
  // takes them away again from the end of a piece on, where `rest` reaches it.
  struct Run {
    Integer from = 0;
    std::vector<Coefficient> terms;
  };
  std::vector<Run> runs;
  std::size_t most_terms = 0;
  Integer listed_numbers = 0;
  Integer cost = 0;
  const auto most_cost = static_cast<Integer>(words);
  for (const WaysByNumber::Piece& piece : each->pieces_) {
    const auto* sums = std::get_if<WaysByNumber::Polynomial>(&piece.sums);
    if (sums == nullptr) {
      listed_numbers += CountOf(piece.range);
      continue;
    }
    // A sum's terms are the ways' and those with one more to choose.
    const std::size_t terms = (sums->coefficients.size() / each->words_) - 1;
    most_terms = std::max(most_terms, terms);
    const Integer end = piece.range.high + 1;
    const bool ends = before_end(furthest + (times * end)) >= 0;
    cost += CountOf(numbers) * static_cast<Integer>(terms) * (ends ? 2 : 1);
    cost += ends ? CountOf(piece.range) * static_cast<Integer>(terms) : 0;
    if (cost > most_cost) {
      return std::nullopt;
    }
    std::vector<std::uint64_t> ways(terms * width, 0);
    const auto term = [&](std::size_t k) {
      return std::span(ways).subspan(k * width, width);
    };
    for (std::size_t k = 0; k < terms; ++k) {
      const Words held =
          Words(sums->coefficients).subspan(k * each->words_, each->words_);
      const bool negative = (held.back() >> (kWordBits - 1)) != 0;
      std::ranges::fill(term(k), negative ? ~std::uint64_t{0} : 0);
      std::ranges::copy(
          held.first(std::min(held.size(), width)), term(k).begin());
      if (k > 0) {
        value::detail::SubWords(
            Words(term(k)), Words(term(k - 1)), term(k), bits);
      }
    }
    Run run{.from = piece.range.low, .terms = {}};
    for (std::size_t k = 0; k < terms; ++k) {
      run.terms.push_back(coefficient_of(term(k)));
    }
    runs.push_back(std::move(run));
    if (!ends) {
      continue;
    }
    // One number further on, a choice of so many is one of as many and one of
    // one less.
    for (Integer i = 0; i < CountOf(piece.range); ++i) {
      for (std::size_t k = 0; k + 1 < terms; ++k) {
        value::detail::AddWords(
            Words(term(k)), Words(term(k + 1)), term(k), bits);
      }
    }
    Run after{.from = end, .terms = {}};
    for (std::size_t k = 0; k < terms; ++k) {
      after.terms.push_back(coefficient_of(term(k)));
      after.terms.back().negative = !after.terms.back().negative;
    }
    runs.push_back(std::move(after));
  }
  cost += (length * static_cast<Integer>(most_terms + 1)) +
          (listed_numbers * CountOf(numbers));
  if (cost > most_cost / static_cast<Integer>(width)) {
    return std::nullopt;
  }
  words -= static_cast<std::size_t>(cost) * width;

  const auto size = static_cast<std::size_t>(length);
  const auto stride = static_cast<std::size_t>(std::min(apart, length));
  std::vector<std::uint64_t> ways(size * width, 0);
  const auto at = [&](std::vector<std::uint64_t>& of, std::size_t i) {
    return std::span(of).subspan(i * width, width);
  };
  const Integer reached = std::min(length, CountOf(reach));
  if (reached > 0) {
    const auto of_rest = WaysOfNumber(rest, {.at_zero = 0, .slope = 1})
                             .AtEach(
                                 rises ? IntegerRange{.low = reach.high -
                                                             reached + 1,
                                                      .high = reach.high}
                                       : IntegerRange{.low = reach.low,
                                                      .high = reach.low +
                                                              reached - 1},
                                 words);
    if (!of_rest.has_value()) {
      return std::nullopt;
    }
    for (std::size_t i = 0; i < of_rest->size(); ++i) {
      const Words held =
          (*of_rest)[rises ? of_rest->size() - 1 - i : i].Words();
      std::ranges::copy(
          held.first(std::min(held.size(), width)), at(ways, i).begin());
    }
  }

  std::vector<std::uint64_t> out(count * width, 0);
  std::vector<std::uint64_t> product(width);
  // Adds to every number `by` times what `of` has of where `from` leads it.
  const auto add = [&](Words by, bool negative, Integer from,
                       std::vector<std::uint64_t>& of) {
    if (by.empty()) {
      return;
    }
    for (std::size_t i = 0; i < count; ++i) {
      const Integer place =
          before_end(numbers.low + static_cast<Integer>(i) + (times * from));
      if (place < 0) {
        continue;
      }
      value::detail::MulWords(
          by, Words(at(of, static_cast<std::size_t>(place))), product, bits);
      const auto sum = at(out, i);
      if (negative) {
        value::detail::SubWords(Words(sum), Words(product), sum, bits);
      } else {
        value::detail::AddWords(Words(sum), Words(product), sum, bits);
      }
    }
  };
  for (const WaysByNumber::Piece& piece : each->pieces_) {
    if (std::holds_alternative<WaysByNumber::Listed>(piece.sums)) {
      for (Integer from = piece.range.low; from <= piece.range.high; ++from) {
        add(each->SumOver({.low = from, .high = from}).Words(), false, from,
            ways);
      }
    }
  }
  for (std::size_t k = 0; k < most_terms; ++k) {
    // Each number's sum is that of the one as far on as a number of `each`
    // leads and what that one has: its own ways first, and then its sum of the
    // order before.
    std::vector<std::uint64_t> sums(
        k == 0 ? ways : std::vector(ways.size(), 0UL));
    for (std::size_t i = stride; i < size; ++i) {
      value::detail::AddWords(
          Words(at(sums, i)), Words(at(sums, i - stride)), at(sums, i), bits);
      if (k > 0) {
        value::detail::AddWords(
            Words(at(sums, i)), Words(at(ways, i - stride)), at(sums, i), bits);
      }
    }
    ways = std::move(sums);
    for (const Run& run : runs) {
      if (k < run.terms.size()) {
        add(run.terms[k].magnitude, run.terms[k].negative, run.from, ways);
      }
    }
  }
  std::vector<Natural> each_number;
  each_number.reserve(count);
  for (std::size_t i = 0; i < count; ++i) {
    each_number.push_back(Natural::FromWords(at(out, i)));
  }
  return each_number;
}

auto WaysOfSum::Draw(
    Integer number, const Natural& ways, DrawRng& rng, std::size_t& words) const
    -> Integer {
  constexpr Integer kReadAtOnce = 64;
  constexpr std::size_t kUnbounded = std::numeric_limits<std::size_t>::max();
  const MovingNumber led_to{.at_zero = number, .slope = times};
  const WaysInWindows of_each = WaysOfNumber(each, {.at_zero = 0, .slope = 1});
  const WaysInWindows of_rest = WaysOfNumber(rest, led_to);
  const IntegerRange leads_there = DividedBy(
      {.low = rest->pieces_.front().range.low - number,
       .high = rest->pieces_.back().range.high - number},
      times);
  // Where a number led to is drawn by the ways `rest` has of it, and kept as
  // often as the ways of the one that leads there are of the most any has, each
  // is kept as likely as it has ways. How many are drawn on average until one
  // is kept is known before the first, and where that is many, the numbers are
  // gone through instead.
  constexpr std::uint64_t kMostDrawn = 16;
  const IntegerRange own_reach{
      .low = std::max(each->pieces_.front().range.low, leads_there.low),
      .high = std::min(each->pieces_.back().range.high, leads_there.high)};
  const IntegerRange led_reach{
      .low = led_to.At(times > 0 ? own_reach.low : own_reach.high),
      .high = led_to.At(times > 0 ? own_reach.high : own_reach.low)};
  const Natural together = rest->SumOver(led_reach);
  if (together * each->Most() <= ways * Natural{kMostDrawn}) {
    while (true) {
      const Integer led =
          rest->NumberAt(led_reach, Natural::DrawBelow(rng, together)) - number;
      if (led % times == 0 &&
          Natural::DrawBelow(rng, each->Most()) < of_each.At(led / times)) {
        return led / times;
      }
    }
  }
  Natural rank = Natural::DrawBelow(rng, ways);
  for (const WaysByNumber::Piece& piece : each->pieces_) {
    const Integer last = std::min(piece.range.high, leads_there.high);
    for (Integer from = std::max(piece.range.low, leads_there.low);
         from <= last; from += kReadAtOnce) {
      const IntegerRange some{
          .low = from, .high = std::min(from + kReadAtOnce - 1, last)};
      std::size_t left = kUnbounded;
      const auto own = of_each.AtEach(some, left);
      const auto further = of_rest.AtEach(some, left);
      words += kUnbounded - left;
      for (std::size_t i = 0; i < own->size(); ++i) {
        const Natural both = (*own)[i] * (*further)[i];
        if (rank < both) {
          return from + static_cast<Integer>(i);
        }
        rank = rank - both;
      }
    }
  }
  FailNoNumber();
}

auto WaysByNumber::Of(
    std::span<const Product> products, Integer stride, CountingBudget& budget)
    -> std::optional<WaysByNumber> {
  // About how many words finding what the factors have at one of `range` reads.
  const auto reads_at = [](std::span<const WaysInWindows* const> factors,
                           const IntegerRange& range) {
    std::size_t reads = 1;
    for (const WaysInWindows* const factor : factors) {
      for (const std::size_t i : factor->WindowsThatReach(range)) {
        reads += factor->of->WordsReadOver(factor->windows[i].At(range.low));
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
  std::size_t terms = 1;
  std::vector<std::vector<Stretch>> stretches;
  stretches.reserve(products.size());
  for (const Product& product : products) {
    for (const IntegerRange& range : product.numbers) {
      count = count + NaturalOf(CountOf(range));
    }
    Natural most{1};
    for (const WaysInWindows* const factor : product.factors) {
      most = most * factor->Most();
    }
    out.most_ = std::max(out.most_, most);
    auto cut = StretchesOf(product, stride, budget.read);
    if (!cut.has_value()) {
      return std::nullopt;
    }
    for (const Stretch& stretch : *cut) {
      terms = std::max(terms, stretch.terms.value_or(1));
    }
    stretches.push_back(*std::move(cut));
  }
  // A coefficient is at most as many times what the ways are as there are ways
  // to choose of its terms, and has a sign.
  out.words_ =
      ((out.most_ * count).BitLength() + terms + 2 + kWordBits - 1) / kWordBits;
  for (std::size_t i = 0; i < products.size(); ++i) {
    const std::span<const WaysInWindows* const> factors = products[i].factors;
    for (const Stretch& stretch : stretches[i]) {
      const Integer made = stretch.terms.has_value() ? Integer{*stretch.terms}
                                                     : CountOf(stretch.range);
      const Integer allowed = budget.kept;
      if (made > allowed) {
        return std::nullopt;
      }
      const auto values = static_cast<std::size_t>(made);
      // And how many ways there are below it.
      if (!spend(budget.kept, values + 1, out.words_)) {
        return std::nullopt;
      }
      if (!stretch.terms.has_value()) {
        if (!out.AddListed(stretch.range, factors, budget.read)) {
          return std::nullopt;
        }
        continue;
      }
      // Each difference is of two of the order before, of which there is one
      // more.
      if (!spend(
              budget.read, values,
              reads_at(factors, stretch.range) + (values * out.words_ / 2))) {
        return std::nullopt;
      }
      out.AddPolynomial(stretch, factors);
    }
  }
  out.most_ = std::min(out.most_, out.total_);
  out.FindFormulas();
  out.FindCountsToASum();
  return out;
}

auto WaysByNumber::Of(
    const WaysOfSum& sum, IntegerRange numbers, CountingBudget& budget)
    -> std::optional<WaysByNumber> {
  auto ways = sum.AtEach(numbers, budget.read);
  if (!ways.has_value()) {
    return std::nullopt;
  }
  WaysByNumber out;
  Natural total;
  for (const Natural& of_number : *ways) {
    total = total + of_number;
    out.most_ = std::max(out.most_, of_number);
  }
  out.words_ = (total.BitLength() / kWordBits) + 1;
  // The ways of each number, and how many there are below them all.
  const std::size_t kept = ways->size() + 1;
  if (kept > budget.kept / out.words_) {
    return std::nullopt;
  }
  budget.kept -= kept * out.words_;
  out.List(numbers, *std::move(ways));
  out.FindFormulas();
  out.FindCountsToASum();
  return out;
}

auto WaysByNumber::StretchesOf(
    const Product& product, Integer stride, std::size_t& words)
    -> std::optional<std::vector<Stretch>> {
  const auto& [numbers, factors] = product;
  const auto is_listed = [](const IntegerRange& range) {
    return range.high - range.low < kNumbersListed;
  };
  const bool all_listed = std::ranges::all_of(numbers, is_listed);
  // How many ends of pieces the edges of the factors' windows may meet.
  std::size_t meetings = numbers.size();
  for (const WaysInWindows* const factor : factors) {
    meetings +=
        all_listed ? 0 : factor->windows.size() * factor->of->pieces_.size();
  }
  if (meetings > words) {
    return std::nullopt;
  }
  words -= meetings;

  // Whether where whole strides from the least of a window lie among the
  // numbers `factor` is of stays the same as the window moves.
  const auto moves_by_strides = [](const WaysInWindows& factor,
                                   const WaysInWindows::Window& window) {
    return window.low.slope % factor.of->stride_ == 0;
  };
  std::vector<Integer> cuts;
  const auto cut = [&](const MovingNumber& edge, Integer end) {
    if (edge.slope != 0) {
      cuts.push_back(edge.Crossing(end));
    }
  };
  for (const WaysInWindows* const factor : factors) {
    if (all_listed) {
      break;
    }
    const Integer apart = factor->of->stride_;
    for (const WaysInWindows::Window& window : factor->windows) {
      if (moves_by_strides(*factor, window)) {
        for (const Formula& formula : factor->of->formulas_) {
          cut(window.low, formula.from + apart);
          cut(window.high, formula.from);
        }
        continue;
      }
      for (const Piece& piece : factor->of->pieces_) {
        for (const MovingNumber& edge : {window.low, window.high}) {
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
      [&](const WaysInWindows& factor, Integer number,
          std::span<const std::size_t> windows) -> std::optional<std::size_t> {
    std::size_t terms = 1;
    const auto terms_at = [](const Piece& piece) {
      const auto* sums = std::get_if<Polynomial>(&piece.sums);
      return sums == nullptr ? std::nullopt : std::optional(sums->near.size());
    };
    const Integer apart = factor.of->stride_;
    for (const std::size_t i : windows) {
      const WaysInWindows::Window& moving = factor.windows[i];
      const IntegerRange window = moving.At(number);
      if (!moves_by_strides(factor, moving)) {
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
      // The sum up to an edge that stays where it is is one number.
      const auto formula_at = [&](const MovingNumber& edge, Integer at) {
        return edge.slope == 0 ? nullptr : factor.of->FormulaAt(at);
      };
      const Piece* low = formula_at(moving.low, window.low - apart);
      const Piece* high = formula_at(moving.high, window.high);
      for (const Piece* edge : {low, high}) {
        if (edge == nullptr) {
          continue;
        }
        const auto here = terms_at(*edge);
        if (!here.has_value()) {
          return std::nullopt;
        }
        // The difference of two sums of one polynomial, as far apart wherever
        // they are, has a term less.
        const bool alike = low == high && moving.low.slope == moving.high.slope;
        terms = std::max(terms, alike ? *here - 1 : *here);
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
      for (const WaysInWindows* const factor : factors) {
        const auto windows =
            factor->WindowsThatReach({.low = from, .high = to});
        // Each of them has two edges to look up.
        const std::size_t read = 1 + (2 * windows.size());
        if (read > words) {
          return std::nullopt;
        }
        words -= read;
        const auto of_factor = terms_of(*factor, from, windows);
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
  // A range meets no more pieces than it has numbers, and where the stride is
  // one those between the first and the last are one count.
  const auto met = static_cast<std::size_t>(std::min(
      static_cast<Integer>(
          stride_ == 1 ? std::min<std::size_t>(pieces_.size(), 3)
                       : pieces_.size()),
      ((range.high - range.low) / stride_) + 1));
  // The sum at an edge that lies where the sums stay what they are is one
  // count.
  const std::size_t edges =
      (FormulaAt(range.low - stride_) == nullptr ? 0U : 1U) +
      (FormulaAt(range.high) == nullptr ? 0U : 1U);
  return words_ * ((edges * counts_to_a_sum_) + met);
}

auto WaysByNumber::AddListed(
    IntegerRange range, std::span<const WaysInWindows* const> factors,
    std::size_t& words) -> bool {
  std::vector<Natural> ways;
  for (const WaysInWindows* const factor : factors) {
    auto of_factor = factor->AtEach(range, words);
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
  List(range, std::move(ways));
  return true;
}

void WaysByNumber::List(IntegerRange range, std::vector<Natural> ways) {
  Listed listed;
  Natural before = total_;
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
       .last = std::move(ways.back()),
       .before = std::move(before)});
}

void WaysByNumber::AddPolynomial(
    const Stretch& stretch, std::span<const WaysInWindows* const> factors) {
  const std::size_t width = words_ * kWordBits;
  std::size_t terms = *stretch.terms;
  // The ways of the first numbers, one more word for each term the sums have.
  std::vector<std::uint64_t> words((terms + 1) * words_, 0);
  const auto term = [&](std::size_t k) {
    return std::span(words).subspan(k * words_, words_);
  };
  for (std::size_t k = 0; k < terms; ++k) {
    Natural ways{1};
    for (const WaysInWindows* const factor : factors) {
      ways = ways * factor->At(stretch.range.low + static_cast<Integer>(k));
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
  Natural before = total_;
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
       .last = std::move(last),
       .before = std::move(before)});
}

auto WaysByNumber::PiecesFrom(Integer number) const -> std::span<const Piece> {
  const auto first = std::ranges::lower_bound(
      pieces_, number, {}, [](const Piece& each) { return each.range.high; });
  return {first, pieces_.end()};
}

auto WaysByNumber::PiecesOver(IntegerRange range) const
    -> std::span<const Piece> {
  const std::span<const Piece> from = PiecesFrom(range.low);
  const auto past = std::ranges::upper_bound(
      from, range.high, {}, [](const Piece& each) { return each.range.low; });
  return {from.begin(), past};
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
  if (stride_ == 1) {
    range.low = std::max(range.low, piece.range.low);
    range.high = std::min(range.high, piece.range.high);
    return range.low <= range.high ? std::optional(range) : std::nullopt;
  }
  if (range.low < piece.range.low) {
    range.low += CeilingOf(piece.range.low - range.low, stride_) * stride_;
  }
  if (range.high > piece.range.high) {
    range.high =
        range.low + (FloorOf(piece.range.high - range.low, stride_) * stride_);
  }
  return range.low <= range.high ? std::optional(range) : std::nullopt;
}

auto WaysByNumber::SumUpTo(Integer number) const -> Natural {
  const auto after = std::ranges::upper_bound(
      pieces_, number, {}, [](const Piece& each) { return each.range.low; });
  if (after == pieces_.begin()) {
    return {};
  }
  const Piece& piece = *std::prev(after);
  return piece.before + SumTo(piece, std::min(number, piece.range.high));
}

auto WaysByNumber::SumOver(IntegerRange range) const -> Natural {
  if (stride_ == 1) {
    return SumUpTo(range.high) - SumUpTo(range.low - 1);
  }
  std::vector<std::uint64_t> ways(words_, 0);
  AddOver(range, ways);
  return Natural::FromWords(ways);
}

void WaysByNumber::AddOver(
    IntegerRange range, std::span<std::uint64_t> ways) const {
  const std::span<const Piece> pieces = PiecesOver(range);
  if (stride_ > 1 || pieces.size() <= 2) {
    for (const Piece& piece : pieces) {
      AddOver(piece, range, ways);
    }
    return;
  }
  // Every piece between the first and the last has all of its numbers there.
  const Piece& first = pieces.front();
  const Natural between = pieces.back().before - (first.before + first.last);
  value::detail::AddWords(
      Words(ways), between.Words(), ways, ways.size() * kWordBits);
  AddOver(first, range, ways);
  AddOver(pieces.back(), range, ways);
}

void WaysByNumber::AddOver(
    const Piece& piece, IntegerRange range,
    std::span<std::uint64_t> ways) const {
  const std::size_t width = ways.size() * kWordBits;
  const auto part = PartIn(piece, range);
  if (!part.has_value()) {
    return;
  }
  if (const auto* listed = std::get_if<Listed>(&piece.sums)) {
    const Integer below = part->low - stride_;
    value::detail::AddWords(
        Words(ways), SumIn(*listed, part->high - piece.range.low), ways, width);
    if (below >= piece.range.low) {
      value::detail::SubWords(
          Words(ways), SumIn(*listed, below - piece.range.low), ways, width);
    }
    return;
  }
  const Natural sum = SumTo(piece, part->high) - SumBelow(piece, part->low);
  value::detail::AddWords(Words(ways), sum.Words(), ways, width);
}

void WaysByNumber::AddRunOver(
    const Piece& piece, const Listed& listed,
    const WaysInWindows::Window& window, Integer number,
    std::span<std::uint64_t> ways) const {
  const std::vector<std::uint64_t> none(words_, 0);
  Integer above = window.high.At(number) - piece.range.low;
  Integer below = window.low.At(number) - stride_ - piece.range.low;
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
    above += window.high.slope;
    below += window.low.slope;
  }
}

auto WaysByNumber::SumIn(const Listed& listed, Integer above) const
    -> std::span<const std::uint64_t> {
  return Words(listed.sums)
      .subspan(static_cast<std::size_t>(above) * words_, words_);
}

auto WaysByNumber::NumberAt(IntegerRange range, Natural rank) const -> Integer {
  if (stride_ == 1) {
    // Counted from the least number of all, a rank tells its piece.
    const Natural from_all = rank + SumUpTo(range.low - 1);
    const auto after = std::ranges::upper_bound(
        pieces_, from_all, {},
        [](const Piece& each) -> const Natural& { return each.before; });
    const Piece* const piece =
        after == pieces_.begin() ? nullptr : &*std::prev(after);
    const auto part = piece == nullptr ? std::nullopt : PartIn(*piece, range);
    if (!part.has_value()) {
      FailNoNumber();
    }
    return FirstPast(*piece, *part, from_all - piece->before);
  }
  for (const Piece& piece : PiecesOver(range)) {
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
            return Evaluate(sums, StridesIn(above));
          }},
      piece.sums);
}

auto WaysByNumber::SumBelow(const Piece& piece, Integer number) const
    -> Natural {
  return number - stride_ < piece.range.low ? Natural{}
                                            : SumTo(piece, number - stride_);
}

auto WaysByNumber::EvaluateInWord(const Polynomial& sums, Integer strides)
    -> std::optional<std::uint64_t> {
  std::uint64_t out = 0;
  unsigned __int128 choices = 1;
  const std::size_t terms = sums.coefficients.size();
  for (std::size_t k = 0; k < terms; ++k) {
    // What is past a word cancels out over all the terms.
    out += sums.coefficients[k] * static_cast<std::uint64_t>(choices);
    const Integer left = strides - static_cast<Integer>(k);
    if (left <= 0 || k + 1 == terms) {
      break;
    }
    if (__builtin_mul_overflow(
            choices, static_cast<unsigned __int128>(left), &choices)) {
      return std::nullopt;
    }
    if (k > 0) {
      choices /= k + 1;
    }
  }
  return out;
}

auto WaysByNumber::Evaluate(const Polynomial& sums, Integer strides) const
    -> Natural {
  if (words_ == 1) {
    if (const auto sum = EvaluateInWord(sums, strides)) {
      return Natural{*sum};
    }
  }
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
  const Integer strides = StridesIn(range.high - range.low);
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
            const Integer first = StridesIn(above);
            const Integer length = StridesIn(CountOf(piece.range) - 1) + 1;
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
  // Numbers of as many ways each are gone past by one division.
  if (words_ == 1 && sums.coefficients.size() <= 2) {
    const std::uint64_t wanted = rank.IsZero() ? 0 : rank.Words().front();
    const std::uint64_t at_least = sums.coefficients.front();
    return wanted < at_least
               ? strides.low
               : std::max<Integer>(
                     strides.low,
                     ((wanted - at_least) / sums.coefficients.back()) + 1);
  }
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
        sizeof(Piece) + piece.last.HeldBytes() + piece.before.HeldBytes() +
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
