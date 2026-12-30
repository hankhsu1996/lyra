#include "tests/framework/random_form.hpp"

#include <algorithm>
#include <array>
#include <bit>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <format>
#include <functional>
#include <iterator>
#include <map>
#include <numeric>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace lyra::test {

namespace {

using Values = std::vector<std::uint64_t>;
using Shape = FormVariable::Shape;

auto LargestOf(unsigned width) -> std::uint64_t {
  return ~std::uint64_t{0} >> (64 - width);
}

// A number past what one word holds, as a sum or a product of words is.
using WideNumber = unsigned __int128;
auto Product(std::uint64_t a, std::uint64_t b) -> WideNumber {
  return WideNumber{a} * b;
}
auto Sum(const Values& values) -> WideNumber {
  return std::accumulate(values.begin(), values.end(), WideNumber{0});
}

// Whether `holds` answers so of each place below `count`.
template <class Holds>
auto AllPlaces(std::size_t count, const Holds& holds) -> bool {
  for (std::size_t i = 0; i < count; ++i) {
    if (!holds(i)) {
      return false;
    }
  }
  return true;
}
// Whether `holds` answers so of each element and the one before it.
template <class Holds>
auto AllNeighbours(const Values& x, const Holds& holds) -> bool {
  return AllPlaces(
      x.size(), [&](std::size_t i) { return i == 0 || holds(x[i - 1], x[i]); });
}
auto Increasing(const Values& x) -> bool {
  return AllNeighbours(x, std::less<>());
}
auto AllDiffer(const Values& x) -> bool {
  return std::set<std::uint64_t>(x.begin(), x.end()).size() == x.size();
}
auto IsIn(std::uint64_t value, std::uint64_t low, std::uint64_t high) -> bool {
  return low <= value && value <= high;
}

template <class Make>
auto Generate(std::size_t count, const Make& make) -> Values {
  Values out;
  out.reserve(count);
  for (std::size_t i = 0; i < count; ++i) {
    out.push_back(make(i));
  }
  return out;
}
auto Between(NumberSource& from, std::uint64_t low, std::uint64_t high)
    -> std::uint64_t {
  return low + from.Below(high - low + 1);
}
// A number below `end` other than `barred`, which is below it too.
auto BelowExcept(NumberSource& from, std::uint64_t end, std::uint64_t barred)
    -> std::uint64_t {
  const std::uint64_t at = from.Below(end - 1);
  return at + (at >= barred ? 1 : 0);
}

// How many ways there are of taking `taken` things out of `of`.
auto Binomial(double of, std::size_t taken) -> double {
  double ways = 1;
  for (std::size_t i = 0; i < taken; ++i) {
    ways *= (of - static_cast<double>(i)) / static_cast<double>(i + 1);
  }
  return std::max(ways, 0.0);
}
// `taken` different numbers below `end`, in order (Floyd's algorithm; Bentley
// and Floyd, CACM 1987).
auto Subset(NumberSource& from, std::uint64_t end, std::size_t taken)
    -> Values {
  std::set<std::uint64_t> out;
  for (std::uint64_t last = end - taken; last < end; ++last) {
    if (!out.insert(from.Below(last + 1)).second) {
      out.insert(last);
    }
  }
  return {out.begin(), out.end()};
}
template <class T>
void Shuffle(NumberSource& from, std::vector<T>& values) {
  for (std::size_t left = values.size(); left > 1; --left) {
    std::swap(values[left - 1], values[from.Below(left)]);
  }
}
// The place below `count` a weight falls at.
template <class Weight>
auto Pick(NumberSource& from, std::size_t count, const Weight& weight)
    -> std::size_t {
  std::vector<double> up_to;
  up_to.reserve(count);
  double sum = 0;
  for (std::size_t i = 0; i < count; ++i) {
    up_to.push_back(sum += weight(i));
  }
  const double at = from.Fraction() * sum;
  return static_cast<std::size_t>(
      std::ranges::upper_bound(up_to, at) - up_to.begin());
}
// `count` numbers whose sum is `total`: the gaps between as many bars less one
// set among that many stars.
auto WithTotal(NumberSource& from, std::size_t count, std::uint64_t total)
    -> Values {
  Values bars = Subset(from, total + count - 1, count - 1);
  bars.push_back(total + count - 1);
  std::uint64_t past = 0;
  return Generate(count, [&](std::size_t i) {
    const std::uint64_t gap = bars[i] - past;
    past = bars[i] + 1;
    return gap;
  });
}
// `count` numbers whose sum is at most `total`.
auto WithinTotal(NumberSource& from, std::size_t count, std::uint64_t total)
    -> Values {
  Values out = WithTotal(from, count + 1, total);
  out.pop_back();
  return out;
}
// `count` numbers of `least` to `most`, added up to `limit` at most, the one at
// place `i` counting `1 + i * step` times.
struct Addends {
  std::size_t count = 0;
  std::size_t least = 0;
  std::size_t most = 0;
  std::size_t step = 0;
  std::size_t limit = 0;

  auto operator<=>(const Addends&) const = default;

  [[nodiscard]] auto Times(std::size_t i) const -> std::size_t {
    return 1 + (i * step);
  }
};
// How many ways the first of the numbers make each total, by how many of them
// there are. Every draw of one size asks the same, so it is kept.
auto WaysToTotal(const Addends& of) -> const std::vector<std::vector<double>>& {
  static std::map<Addends, std::vector<std::vector<double>>> kept;
  const auto [entry, added] = kept.try_emplace(of);
  std::vector<std::vector<double>>& ways = entry->second;
  if (added) {
    ways.emplace_back(of.limit + 1, 0).front() = 1;
    for (std::size_t i = 0; i < of.count; ++i) {
      std::vector<double> next(of.limit + 1, 0);
      for (std::size_t total = 0; total <= of.limit; ++total) {
        for (std::size_t value = of.least;
             value <= of.most && value * of.Times(i) <= total; ++value) {
          next[total] += ways.back()[total - (value * of.Times(i))];
        }
      }
      ways.push_back(std::move(next));
    }
  }
  return ways;
}
auto ValuesWithTotal(NumberSource& from, const Addends& of, std::size_t total)
    -> Values {
  const auto& ways = WaysToTotal(of);
  Values out(of.count);
  for (std::size_t i = of.count; i-- > 0;) {
    out[i] = Pick(
        from, std::min(of.most, total / of.Times(i)) + 1,
        [&](std::size_t value) {
          return value < of.least ? 0 : ways[i][total - (value * of.Times(i))];
        });
    total -= out[i] * of.Times(i);
  }
  return out;
}

// Regions of 1 to `most`, none meeting another and each ending before `end`:
// their starts, and their lengths.
auto Regions(
    NumberSource& from, std::size_t count, std::size_t most, std::uint64_t end,
    bool any_order) -> FormValues {
  const Addends covering{
      .count = count,
      .least = 1,
      .most = most,
      .step = 0,
      .limit = count * most};
  const std::vector<double>& ways = WaysToTotal(covering).back();
  const std::size_t room = end - 1;
  const std::size_t total = Pick(from, ways.size(), [&](std::size_t covered) {
    return covered <= room
               ? ways[covered] *
                     Binomial(
                         static_cast<double>(room - covered + count), count)
               : 0;
  });
  const Values lengths = ValuesWithTotal(from, covering, total);
  const Values gaps = WithinTotal(from, count, room - total);
  std::vector<std::pair<std::uint64_t, std::uint64_t>> regions;
  std::uint64_t at = 0;
  for (std::size_t i = 0; i < count; ++i) {
    regions.emplace_back(at + gaps[i], lengths[i]);
    at += gaps[i] + lengths[i];
  }
  if (any_order) {
    Shuffle(from, regions);
  }
  FormValues out(2);
  for (const auto& [start, length] : regions) {
    out[0].push_back(start);
    out[1].push_back(length);
  }
  return out;
}

// `count` numbers from `first` on, and the largest another may be for its
// product with the first of them to be within a limit. With one of the rest it
// may be past the limit, so a draw from these is kept where it is not.
struct Factors {
  std::uint64_t first = 0;
  std::uint64_t count = 0;
  std::uint64_t others = 0;
};
// The numbers of 1 up to the largest of `width` bits, those of one bit length
// together.
auto FactorsWithin(std::uint64_t limit, unsigned width)
    -> std::vector<Factors> {
  std::vector<Factors> out;
  for (unsigned bit = 0; bit < width; ++bit) {
    out.push_back(
        {.first = std::uint64_t{1} << bit,
         .count = std::uint64_t{1} << bit,
         .others = std::min(limit >> bit, LargestOf(width))});
  }
  return out;
}
// As many pairs of numbers as there are elements, each product at most `limit`
// and each number at least `least`, 0 or 1.
auto PairsWithin(
    NumberSource& from, const FormSize& size, std::uint64_t limit,
    std::uint64_t least) -> FormValues {
  std::vector<Factors> factors = FactorsWithin(limit, size.width);
  if (least == 0) {
    factors.push_back(
        {.first = 0, .count = 1, .others = LargestOf(size.width)});
  }
  FormValues out(2);
  while (out[0].size() < size.elements) {
    const Factors& of = factors[Pick(from, factors.size(), [&](std::size_t f) {
      return static_cast<double>(factors[f].count) *
             static_cast<double>(factors[f].others + 1 - least);
    })];
    const std::uint64_t one = of.first + from.Below(of.count);
    const std::uint64_t other = Between(from, least, of.others);
    if (Product(one, other) <= limit) {
      out[0].push_back(one);
      out[1].push_back(other);
    }
  }
  return out;
}

auto SingleForms() -> std::vector<RandomForm> {
  const FormVariable x{.name = "x", .bits = std::nullopt};
  const FormVariable y{.name = "y", .bits = std::nullopt};
  return {
      {.name = "range_each",
       .variables = {x},
       .constraints = "foreach (x[i]) x[i] inside {[3 + s : 100 + s]};",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return IsIn(v[0][i], 3 + at.state, 100 + at.state);
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{Generate(at.elements, [&](std::size_t) {
               return Between(from, 3 + at.state, 100 + at.state);
             })};
           }},
      {.name = "ordered",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
                      "x[N-1] <= 200 + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Increasing(v[0]) && v[0].back() <= 200 + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{Subset(from, 201 + at.state, at.elements)};
           }},
      {.name = "ordered_wide",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] >= x[i-1];\n"
                      "x[0] >= s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllNeighbours(v[0], std::less_equal<>()) &&
                    v[0][0] >= at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t values = LargestOf(at.width) + 1 - at.state;
             const Values spread =
                 Subset(from, values + at.elements - 1, at.elements);
             return FormValues{Generate(at.elements, [&](std::size_t i) {
               return spread[i] - i + at.state;
             })};
           }},
      {.name = "neighbours_differ",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] != x[i-1];\n"
                      "x[0] != s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllNeighbours(v[0], std::not_equal_to<>()) &&
                    v[0][0] != at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             std::uint64_t before = at.state;
             return FormValues{Generate(at.elements, [&](std::size_t) {
               return before =
                          BelowExcept(from, LargestOf(at.width) + 1, before);
             })};
           }},
      {.name = "all_differ",
       .variables = {x},
       .constraints = "unique {x};\n"
                      "x[0] != s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllDiffer(v[0]) && v[0][0] != at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             Values out{BelowExcept(from, LargestOf(at.width) + 1, at.state)};
             while (out.size() < at.elements) {
               const std::uint64_t next = from.Bits(at.width);
               if (!std::ranges::contains(out, next)) {
                 out.push_back(next);
               }
             }
             return FormValues{out};
           }},
      {.name = "all_differ_few",
       .variables = {x},
       .constraints = "unique {x};\n"
                      "foreach (x[i]) x[i] < N + 2 + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllDiffer(v[0]) &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return v[0][i] < at.elements + 2 + at.state;
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             Values out = Subset(from, at.elements + 2 + at.state, at.elements);
             Shuffle(from, out);
             return FormValues{out};
           }},
      {.name = "sum_is",
       .variables = {x},
       .constraints = "x.sum() with ((W + 8)'(item)) == 100 + s;",
       .legal = [](const FormValues& v,
                   const FormSize& at) { return Sum(v[0]) == 100 + at.state; },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{WithTotal(from, at.elements, 100 + at.state)};
           }},
      {.name = "sum_wide",
       .variables = {x},
       .constraints =
           "x.sum() with ((W + 8)'(item)) <= ((W + 8)'(1) << W) + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Sum(v[0]) <= (WideNumber{1} << at.width) + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t most = LargestOf(at.width);
             while (true) {
               Values out = WithinTotal(from, at.elements, most + 1 + at.state);
               if (std::ranges::max(out) <= most) {
                 return FormValues{out};
               }
             }
           }},
      {.name = "sum_wraps",
       .variables = {x},
       .constraints = "x.sum() == s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return (Sum(v[0]) & LargestOf(at.width)) == at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             Values out = Generate(at.elements - 1, [&](std::size_t) {
               return from.Bits(at.width);
             });
             out.push_back(
                 static_cast<std::uint64_t>(at.state - Sum(out)) &
                 LargestOf(at.width));
             return FormValues{out};
           }},
      {.name = "sum_weighted",
       .variables = {x},
       .constraints = "x.sum() with ((W + 16)'(item) * (item.index * 3 + 1)) "
                      "<= 1000 + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             WideNumber sum = 0;
             for (std::size_t i = 0; i < at.elements; ++i) {
               sum += Product(v[0][i], (3 * i) + 1);
             }
             return sum <= 1000 + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const Addends of{
                 .count = at.elements,
                 .least = 0,
                 .most = LargestOf(at.width),
                 .step = 3,
                 .limit = 1000 + at.state};
             const std::vector<double>& ways = WaysToTotal(of).back();
             return FormValues{ValuesWithTotal(
                 from, of, Pick(from, ways.size(), [&](std::size_t total) {
                   return ways[total];
                 }))};
           }},
      {.name = "difference",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0)\n"
                      "  (W + 8)'(x[i]) - x[i-1] inside {[1 : 16 + s]};",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllNeighbours(v[0], [&](std::uint64_t a, std::uint64_t b) {
               return a < b && b - a <= 16 + at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const Addends steps{
                 .count = at.elements - 1,
                 .least = 1,
                 .most = 16 + at.state,
                 .step = 0,
                 .limit = (at.elements - 1) * (16 + at.state)};
             const std::vector<double>& ways = WaysToTotal(steps).back();
             const std::uint64_t largest = LargestOf(at.width);
             const std::size_t total =
                 Pick(from, ways.size(), [&](std::size_t t) {
                   return t <= largest
                              ? ways[t] * static_cast<double>(largest - t + 1)
                              : 0;
                 });
             Values out{from.Below(largest - total + 1)};
             for (const std::uint64_t step :
                  ValuesWithTotal(from, steps, total)) {
               out.push_back(out.back() + step);
             }
             return FormValues{out};
           }},
      {.name = "window",
       .variables = {x, y},
       .constraints = "foreach (x[i]) {\n"
                      "  y[i] inside {[1:64]};\n"
                      "  x[i] % 4 == 0;\n"
                      "  (W + 8)'(x[i]) + y[i] < 128 + s;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             const std::uint64_t end = 128 + at.state;
             return AllPlaces(at.elements, [&](std::size_t i) {
               return IsIn(v[1][i], 1, 64) && v[0][i] % 4 == 0 &&
                      v[0][i] < end && v[1][i] < end - v[0][i];
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(2);
             while (out[0].size() < at.elements) {
               const std::uint64_t start = 4 * from.Below(34);
               const std::uint64_t length = Between(from, 1, 64);
               if (start + length < 128 + at.state) {
                 out[0].push_back(start);
                 out[1].push_back(length);
               }
             }
             return out;
           }},
      {.name = "regions_in_order",
       .variables = {x, y},
       .constraints = "foreach (x[i]) {\n"
                      "  y[i] inside {[1:8]};\n"
                      "  (W + 8)'(x[i]) + y[i] < 250 + s;\n"
                      "  if (i > 0) x[i] >= (W + 8)'(x[i-1]) + y[i-1];\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return IsIn(v[1][i], 1, 8) && v[0][i] < 250 + at.state &&
                      v[0][i] + v[1][i] < 250 + at.state &&
                      (i == 0 || v[0][i] >= v[0][i - 1] + v[1][i - 1]);
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return Regions(from, at.elements, 8, 250 + at.state, false);
           }},
      {.name = "regions_apart",
       .variables = {x, y},
       .constraints = "foreach (x[i]) {\n"
                      "  y[i] inside {[1 : 4 + s]};\n"
                      "  (W + 8)'(x[i]) + y[i] < 250;\n"
                      "  foreach (x[j]) if (j < i)\n"
                      "    (x[i] >= (W + 8)'(x[j]) + y[j] ||\n"
                      "     x[j] >= (W + 8)'(x[i]) + y[i]);\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return IsIn(v[1][i], 1, 4 + at.state) && v[0][i] < 250 &&
                      v[0][i] + v[1][i] < 250 &&
                      AllPlaces(
                          i,
                          [&](std::size_t j) {
                            return v[0][i] >= v[0][j] + v[1][j] ||
                                   v[0][j] >= v[0][i] + v[1][i];
                          });
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return Regions(from, at.elements, 4 + at.state, 250, true);
           }},
      {.name = "product_each",
       .variables = {x, y},
       .constraints = "foreach (x[i]) {\n"
                      "  (2 * W)'(x[i]) * y[i] <= 1000 + s;\n"
                      "  x[i] > 0;\n"
                      "  y[i] > 0;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return v[0][i] > 0 && v[1][i] > 0 &&
                      Product(v[0][i], v[1][i]) <= 1000 + at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return PairsWithin(from, at, 1000 + at.state, 1);
           }},
      {.name = "product_wide",
       .variables = {x, y},
       .constraints = "foreach (x[i])\n"
                      "  (2 * W)'(x[i]) * y[i] <= ((2 * W)'(1) << W) + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return Product(v[0][i], v[1][i]) <=
                      (WideNumber{1} << at.width) + at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return PairsWithin(
                 from, at, LargestOf(at.width) + 1 + at.state, 0);
           }},
      {.name = "product_shared",
       .variables =
           {x, {.name = "k", .bits = std::nullopt, .shape = Shape::kOneValue}},
       .constraints = "k > 0;\n"
                      "foreach (x[i]) (2 * W)'(x[i]) * k <= 5000 + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return v[1][0] > 0 && AllPlaces(at.elements, [&](std::size_t i) {
                      return Product(v[0][i], v[1][0]) <= 5000 + at.state;
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t limit = 5000 + at.state;
             const std::vector<Factors> factors =
                 FactorsWithin(limit, at.width);
             while (true) {
               const Factors& of =
                   factors[Pick(from, factors.size(), [&](std::size_t f) {
                     return static_cast<double>(factors[f].count) *
                            std::pow(
                                static_cast<double>(factors[f].others + 1),
                                static_cast<double>(at.elements));
                   })];
               const std::uint64_t shared = of.first + from.Below(of.count);
               Values x = Generate(at.elements, [&](std::size_t) {
                 return from.Below(of.others + 1);
               });
               if (Product(std::ranges::max(x), shared) <= limit) {
                 return FormValues{std::move(x), {shared}};
               }
             }
           }},
      {.name = "sum_of_products",
       .variables = {x, y},
       .constraints =
           "foreach (x[i]) { x[i] inside {[1:32]}; y[i] inside {[1:32]}; }\n"
           "x.sum() with ((W + 8)'(item) * y[item.index]) <= 250 * N + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             std::uint64_t sum = 0;
             return AllPlaces(
                        at.elements,
                        [&](std::size_t i) {
                          sum += v[0][i] * v[1][i];
                          return IsIn(v[0][i], 1, 32) && IsIn(v[1][i], 1, 32);
                        }) &&
                    sum <= (250 * at.elements) + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             while (true) {
               FormValues out(2);
               std::uint64_t sum = 0;
               for (std::size_t i = 0; i < at.elements; ++i) {
                 out[0].push_back(Between(from, 1, 32));
                 out[1].push_back(Between(from, 1, 32));
                 sum += out[0][i] * out[1][i];
               }
               if (sum <= (250 * at.elements) + at.state) {
                 return out;
               }
             }
           }},
      {.name = "remainder",
       .variables = {x},
       .constraints = "foreach (x[i]) x[i] % 7 == s % 7;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return v[0][i] % 7 == at.state % 7;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t least = at.state % 7;
             return FormValues{Generate(at.elements, [&](std::size_t) {
               return least +
                      (7 * Between(from, 0, (LargestOf(at.width) - least) / 7));
             })};
           }},
      {.name = "remainder_chosen",
       .variables = {x, y},
       .constraints = "foreach (x[i]) {\n"
                      "  y[i] inside {[2:15]};\n"
                      "  x[i] % y[i] == 0;\n"
                      "  x[i] >= s;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return IsIn(v[1][i], 2, 15) && v[0][i] % v[1][i] == 0 &&
                      v[0][i] >= at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(2);
             for (std::size_t i = 0; i < at.elements; ++i) {
               const auto fewest = [&](std::uint64_t by) {
                 return (at.state + by - 1) / by;
               };
               const auto most = [&](std::uint64_t by) {
                 return LargestOf(at.width) / by;
               };
               const std::uint64_t by =
                   2 + Pick(from, 14, [&](std::size_t less) {
                     return static_cast<double>(
                         most(less + 2) - fewest(less + 2) + 1);
                   });
               out[0].push_back(by * Between(from, fewest(by), most(by)));
               out[1].push_back(by);
             }
             return out;
           }},
      {.name = "bits_set",
       .variables = {x},
       .constraints = "foreach (x[i]) $countones(x[i]) == 3 + s % 3;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return std::popcount(v[0][i]) ==
                      static_cast<int>(3 + (at.state % 3));
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{Generate(at.elements, [&](std::size_t) {
               std::uint64_t bits = 0;
               for (const std::uint64_t bit :
                    Subset(from, at.width, 3 + (at.state % 3))) {
                 bits |= std::uint64_t{1} << bit;
               }
               return bits;
             })};
           }},
      {.name = "bits_set_in_all",
       .variables = {x},
       .constraints = "x.sum() with ($countones(item)) == N + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             std::uint64_t bits = 0;
             for (const std::uint64_t value : v[0]) {
               bits += static_cast<std::uint64_t>(std::popcount(value));
             }
             return bits == at.elements + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out{Values(at.elements, 0)};
             for (const std::uint64_t bit : Subset(
                      from, at.elements * at.width, at.elements + at.state)) {
               out[0][bit / at.width] |= std::uint64_t{1} << (bit % at.width);
             }
             return out;
           }},
      {.name = "power_of_two",
       .variables = {x},
       .constraints = "foreach (x[i]) { (x[i] & (x[i] - 1)) == 0; x[i] > s; }",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return std::has_single_bit(v[0][i]) && v[0][i] > at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const auto least = static_cast<unsigned>(std::bit_width(at.state));
             return FormValues{Generate(at.elements, [&](std::size_t) {
               return std::uint64_t{1} << Between(from, least, at.width - 1);
             })};
           }},
      {.name = "xor_of_all",
       .variables = {x},
       .constraints = "x.xor() == 5 + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return std::reduce(
                        v[0].begin(), v[0].end(), std::uint64_t{0},
                        std::bit_xor<>()) == 5 + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             std::uint64_t last = 5 + at.state;
             Values out = Generate(at.elements - 1, [&](std::size_t) {
               const std::uint64_t value = from.Bits(at.width);
               last ^= value;
               return value;
             });
             out.push_back(last);
             return FormValues{out};
           }},
      {.name = "masked",
       .variables = {x, y},
       .constraints = "foreach (x[i]) (x[i] & y[i]) == 8'(s);",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return (v[0][i] & v[1][i]) == at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(2, Values(at.elements, 0));
             for (std::size_t i = 0; i < at.elements; ++i) {
               for (unsigned bit = 0; bit < at.width; ++bit) {
                 const bool both = ((at.state >> bit) & 1U) != 0;
                 const std::uint64_t held = both ? 3 : from.Below(3);
                 out[0][i] |= (held & 1U) << bit;
                 out[1][i] |= (held >> 1U) << bit;
               }
             }
             return out;
           }},
      {.name = "shifted",
       .variables = {x, {.name = "n", .bits = 3}},
       .constraints = "foreach (x[i]) x[i] == (W'(5 + s) << n[i]);",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return v[0][i] ==
                      (((5 + at.state) << v[1][i]) & LargestOf(at.width));
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(2);
             for (std::size_t i = 0; i < at.elements; ++i) {
               out[1].push_back(from.Below(8));
               out[0].push_back(
                   ((5 + at.state) << out[1][i]) & LargestOf(at.width));
             }
             return out;
           }},
      {.name = "field_of_word",
       .variables = {x},
       .constraints = "foreach (x[i]) {\n"
                      "  x[i][7:4] == 4'(s);\n"
                      "  if (i > 0) x[i][3:0] != x[i-1][3:0];\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return ((v[0][i] >> 4U) & 15U) == at.state &&
                      (i == 0 || ((v[0][i] ^ v[0][i - 1]) & 15U) != 0);
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             std::uint64_t low = from.Below(16);
             return FormValues{Generate(at.elements, [&](std::size_t i) {
               low = i == 0 ? low : BelowExcept(from, 16, low);
               return (from.Bits(at.width) & ~std::uint64_t{255}) |
                      (at.state << 4U) | low;
             })};
           }},
      {.name = "element_chosen",
       .variables = {x, {.name = "at", .bits = 4}},
       .constraints = "foreach (x[i]) {\n"
                      "  x[i] == t[at[i]];\n"
                      "  if (i > 0) at[i] != at[i-1];\n"
                      "}\n"
                      "at[0] != s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return v[1][0] != at.state &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return v[0][i] == (((v[1][i] * 37) + 11) &
                                         LargestOf(at.width)) &&
                             (i == 0 || v[1][i] != v[1][i - 1]);
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(2);
             std::uint64_t before = at.state;
             for (std::size_t i = 0; i < at.elements; ++i) {
               before = BelowExcept(from, 16, before);
               out[0].push_back(((before * 37) + 11) & LargestOf(at.width));
               out[1].push_back(before);
             }
             return out;
           },
       .declares = "bit [W-1:0] t[16];\n"
                   "function new(); foreach (t[i]) t[i] = W'(i * 37 + 11); "
                   "endfunction"},
      {.name = "count_of_a_value",
       .variables = {x},
       .constraints = "x.sum() with (32'(item < 10 + s)) == (N + 1) / 2;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return static_cast<std::size_t>(
                        std::ranges::count_if(v[0], [&](std::uint64_t value) {
                          return value < 10 + at.state;
                        })) == (at.elements + 1) / 2;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const Values small =
                 Subset(from, at.elements, (at.elements + 1) / 2);
             return FormValues{Generate(at.elements, [&](std::size_t i) {
               return std::ranges::contains(small, i)
                          ? from.Below(10 + at.state)
                          : Between(from, 10 + at.state, LargestOf(at.width));
             })};
           }},
      {.name = "one_mode",
       .variables = {x, {.name = "m", .bits = 2, .shape = Shape::kOneValue}},
       .constraints = "foreach (x[i]) {\n"
                      "  m == 0 -> x[i] < 10 + s;\n"
                      "  m == 1 -> x[i] > 100;\n"
                      "  m == 2 -> x[i] inside {[20:30]};\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               switch (v[1][0]) {
                 case 0:
                   return v[0][i] < 10 + at.state;
                 case 1:
                   return v[0][i] > 100;
                 case 2:
                   return IsIn(v[0][i], 20, 30);
                 default:
                   return true;
               }
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t most = LargestOf(at.width);
             const std::vector<std::pair<std::uint64_t, std::uint64_t>> ranges{
                 {0, 9 + at.state}, {101, most}, {20, 30}, {0, most}};
             const std::size_t mode =
                 Pick(from, ranges.size(), [&](std::size_t m) {
                   return std::pow(
                       static_cast<double>(
                           ranges[m].second - ranges[m].first + 1),
                       static_cast<double>(at.elements));
                 });
             return FormValues{
                 Generate(
                     at.elements,
                     [&](std::size_t) {
                       return Between(
                           from, ranges[mode].first, ranges[mode].second);
                     }),
                 {mode}};
           }},
      {.name = "mode_each",
       .variables = {x, {.name = "m", .bits = 2}},
       .constraints = "foreach (x[i]) {\n"
                      "  if (m[i] == 0) x[i] < 10 + s;\n"
                      "  else if (m[i] == 1) x[i] > 100;\n"
                      "  if (i > 0) m[i] != m[i-1];\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllNeighbours(v[1], std::not_equal_to<>()) &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return (v[1][i] != 0 || v[0][i] < 10 + at.state) &&
                             (v[1][i] != 1 || v[0][i] > 100);
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t most = LargestOf(at.width);
             const std::vector<std::pair<std::uint64_t, std::uint64_t>> ranges{
                 {0, 9 + at.state}, {101, most}, {0, most}, {0, most}};
             // How many ways the elements from each on can go, by the mode of
             // the first of them, as a share of every value they can hold.
             std::vector<std::vector<double>> ways(at.elements);
             for (std::size_t i = at.elements; i-- > 0;) {
               for (std::size_t m = 0; m < 4; ++m) {
                 double after = i + 1 == at.elements ? 1 : 0;
                 for (std::size_t next = 0; i + 1 < at.elements && next < 4;
                      ++next) {
                   after += next == m ? 0 : ways[i + 1][next];
                 }
                 ways[i].push_back(
                     after *
                     static_cast<double>(
                         ranges[m].second - ranges[m].first + 1) /
                     static_cast<double>(most));
               }
             }
             FormValues out(2);
             for (std::size_t i = 0; i < at.elements; ++i) {
               const std::size_t mode = Pick(from, 4, [&](std::size_t m) {
                 return i > 0 && out[1].back() == m ? 0 : ways[i][m];
               });
               out[0].push_back(
                   Between(from, ranges[mode].first, ranges[mode].second));
               out[1].push_back(mode);
             }
             return out;
           }},
      {.name = "copy_earlier",
       .variables = {x, {.name = "g", .bits = 1}},
       .constraints = "g[0] == 0;\n"
                      "foreach (x[i]) {\n"
                      "  x[i] inside {[1 : 200 + s]};\n"
                      "  if (i > 0) g[i] -> x[i] == x[i-1];\n"
                      "  if (i > 0) !g[i] -> x[i] != x[i-1];\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return v[1][0] == 0 && AllPlaces(at.elements, [&](std::size_t i) {
                      return IsIn(v[0][i], 1, 200 + at.state) &&
                             (i == 0 ||
                              (v[1][i] == 1) == (v[0][i] == v[0][i - 1]));
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(2);
             for (std::size_t i = 0; i < at.elements; ++i) {
               out[0].push_back(Between(from, 1, 200 + at.state));
               out[1].push_back(i > 0 && out[0][i] == out[0][i - 1] ? 1 : 0);
             }
             return out;
           }},
      {.name = "one_hot_choice",
       .variables = {x, {.name = "g", .bits = 1}},
       .constraints = "g.sum() with (32'(item)) == 1;\n"
                      "foreach (x[i]) !g[i] -> x[i] == s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Sum(v[1]) == 1 &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return v[1][i] == 1 || v[0][i] == at.state;
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out{
                 Values(at.elements, at.state), Values(at.elements, 0)};
             const std::size_t chosen = from.Below(at.elements);
             out[0][chosen] = from.Bits(at.width);
             out[1][chosen] = 1;
             return out;
           }},
      {.name = "weighed_each",
       .variables = {x},
       .constraints = "foreach (x[i])\n"
                      "  x[i] dist {0 := 1, [1:100] :/ 5, [101 : 200 + s] :/ "
                      "1};",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return v[0][i] <= 200 + at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{Generate(at.elements, [&](std::size_t) {
               switch (from.Below(7)) {
                 case 0:
                   return std::uint64_t{0};
                 case 1:
                   return Between(from, 101, 200 + at.state);
                 default:
                   return Between(from, 1, 100);
               }
             })};
           },
       .weighed = true},
      {.name = "weighed_sum",
       .variables = {x},
       .constraints = "foreach (x[i]) x[i] dist {[0:9] :/ 5, [10:200] :/ 1};\n"
                      "x.sum() with ((W + 8)'(item)) <= 30 * N + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return std::ranges::max(v[0]) <= 200 &&
                    Sum(v[0]) <= (30 * at.elements) + at.state;
           },
       // Beside another constraint the standard leaves how often an item comes
       // to the tool (LRM 18.5.3). Lyra takes one for each value in turn, by
       // weight among those still possible, and then any values of them alike.
       .draw =
           [](NumberSource& from, const FormSize& at) {
             std::vector<bool> high;
             for (std::size_t i = 0; i < at.elements; ++i) {
               high.push_back(from.Below(6) == 0);
             }
             while (true) {
               Values out = Generate(at.elements, [&](std::size_t i) {
                 return high[i] ? Between(from, 10, 200) : from.Below(10);
               });
               if (Sum(out) <= (30 * at.elements) + at.state) {
                 return FormValues{std::move(out)};
               }
             }
           },
       .weighed = true},
      {.name = "mode_first",
       .variables =
           {{.name = "x", .bits = std::nullopt, .shape = Shape::kPackedArray},
            {.name = "m", .bits = 1, .shape = Shape::kOneValue}},
       .constraints = "foreach (x[i]) m -> x[i] == s;\n"
                      "solve m before x;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return v[1][0] == 0 || AllPlaces(at.elements, [&](std::size_t i) {
                      return v[0][i] == at.state;
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t mode = from.Below(2);
             return FormValues{
                 Generate(
                     at.elements,
                     [&](std::size_t) {
                       return mode == 1 ? at.state : from.Bits(at.width);
                     }),
                 {mode}};
           },
       .weighed = true},
      // The last soft constraint stated is kept, so the one before it cannot
      // be, and the one before that can (LRM 18.5.13.1).
      {.name = "preferred",
       .variables = {x},
       .constraints = "foreach (x[i]) {\n"
                      "  x[i] inside {[1:200]};\n"
                      "  soft x[i] == 5 + s;\n"
                      "  if (i > 0) x[i] != x[i-1];\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               const bool kept = (at.elements - 1 - i) % 2 == 0;
               return IsIn(v[0][i], 1, 200) &&
                      (v[0][i] == 5 + at.state) == kept;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{Generate(at.elements, [&](std::size_t i) {
               return (at.elements - 1 - i) % 2 == 0
                          ? 5 + at.state
                          : 1 + BelowExcept(from, 200, 4 + at.state);
             })};
           }},
      // Worked out at the operands' own width or an `int`'s, whichever is
      // wider (LRM 11.6.1), so what the product comes to may be small though
      // neither operand is.
      {.name = "product_wraps",
       .variables = {x, y},
       .constraints = "foreach (x[i]) {\n"
                      "  x[i] * y[i] <= 1000 + s;\n"
                      "  x[i] > 0;\n"
                      "  y[i] > 0;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return v[0][i] > 0 && v[1][i] > 0 &&
                      ((v[0][i] * v[1][i]) &
                       LargestOf(std::max(at.width, 32U))) <= 1000 + at.state;
             });
           }},
  };
}

auto FormsOfSeveralRelations() -> std::vector<RandomForm> {
  const FormVariable x{.name = "x", .bits = std::nullopt};
  const FormVariable y{.name = "y", .bits = std::nullopt};
  return {
      {.name = "product_and_total",
       .variables = {x, y},
       .constraints = "foreach (x[i]) {\n"
                      "  x[i] > 0;\n"
                      "  y[i] > 0;\n"
                      "  (2 * W)'(x[i]) * y[i] <= 1000 + s;\n"
                      "  (W + 8)'(x[i]) + y[i] <= 100;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return IsIn(v[0][i], 1, 99) && IsIn(v[1][i], 1, 99) &&
                      v[0][i] * v[1][i] <= 1000 + at.state &&
                      v[0][i] + v[1][i] <= 100;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(2);
             while (out[0].size() < at.elements) {
               const std::uint64_t a = Between(from, 1, 99);
               const std::uint64_t b = Between(from, 1, 99);
               if (a * b <= 1000 + at.state && a + b <= 100) {
                 out[0].push_back(a);
                 out[1].push_back(b);
               }
             }
             return out;
           }},
      {.name = "aligned_in_page",
       .variables = {x, y, {.name = "z", .bits = 2}},
       .constraints = "foreach (x[i]) {\n"
                      "  y[i] inside {[1:16]};\n"
                      "  x[i] % (1 << z[i]) == 0;\n"
                      "  (x[i] % 128) + ((W + 8)'(y[i]) << z[i]) <= 128;\n"
                      "  x[i] >= s;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return IsIn(v[1][i], 1, 16) &&
                      v[0][i] % (std::uint64_t{1} << v[2][i]) == 0 &&
                      (v[0][i] % 128) + (v[1][i] << v[2][i]) <= 128 &&
                      v[0][i] >= at.state;
             });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             FormValues out(3);
             while (out[0].size() < at.elements) {
               const std::uint64_t start = from.Bits(at.width);
               const std::uint64_t beats = Between(from, 1, 16);
               const std::uint64_t size = from.Below(4);
               if (start % (std::uint64_t{1} << size) == 0 &&
                   (start % 128) + (beats << size) <= 128 &&
                   start >= at.state) {
                 out[0].push_back(start);
                 out[1].push_back(beats);
                 out[2].push_back(size);
               }
             }
             return out;
           }},
      {.name = "ordered_and_total",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
                      "x.sum() with ((W + 8)'(item)) <= 100 * N + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Increasing(v[0]) &&
                    Sum(v[0]) <= (100 * at.elements) + at.state;
           }},
      {.name = "ordered_and_ranges",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
                      "foreach (x[i]) x[i] inside {[i * 4 + s : i * 4 + 60]};",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Increasing(v[0]) &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return IsIn(v[0][i], (4 * i) + at.state, (4 * i) + 60);
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             // How many ways the elements from each on can go with the first of
             // them no less than a value.
             const std::size_t end = (4 * at.elements) + 60;
             std::vector<std::vector<double>> ways(
                 at.elements + 1, std::vector<double>(end + 1, 0));
             ways.back().assign(end + 1, 1);
             for (std::size_t i = at.elements; i-- > 0;) {
               for (std::size_t value = end; value-- > 0;) {
                 ways[i][value] = ways[i][value + 1] +
                                  (IsIn(value, (4 * i) + at.state, (4 * i) + 60)
                                       ? ways[i + 1][value + 1]
                                       : 0);
               }
             }
             std::size_t least = 0;
             return FormValues{Generate(at.elements, [&](std::size_t i) {
               const std::size_t value =
                   least + Pick(from, end - least, [&](std::size_t more) {
                     return ways[i][least + more] - ways[i][least + more + 1];
                   });
               least = value + 1;
               return value;
             })};
           }},
      {.name = "ordered_multiples",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
                      "foreach (x[i]) x[i] % 4 == 0;\n"
                      "x[0] >= s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Increasing(v[0]) && v[0][0] >= at.state &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return v[0][i] % 4 == 0;
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t first = (at.state + 3) / 4;
             const std::uint64_t end = (LargestOf(at.width) / 4) + 1;
             Values out = Subset(from, end - first, at.elements);
             for (std::uint64_t& value : out) {
               value = 4 * (value + first);
             }
             return FormValues{std::move(out)};
           }},
      // The first and the last are tied by the others and by themselves.
      {.name = "cycle_closed",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
                      "x[N-1] - x[0] >= 2 * N + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Increasing(v[0]) &&
                    v[0].back() - v[0].front() >= (2 * at.elements) + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             while (true) {
               Values out = Subset(from, LargestOf(at.width) + 1, at.elements);
               if (out.back() - out.front() >= (2 * at.elements) + at.state) {
                 return FormValues{std::move(out)};
               }
             }
           },
       // One value is at no distance from itself.
       .possible = [](const FormSize& at) { return at.elements > 1; }},
      {.name = "differ_and_total",
       .variables = {x},
       .constraints = "unique {x};\n"
                      "x.sum() with ((W + 8)'(item)) <= 100 * N + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllDiffer(v[0]) &&
                    Sum(v[0]) <= (100 * at.elements) + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             while (true) {
               Values out = WithinTotal(
                   from, at.elements, (100 * at.elements) + at.state);
               if (AllDiffer(out)) {
                 return FormValues{out};
               }
             }
           }},
      {.name = "differ_and_ranges",
       .variables = {x},
       .constraints = "unique {x};\n"
                      "foreach (x[i]) x[i] inside {[i + s : 2 * i + 20]};",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllDiffer(v[0]) &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return IsIn(v[0][i], i + at.state, (2 * i) + 20);
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             while (true) {
               Values out = Generate(at.elements, [&](std::size_t i) {
                 return Between(from, i + at.state, (2 * i) + 20);
               });
               if (AllDiffer(out)) {
                 return FormValues{out};
               }
             }
           }},
      // A sum has at most as many ones as what is added has together, so where
      // the total has more nothing makes it.
      {.name = "total_and_ones",
       .variables = {x},
       .constraints = "x.sum() with ((W + 8)'(item)) == 60 * N + s;\n"
                      "foreach (x[i]) $countones(x[i]) <= 3;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Sum(v[0]) == (60 * at.elements) + at.state &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return std::popcount(v[0][i]) <= 3;
                    });
           },
       .possible =
           [](const FormSize& at) {
             return static_cast<std::size_t>(std::popcount(
                        (60 * at.elements) + at.state)) <= 3 * at.elements;
           }},
      {.name = "total_and_multiple",
       .variables = {x},
       .constraints = "x.sum() with ((W + 8)'(item)) <= 100 * N + s;\n"
                      "foreach (x[i]) x[i] % 4 == 0;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Sum(v[0]) <= (100 * at.elements) + at.state &&
                    AllPlaces(at.elements, [&](std::size_t i) {
                      return v[0][i] % 4 == 0;
                    });
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             Values out = WithinTotal(
                 from, at.elements, ((100 * at.elements) + at.state) / 4);
             for (std::uint64_t& value : out) {
               value *= 4;
             }
             return FormValues{out};
           }},
      {.name = "two_totals",
       .variables = {x},
       .constraints =
           "x.sum() with ((W + 8)'(item)) <= 100 * N + s;\n"
           "x.sum() with (item.index % 2 ? (W + 8)'(item) : (W + 8)'(0))\n"
           "  >= 40 * (N / 2);",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             Values odd;
             for (std::size_t i = 1; i < at.elements; i += 2) {
               odd.push_back(v[0][i]);
             }
             return Sum(v[0]) <= (100 * at.elements) + at.state &&
                    Sum(odd) >= Product(40, at.elements / 2);
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             while (true) {
               Values out = WithinTotal(
                   from, at.elements, (100 * at.elements) + at.state);
               std::uint64_t odd = 0;
               for (std::size_t i = 1; i < at.elements; i += 2) {
                 odd += out[i];
               }
               if (odd >= 40 * (at.elements / 2)) {
                 return FormValues{out};
               }
             }
           }},
      // Each total leaves out most of what the other lets through.
      {.name = "two_budgets",
       .variables = {x},
       .constraints = "foreach (x[i]) x[i] inside {[1:200]};\n"
                      "x.sum() with ((W + 16)'(item)) <= 50 * N + s;\n"
                      "x.sum() with ((W + 16)'(item) * (item.index + 1))\n"
                      "  <= 18 * N * (N + 1);",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             WideNumber weighted = 0;
             for (std::size_t i = 0; i < at.elements; ++i) {
               weighted += Product(v[0][i], i + 1);
             }
             return AllPlaces(
                        at.elements,
                        [&](std::size_t i) { return IsIn(v[0][i], 1, 200); }) &&
                    Sum(v[0]) <= (50 * at.elements) + at.state &&
                    weighted <= Product(18 * at.elements, at.elements + 1);
           }},
      {.name = "weighed_ordered",
       .variables = {x},
       .constraints =
           "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
           "foreach (x[i]) x[i] dist {[0:99] :/ 3, [100 : 240 + s] :/ 1};",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Increasing(v[0]) && v[0].back() <= 240 + at.state;
           },
       // By Lyra's rule as beside a total: once one value is of the second
       // item, so is every one after it.
       .draw =
           [](NumberSource& from, const FormSize& at) {
             std::size_t low = 0;
             while (low < at.elements && from.Below(4) != 0) {
               ++low;
             }
             Values out = Subset(from, 100, low);
             for (const std::uint64_t value :
                  Subset(from, 141 + at.state, at.elements - low)) {
               out.push_back(100 + value);
             }
             return FormValues{std::move(out)};
           },
       .weighed = true},
      {.name = "mode_of_product",
       .variables = {x, y, {.name = "m", .bits = 1, .shape = Shape::kOneValue}},
       .constraints = "foreach (x[i]) {\n"
                      "  x[i] > 0;\n"
                      "  y[i] > 0;\n"
                      "  if (m) (2 * W)'(x[i]) * y[i] <= 1000 + s;\n"
                      "  else (W + 8)'(x[i]) + y[i] <= 100;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return v[0][i] > 0 && v[1][i] > 0 &&
                      (v[2][0] == 1
                           ? Product(v[0][i], v[1][i]) <= 1000 + at.state
                           : v[0][i] < 100 && v[1][i] <= 100 - v[0][i]);
             });
           }},
      {.name = "mode_of_order",
       .variables = {x, {.name = "m", .bits = 1, .shape = Shape::kOneValue}},
       .constraints = "foreach (x[i]) {\n"
                      "  x[i] <= 200 + s;\n"
                      "  if (i > 0) m -> x[i] > x[i-1];\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return std::ranges::max(v[0]) <= 200 + at.state &&
                    (v[1][0] == 0 || Increasing(v[0]));
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             const std::uint64_t values = 201 + at.state;
             const double free = std::pow(
                 static_cast<double>(values), static_cast<double>(at.elements));
             const double ordered =
                 Binomial(static_cast<double>(values), at.elements);
             if (from.Fraction() * (free + ordered) < ordered) {
               return FormValues{Subset(from, values, at.elements), {1}};
             }
             return FormValues{
                 Generate(
                     at.elements,
                     [&](std::size_t) { return from.Below(values); }),
                 {0}};
           }},
      // Values in order differ, so the second relation follows from the first.
      {.name = "ordered_and_differ",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
                      "unique {x};\n"
                      "x[N-1] <= 200 + s;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Increasing(v[0]) && v[0].back() <= 200 + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{Subset(from, 201 + at.state, at.elements)};
           }},
      {.name = "total_twice",
       .variables = {x},
       .constraints = "x.sum() with ((W + 8)'(item)) <= 50 * N + s;\n"
                      "x.sum() with ((W + 8)'(item)) <= 90 * N;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Sum(v[0]) <= (50 * at.elements) + at.state;
           },
       .draw =
           [](NumberSource& from, const FormSize& at) {
             return FormValues{
                 WithinTotal(from, at.elements, (50 * at.elements) + at.state)};
           }},
      // Of two values on, each relation of the last three can be met, and the
      // two together cannot.
      {.name = "none_differ",
       .variables = {x},
       .constraints = "unique {x};\n"
                      "foreach (x[i]) x[i] < N - 1;",
       .legal = [](const FormValues&, const FormSize&) { return false; },
       .possible = [](const FormSize&) { return false; }},
      {.name = "none_ordered",
       .variables = {x},
       .constraints = "foreach (x[i]) if (i > 0) x[i] > x[i-1];\n"
                      "x[0] >= 10;\n"
                      "x[N-1] < 10 + N - 1;",
       .legal = [](const FormValues&, const FormSize&) { return false; },
       .possible = [](const FormSize&) { return false; }},
      {.name = "none_total",
       .variables = {x},
       .constraints = "x.sum() with ((W + 8)'(item)) == 2 * N + 1;\n"
                      "foreach (x[i]) x[i] % 2 == 0;",
       .legal = [](const FormValues&, const FormSize&) { return false; },
       .possible = [](const FormSize&) { return false; }},
  };
}

// One relation a mixture is made of, over the array `x` and at most one
// variable beside it.
struct Relation {
  std::string_view name;
  // What it asks, as a form says it. One that only has the variable beside `x`
  // solved first asks nothing.
  std::string_view constraints;
  bool (*legal)(const FormValues& values, const FormSize& size);
  // The variable beside `x` it is over, none where it is over `x` alone.
  std::string_view beside = {};

  [[nodiscard]] auto IsOrdering() const -> bool {
    return constraints.empty();
  }
};

// The variables relations are over, and the place of each among them, which is
// where a relation reads its values. A mixture has those its relations name.
constexpr std::array<FormVariable, 4> kMixtureVariables{{
    {.name = "x", .bits = std::nullopt},
    {.name = "y", .bits = std::nullopt},
    {.name = "k", .bits = 2},
    {.name = "m", .bits = 1, .shape = Shape::kOneValue},
}};
constexpr std::size_t kX = 0;
constexpr std::size_t kY = 1;
constexpr std::size_t kKind = 2;
constexpr std::size_t kMode = 3;

// Each is met by x[i] = 4 * i + 4, y[i] = 4 and every k[i] and m being 0, so
// all of them are together.
auto Relations() -> std::vector<Relation> {
  const auto asks_nothing = [](const FormValues&, const FormSize&) {
    return true;
  };
  return {
      {.name = "ranges",
       .constraints = "foreach (x[i]) x[i] inside {[1:60], [64:200]};",
       .legal =
           [](const FormValues& v, const FormSize&) {
             return std::ranges::all_of(v[kX], [](std::uint64_t x) {
               return IsIn(x, 1, 60) || IsIn(x, 64, 200);
             });
           }},
      {.name = "order",
       .constraints = "foreach (x[i]) if (i > 0) x[i] >= x[i-1];",
       .legal =
           [](const FormValues& v, const FormSize&) {
             return AllNeighbours(v[kX], std::less_equal<>());
           }},
      {.name = "near",
       .constraints = "foreach (x[i]) if (i > 0)\n"
                      "  (W + 8)'(x[i]) <= (W + 8)'(x[i-1]) + 16;",
       .legal =
           [](const FormValues& v, const FormSize&) {
             return AllNeighbours(v[kX], [](std::uint64_t a, std::uint64_t b) {
               return b <= WideNumber{a} + 16;
             });
           }},
      {.name = "unlike",
       .constraints = "foreach (x[i]) if (i > 0) x[i] != x[i-1];",
       .legal =
           [](const FormValues& v, const FormSize&) {
             return AllNeighbours(v[kX], std::not_equal_to<>());
           }},
      {.name = "differ",
       .constraints = "unique {x};",
       .legal = [](const FormValues& v,
                   const FormSize&) { return AllDiffer(v[kX]); }},
      {.name = "total",
       .constraints = "x.sum() with ((W + 8)'(item)) <= 100 * N;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return Sum(v[kX]) <= Product(100, at.elements);
           }},
      {.name = "multiple",
       .constraints = "foreach (x[i]) x[i] % 4 == 0;",
       .legal =
           [](const FormValues& v, const FormSize&) {
             return std::ranges::all_of(
                 v[kX], [](std::uint64_t x) { return x % 4 == 0; });
           }},
      {.name = "ones",
       .constraints = "foreach (x[i]) $countones(x[i]) <= 5;",
       .legal =
           [](const FormValues& v, const FormSize&) {
             return std::ranges::all_of(
                 v[kX], [](std::uint64_t x) { return std::popcount(x) <= 5; });
           }},
      {.name = "weights",
       .constraints = "foreach (x[i]) x[i] dist {[0:99] :/ 3, [100:240] :/ 1};",
       .legal = [](const FormValues& v,
                   const FormSize&) { return std::ranges::max(v[kX]) <= 240; }},
      {.name = "limit",
       .constraints = "foreach (x[i]) (W + 8)'(x[i]) + y[i] <= 300;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return WideNumber{v[kX][i]} + v[kY][i] <= 300;
             });
           },
       .beside = "y"},
      {.name = "at_least",
       .constraints = "foreach (x[i]) x[i] >= (y[i] >> 1);",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return v[kX][i] >= v[kY][i] / 2;
             });
           },
       .beside = "y"},
      {.name = "product",
       .constraints = "foreach (x[i]) (2 * W)'(x[i]) * y[i] <= 1000;",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               return Product(v[kX][i], v[kY][i]) <= 1000;
             });
           },
       .beside = "y"},
      {.name = "kind",
       .constraints = "foreach (x[i]) {\n"
                      "  k[i] == 0 -> x[i] inside {[1:140]};\n"
                      "  k[i] == 1 -> x[i] inside {[20:200]};\n"
                      "  k[i] == 2 -> x[i] < 100;\n"
                      "}",
       .legal =
           [](const FormValues& v, const FormSize& at) {
             return AllPlaces(at.elements, [&](std::size_t i) {
               const std::uint64_t x = v[kX][i];
               switch (v[kKind][i]) {
                 case 0:
                   return IsIn(x, 1, 140);
                 case 1:
                   return IsIn(x, 20, 200);
                 case 2:
                   return x < 100;
                 default:
                   return true;
               }
             });
           },
       .beside = "k"},
      {.name = "mode",
       .constraints = "foreach (x[i]) m -> x[i] < 90;",
       .legal =
           [](const FormValues& v, const FormSize&) {
             return v[kMode][0] == 0 || std::ranges::max(v[kX]) < 90;
           },
       .beside = "m"},
      {.name = "y_first",
       .constraints = {},
       .legal = asks_nothing,
       .beside = "y"},
      {.name = "k_first",
       .constraints = {},
       .legal = asks_nothing,
       .beside = "k"},
      {.name = "m_first",
       .constraints = {},
       .legal = asks_nothing,
       .beside = "m"},
  };
}

// Whether each ordering among `relations` orders two variables another of them
// ties: of values nothing ties, the order says nothing.
auto OrderingsNameTiedVariables(const std::vector<Relation>& relations)
    -> bool {
  return std::ranges::all_of(relations, [&](const Relation& one) {
    return !one.IsOrdering() ||
           std::ranges::any_of(relations, [&](const Relation& other) {
             return !other.IsOrdering() && other.beside == one.beside;
           });
  });
}

auto MixtureOf(const std::vector<Relation>& relations) -> RandomMixture {
  std::set<std::string> names;
  std::string name;
  std::string constraints;
  std::vector<std::string_view> solved_before_x;
  for (const Relation& relation : relations) {
    names.emplace(relation.name);
    name += std::format("{}{}", name.empty() ? "" : "_and_", relation.name);
    if (relation.IsOrdering()) {
      solved_before_x.push_back(relation.beside);
    } else {
      constraints += std::format(
          "{}{}", constraints.empty() ? "" : "\n", relation.constraints);
    }
  }
  std::vector<FormVariable> variables;
  std::vector<std::size_t> places;
  for (std::size_t place = 0; place < kMixtureVariables.size(); ++place) {
    const FormVariable& variable = kMixtureVariables.at(place);
    if (place == kX ||
        std::ranges::contains(relations, variable.name, &Relation::beside)) {
      variables.push_back(variable);
      places.push_back(place);
    }
  }
  return {
      .relations = std::move(names),
      .form = {
          .name = std::move(name),
          .variables = std::move(variables),
          .constraints = std::move(constraints),
          .solved_before_x = std::move(solved_before_x),
          .legal = [relations, places = std::move(places)](
                       const FormValues& values, const FormSize& size) {
            FormValues placed(kMixtureVariables.size());
            for (std::size_t i = 0; i < places.size(); ++i) {
              placed[places[i]] = values[i];
            }
            return std::ranges::all_of(relations, [&](const Relation& one) {
              return one.legal(placed, size);
            });
          }}};
}

auto ElementsOf(const FormVariable& variable, const FormSize& size)
    -> std::size_t {
  return variable.shape == Shape::kOneValue ? 1 : size.elements;
}

auto DeclarationOf(const FormVariable& variable) -> std::string {
  const std::string bits =
      variable.bits ? std::format("[{}:0]", *variable.bits - 1) : "[W-1:0]";
  switch (variable.shape) {
    case Shape::kOneValue:
      return std::format("rand bit {} {};", bits, variable.name);
    case Shape::kArray:
      return std::format("rand bit {} {}[N];", bits, variable.name);
    case Shape::kPackedArray:
      return std::format("rand bit [N-1:0]{} {};", bits, variable.name);
  }
  std::unreachable();
}

}  // namespace

auto NumberSource::Below(std::uint64_t end) -> std::uint64_t {
  // The engine's numbers past the last whole run of `end` would make the first
  // ones likelier.
  const std::uint64_t past = ((~std::uint64_t{0} % end) + 1) % end;
  while (true) {
    const std::uint64_t number = engine_();
    if (number <= ~std::uint64_t{0} - past) {
      return number % end;
    }
  }
}

auto NumberSource::Fraction() -> double {
  return std::ldexp(static_cast<double>(engine_() >> 11U), -53);
}

auto RandomForms() -> std::span<const RandomForm> {
  static const std::vector<RandomForm> kForms = [] {
    std::vector<RandomForm> all = SingleForms();
    std::ranges::move(FormsOfSeveralRelations(), std::back_inserter(all));
    return all;
  }();
  return kForms;
}

auto RandomMixtures() -> std::vector<RandomMixture> {
  constexpr std::size_t kMostRelations = 3;
  using Mixed = std::vector<Relation>;
  std::vector<Mixed> all{Mixed{}};
  for (const Relation& relation : Relations()) {
    for (std::size_t i = 0, before = all.size(); i < before; ++i) {
      if (all[i].size() < kMostRelations) {
        Mixed larger = all[i];
        larger.push_back(relation);
        all.push_back(std::move(larger));
      }
    }
  }
  std::vector<RandomMixture> mixtures;
  for (const Mixed& relations : all) {
    if (!relations.empty() && OrderingsNameTiedVariables(relations)) {
      mixtures.push_back(MixtureOf(relations));
    }
  }
  return mixtures;
}

auto TextOf(const RandomForm& form, std::size_t elements) -> std::string {
  std::string text = std::format(
      "class Form{0} #(int W = 8);\n"
      "  localparam int N = {0};\n"
      "  int s;\n",
      elements);
  std::string shown;
  for (const FormVariable& variable : form.variables) {
    text += std::format("  {}\n", DeclarationOf(variable));
    shown +=
        variable.shape == Shape::kOneValue
            ? std::format("    $write(\" %0h\", {});\n", variable.name)
            : std::format(
                  "    for (int i = 0; i < N; i++) $write(\" %0h\", {}[i]);\n",
                  variable.name);
  }
  for (const std::string_view first : form.solved_before_x) {
    const auto variable =
        std::ranges::find(form.variables, first, &FormVariable::name);
    text += std::format("  constraint {}_first {{\n", first);
    for (std::size_t i = 0; i < elements; ++i) {
      text += std::format(
          "    solve {}{} before x[{}];\n", first,
          variable->shape == Shape::kOneValue ? "" : std::format("[{}]", i), i);
    }
    text += "  }\n";
  }
  return text + std::format(
                    "  {}\n"
                    "  constraint c {{\n{}\n  }}\n"
                    "  function void show();\n"
                    "    $write(\"drew %0h\", s);\n"
                    "{}"
                    "    $write(\"\\n\");\n"
                    "  endfunction\n"
                    "endclass\n",
                    form.declares, form.constraints, shown);
}

auto ValueCountOf(const RandomForm& form, const FormSize& size) -> std::size_t {
  std::size_t count = 0;
  for (const FormVariable& variable : form.variables) {
    count += ElementsOf(variable, size);
  }
  return count;
}

auto BitCountOf(const RandomForm& form, const FormSize& size) -> std::size_t {
  std::size_t count = 0;
  for (const FormVariable& variable : form.variables) {
    count += variable.bits.value_or(size.width) * ElementsOf(variable, size);
  }
  return count;
}

auto ByVariable(
    const RandomForm& form, const FormSize& size,
    std::span<const std::uint64_t> flat) -> FormValues {
  FormValues out;
  for (const FormVariable& variable : form.variables) {
    const auto held = flat.first(ElementsOf(variable, size));
    out.emplace_back(held.begin(), held.end());
    flat = flat.subspan(held.size());
  }
  return out;
}

auto EvenDrawOf(const RandomForm& form, const FormSize& size)
    -> std::function<FormValues(NumberSource&)> {
  constexpr std::size_t kBitsTriedAll = 26;
  std::vector<unsigned> widths;
  FormValues values;
  for (const FormVariable& variable : form.variables) {
    widths.push_back(variable.bits.value_or(size.width));
    values.emplace_back(ElementsOf(variable, size), 0);
  }
  const std::size_t bits = BitCountOf(form, size);
  if (bits > kBitsTriedAll) {
    return [&form, size, widths, values](NumberSource& from) mutable {
      while (true) {
        for (std::size_t v = 0; v < widths.size(); ++v) {
          std::ranges::generate(
              values[v], [&] { return from.Bits(widths[v]); });
        }
        if (form.legal(values, size)) {
          return values;
        }
      }
    };
  }
  const auto put = [widths](std::uint32_t all, FormValues& into) {
    for (std::size_t v = 0; v < widths.size(); ++v) {
      for (std::uint64_t& value : into[v]) {
        value = all & LargestOf(widths[v]);
        all >>= widths[v];
      }
    }
  };
  std::vector<std::uint32_t> legal;
  for (std::uint32_t all = 0; all < std::uint32_t{1} << bits; ++all) {
    put(all, values);
    if (form.legal(values, size)) {
      legal.push_back(all);
    }
  }
  if (legal.empty()) {
    return nullptr;
  }
  return [put, values, legal = std::move(legal)](NumberSource& from) mutable {
    put(legal[from.Below(legal.size())], values);
    return values;
  };
}

}  // namespace lyra::test
