// What every attempt of a concurrent assertion concludes, and the tick it
// concludes at, held against the definitions of Annex F themselves. Properties
// drawn at random over three variables and two local variables are asserted at
// every tick of a trace drawn at random. The program Lyra builds records, for
// each attempt, whether it passed and the tick it reported at, and for each
// declarative assertion the ticks its passes and fails are reported at. The
// same are read off a transcription of the annex's tight satisfaction with
// local variables (F.5.5), neutral satisfaction (F.5.6.1), and weak and strong
// satisfaction by a finite word (F.5.3.2), every derived operator expanded by
// its rewrite in F.3.4.
//
// An attempt has settled at the first tick where the trace so far satisfies
// the property strongly, or fails to satisfy it weakly (F.5.3.2); no tick
// after can change its verdict, so it is reported at that tick. One that no
// tick settles is judged once the run ends on the trace as it stands, which is
// the neutral verdict. Whether a success is vacuous is read on the trace up to
// the report (LRM 16.14.8), which the annex does not fix, so vacuity is not
// compared here.
//
// Half the properties declare two local variables, `x` and `y`, and half
// declare none, whose attempts differ in nothing but where they stand. A
// Boolean reads one, and an assignment sets one, only where it flows (F.5.4),
// so every property drawn is legal; and two partial matches that differ only in
// a local no later read sees are the ones Lyra merges.
//
// The words are the ticks alone. With every letter a tick, the clock rewrites
// of F.5.1 leave every form as it is, and an abort is the synchronous one,
// whose condition is read at the ticks.

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <fstream>
#include <functional>
#include <gmock/gmock.h>
#include <gtest/gtest.h>
#include <map>
#include <memory>
#include <optional>
#include <random>
#include <ranges>
#include <set>
#include <sstream>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "conformance/framework/process.hpp"
#include "conformance/framework/process_matchers.hpp"
#include "lyra/base/overloaded.hpp"
#include "tests/framework/cli_fixture.hpp"

namespace {

using conformance::framework::ExitedWithCode;
using conformance::framework::MakeScratchDir;
using conformance::framework::RunChildProcess;
using lyra::Overloaded;
using lyra::test::ResolveLyra;

// The local variables a property can declare, each of three bits, and a set
// of them as one bit each.
constexpr int kLocals = 2;
constexpr std::array<std::string_view, kLocals> kLocalNames{"x", "y"};
using Locals = std::uint8_t;

auto Only(int local) -> Locals {
  return static_cast<Locals>(1U << static_cast<unsigned>(local));
}
auto Without(Locals set, Locals removed) -> Locals {
  return static_cast<Locals>(set & static_cast<Locals>(~removed));
}

// A local variable context (F.5.5): each local's value, or -1 where the local
// is outside the context's domain.
struct Context {
  std::array<std::int8_t, kLocals> values{-1, -1};
  auto operator<=>(const Context&) const = default;
};

auto Domain(const Context& context) -> Locals {
  Locals domain = 0;
  for (int local = 0; local < kLocals; ++local) {
    if (context.values.at(static_cast<std::size_t>(local)) >= 0) {
      domain |= Only(local);
    }
  }
  return domain;
}

// L|D.
auto Restricted(Context context, Locals domain) -> Context {
  for (int local = 0; local < kLocals; ++local) {
    if ((domain & Only(local)) == 0) {
      context.values.at(static_cast<std::size_t>(local)) = -1;
    }
  }
  return context;
}

// L' and L'' together, each over its own domain; the annex proves the two
// agree where both have a value.
auto Joined(const Context& lhs, const Context& rhs) -> Context {
  Context joined = lhs;
  for (std::size_t local = 0; local < joined.values.size(); ++local) {
    if (joined.values.at(local) < 0)
      joined.values.at(local) = rhs.values.at(local);
  }
  return joined;
}

// A context holding every local of `domain`, each at 0.
auto Holding(Locals domain) -> Context {
  Context context;
  for (int local = 0; local < kLocals; ++local) {
    if ((domain & Only(local)) != 0) {
      context.values.at(static_cast<std::size_t>(local)) = 0;
    }
  }
  return context;
}

// A local's value. A drawn Boolean or assignment reads only a local that flows
// to it, which is always in the context's domain.
auto Local(const Context& context, int local) -> std::uint8_t {
  return static_cast<std::uint8_t>(
      context.values.at(static_cast<std::size_t>(local)));
}

auto Bit(std::uint8_t value, unsigned bit) -> bool {
  return ((value >> bit) & 1U) != 0;
}

// A valuation of `a`, `b` and `c`, bit 0, 1 and 2 of `bits`.
struct Values {
  std::uint8_t bits;
};
// The letter satisfying every Boolean expression.
struct Top {};
// The letter satisfying none.
struct Bottom {};
using Letter = std::variant<Values, Top, Bottom>;

// A Boolean expression, as whether a valuation of `a`, `b` and `c` and a local
// variable context satisfy it.
struct Boolean {
  std::function<bool(std::uint8_t, const Context&)> holds;
};

auto One() -> Boolean {
  return {[](std::uint8_t, const Context&) { return true; }};
}
auto Zero() -> Boolean {
  return {[](std::uint8_t, const Context&) { return false; }};
}
auto Negated(Boolean b) -> Boolean {
  return {[b = std::move(b)](std::uint8_t values, const Context& context) {
    return !b.holds(values, context);
  }};
}

auto Satisfies(const Letter& letter, const Boolean& b, const Context& context)
    -> bool {
  return std::visit(
      Overloaded{
          [&](const Values& values) { return b.holds(values.bits, context); },
          [](const Top&) { return true; },
          [](const Bottom&) { return false; },
      },
      letter);
}

// Finitely many letters, and where the word goes on forever, the one letter it
// repeats from there, which is either of the two the annex adds.
struct Word {
  std::vector<Letter> letters;
  std::optional<Letter> forever;
};

// How far past its letters a sequence is matched on a word that goes on
// forever: further than any sequence drawn here can span.
constexpr std::int64_t kHorizon = 32;

auto Size(const Word& w) -> std::int64_t {
  return static_cast<std::int64_t>(w.letters.size());
}

auto At(const Word& w, std::int64_t i) -> Letter {
  return i < Size(w) ? w.letters[static_cast<std::size_t>(i)] : *w.forever;
}

// The positions a sequence may end at.
auto Reach(const Word& w) -> std::int64_t {
  return w.forever.has_value() ? Size(w) + kHorizon : Size(w);
}

// The positions whose suffixes are distinct: past its letters, every suffix of
// a word that goes on forever is the one repeated letter.
auto Positions(const Word& w) -> std::int64_t {
  return w.forever.has_value() ? Size(w) + 1 : Size(w);
}

// w^{i..}.
auto Suffix(const Word& w, std::int64_t i) -> Word {
  Word suffix{.letters = {}, .forever = w.forever};
  for (std::int64_t k = i; k < Size(w); ++k) {
    suffix.letters.push_back(w.letters[static_cast<std::size_t>(k)]);
  }
  return suffix;
}

// w^{0,j}, then `forever` repeated.
auto PrefixThen(const Word& w, std::int64_t j, Letter forever) -> Word {
  Word prefix{.letters = {}, .forever = forever};
  for (std::int64_t k = 0; k <= j; ++k) prefix.letters.push_back(At(w, k));
  return prefix;
}

// The word with the two added letters exchanged.
auto Bar(const Word& w) -> Word {
  const auto exchanged = [](const Letter& letter) -> Letter {
    return std::visit(
        Overloaded{
            [](const Values& values) -> Letter { return values; },
            [](const Top&) -> Letter { return Bottom{}; },
            [](const Bottom&) -> Letter { return Top{}; },
        },
        letter);
  };
  Word barred;
  for (const Letter& letter : w.letters) {
    barred.letters.push_back(exchanged(letter));
  }
  if (w.forever.has_value()) barred.forever = exchanged(*w.forever);
  return barred;
}

auto Key(const Word& w) -> std::string {
  const auto spelled = [](const Letter& letter) {
    return std::visit(
        Overloaded{
            [](const Values& values) {
              return static_cast<char>('0' + values.bits);
            },
            [](const Top&) { return 'T'; },
            [](const Bottom&) { return 'F'; },
        },
        letter);
  };
  std::string key;
  for (const Letter& letter : w.letters) key += spelled(letter);
  if (w.forever.has_value()) {
    key += '|';
    key += spelled(*w.forever);
  }
  return key;
}

// The value an assignment gives its local, from a valuation of `a`, `b` and
// `c` and the context it is made in.
using Value = std::function<std::uint8_t(std::uint8_t, const Context&)>;

// The unclocked sequence forms of F.3.2.
struct Sequence;
using SequenceRef = std::shared_ptr<const Sequence>;
struct BooleanForm {
  Boolean b;
};
// (1, v = e).
struct AssignmentForm {
  int local = 0;
  Value value;
};
struct ConcatenationForm {
  SequenceRef lhs;
  SequenceRef rhs;
};
struct FusionForm {
  SequenceRef lhs;
  SequenceRef rhs;
};
struct SequenceOrForm {
  SequenceRef lhs;
  SequenceRef rhs;
};
struct IntersectForm {
  SequenceRef lhs;
  SequenceRef rhs;
};
struct FirstMatchForm {
  SequenceRef operand;
};
struct NullRepetitionForm {
  SequenceRef operand;
};
struct UnboundedRepetitionForm {
  SequenceRef operand;
};
using SequenceForm = std::variant<
    BooleanForm, AssignmentForm, ConcatenationForm, FusionForm, SequenceOrForm,
    IntersectForm, FirstMatchForm, NullRepetitionForm, UnboundedRepetitionForm>;

// sample(R) and block(R) of F.5.4, and flow({}, R), from which the annex's
// remark gives flow(X, R) = (X U flow({}, R)) - block(R).
struct Flow {
  Locals sampled = 0;
  Locals blocked = 0;
  Locals flowing = 0;
};

struct Sequence {
  SequenceForm form;
  Flow flow;
};

// flow(X, R).
auto FlowFrom(Locals in, const Sequence& r) -> Locals {
  return Without(static_cast<Locals>(in | r.flow.flowing), r.flow.blocked);
}

auto FlowOf(const SequenceForm& form) -> Flow {
  const auto in_turn = [](const Sequence& lhs, const Sequence& rhs) -> Flow {
    return {
        .sampled = static_cast<Locals>(lhs.flow.sampled | rhs.flow.sampled),
        .blocked = static_cast<Locals>(
            Without(lhs.flow.blocked, rhs.flow.flowing) | rhs.flow.blocked),
        .flowing = FlowFrom(lhs.flow.flowing, rhs)};
  };
  return std::visit(
      Overloaded{
          [](const BooleanForm&) -> Flow { return {}; },
          [](const AssignmentForm& form) -> Flow {
            return {
                .sampled = Only(form.local),
                .blocked = 0,
                .flowing = Only(form.local)};
          },
          [&](const ConcatenationForm& form) {
            return in_turn(*form.lhs, *form.rhs);
          },
          [&](const FusionForm& form) { return in_turn(*form.lhs, *form.rhs); },
          [](const SequenceOrForm& form) -> Flow {
            return {
                .sampled = static_cast<Locals>(
                    form.lhs->flow.sampled | form.rhs->flow.sampled),
                .blocked = static_cast<Locals>(
                    form.lhs->flow.blocked | form.rhs->flow.blocked),
                .flowing = static_cast<Locals>(
                    form.lhs->flow.flowing & form.rhs->flow.flowing)};
          },
          [](const IntersectForm& form) -> Flow {
            const auto blocked = static_cast<Locals>(
                form.lhs->flow.blocked | form.rhs->flow.blocked |
                (form.lhs->flow.sampled & form.rhs->flow.sampled));
            return {
                .sampled = static_cast<Locals>(
                    form.lhs->flow.sampled | form.rhs->flow.sampled),
                .blocked = blocked,
                .flowing = Without(
                    static_cast<Locals>(
                        form.lhs->flow.flowing | form.rhs->flow.flowing),
                    blocked)};
          },
          [](const FirstMatchForm& form) { return form.operand->flow; },
          [](const NullRepetitionForm&) -> Flow { return {}; },
          [](const UnboundedRepetitionForm& form) {
            return form.operand->flow;
          },
      },
      form);
}

// The unclocked property forms of F.3.2.
struct Property;
using PropertyRef = std::shared_ptr<const Property>;
struct StrongSequenceForm {
  SequenceRef sequence;
};
struct WeakSequenceForm {
  SequenceRef sequence;
};
struct NegationForm {
  PropertyRef operand;
};
struct PropertyOrForm {
  PropertyRef lhs;
  PropertyRef rhs;
};
struct PropertyAndForm {
  PropertyRef lhs;
  PropertyRef rhs;
};
struct ImplicationForm {
  SequenceRef antecedent;
  PropertyRef consequent;
};
struct NexttimeForm {
  PropertyRef operand;
};
struct UntilForm {
  PropertyRef lhs;
  PropertyRef rhs;
};
struct AbortForm {
  Boolean condition;
  PropertyRef operand;
};
struct Property {
  std::variant<
      StrongSequenceForm, WeakSequenceForm, NegationForm, PropertyOrForm,
      PropertyAndForm, ImplicationForm, NexttimeForm, UntilForm, AbortForm>
      form;
};

// Where a match of a sequence ends, and the local variable context it yields.
using End = std::pair<std::int64_t, Context>;

// The relations of F.5.5 and F.5.6.1, read as written. A word that goes on
// forever is read at its distinct suffixes, and a sequence is matched on it as
// far as `kHorizon` past its letters. What it has read is kept by the address
// of each form, so every form it is handed outlives it.
//
// F.5.5 lets an assignment made at a letter the annex adds take any value.
// Every letter after it is the same added letter, which satisfies every
// Boolean or none whatever the value, so 0 is taken.
class Annex {
 public:
  // Every j and L1 for which w^{start,j}, L0, L1 tightly satisfy `r`, the
  // empty word standing as start - 1.
  auto Ends(
      const Sequence& r, const Word& w, std::int64_t start, const Context& l0)
      -> std::set<End> {
    auto key = std::tuple{&r, Key(w), start, l0};
    if (const auto found = ends_.find(key); found != ends_.end()) {
      return found->second;
    }
    std::set<End> ends = std::visit(
        Overloaded{
            [&](const BooleanForm& form) -> std::set<End> {
              if (start < Reach(w) && Satisfies(At(w, start), form.b, l0)) {
                return {{start, l0}};
              }
              return {};
            },
            [&](const AssignmentForm& form) -> std::set<End> {
              if (start >= Reach(w)) return {};
              const Letter letter = At(w, start);
              if (!Satisfies(letter, One(), l0)) return {};
              const auto* values = std::get_if<Values>(&letter);
              Context l1 = l0;
              l1.values.at(static_cast<std::size_t>(form.local)) =
                  static_cast<std::int8_t>(
                      values == nullptr ? 0 : form.value(values->bits, l0));
              return {{start, l1}};
            },
            [&](const ConcatenationForm& form) {
              std::set<End> out;
              for (const auto& [k, l] : Ends(*form.lhs, w, start, l0)) {
                out.merge(Ends(*form.rhs, w, k + 1, l));
              }
              return out;
            },
            [&](const FusionForm& form) {
              std::set<End> out;
              for (const auto& [k, l] : Ends(*form.lhs, w, start, l0)) {
                if (k < start) continue;
                for (const End& end : Ends(*form.rhs, w, k, l)) {
                  if (end.first >= k) out.insert(end);
                }
              }
              return out;
            },
            [&](const SequenceOrForm& form) {
              const Locals kept = FlowFrom(Domain(l0), r);
              std::set<End> out;
              for (const Sequence* side : {form.lhs.get(), form.rhs.get()}) {
                for (const auto& [j, l] : Ends(*side, w, start, l0)) {
                  out.insert({j, Restricted(l, kept)});
                }
              }
              return out;
            },
            [&](const IntersectForm& form) {
              const auto from_lhs = Without(
                  FlowFrom(Domain(l0), *form.lhs),
                  static_cast<Locals>(r.flow.blocked | form.rhs->flow.sampled));
              const auto from_rhs = Without(
                  FlowFrom(Domain(l0), *form.rhs),
                  static_cast<Locals>(r.flow.blocked | form.lhs->flow.sampled));
              const std::set<End> lhs = Ends(*form.lhs, w, start, l0);
              std::set<End> out;
              for (const auto& [j, right] : Ends(*form.rhs, w, start, l0)) {
                for (const auto& [i, left] : lhs) {
                  if (i != j) continue;
                  out.insert(
                      {j, Joined(
                              Restricted(left, from_lhs),
                              Restricted(right, from_rhs))});
                }
              }
              return out;
            },
            // An earlier match is looked for in the word with the added
            // letters exchanged, so what a tick yet to come might match never
            // makes a later match one that is not first.
            [&](const FirstMatchForm& form) -> std::set<End> {
              const std::set<End> barred =
                  Ends(*form.operand, Bar(w), start, l0);
              std::set<End> first;
              for (const End& end : Ends(*form.operand, w, start, l0)) {
                if (barred.empty() || end.first <= barred.begin()->first) {
                  first.insert(end);
                }
              }
              return first;
            },
            [&](const NullRepetitionForm&) -> std::set<End> {
              return {{start - 1, l0}};
            },
            [&](const UnboundedRepetitionForm& form) {
              std::set<End> out;
              std::vector<End> frontier{{start - 1, l0}};
              while (!frontier.empty()) {
                const auto [from, l] = frontier.back();
                frontier.pop_back();
                for (const End& end : Ends(*form.operand, w, from + 1, l)) {
                  if (out.insert(end).second) frontier.push_back(end);
                }
              }
              return out;
            },
        },
        r.form);
    ends_.emplace(std::move(key), ends);
    return ends;
  }

  // w, L0 |= strong(r).
  auto Strongly(const Sequence& r, const Word& w, const Context& l0) -> bool {
    return std::ranges::any_of(
        Ends(r, w, 0, l0), [](const End& end) { return end.first >= 0; });
  }

  // w, L0 |= p.
  auto Holds(const Property& p, const Word& w, const Context& l0) -> bool {
    auto key = std::tuple{&p, Key(w), l0};
    if (const auto found = holds_.find(key); found != holds_.end()) {
      return found->second;
    }
    const bool holds = std::visit(
        Overloaded{
            [&](const StrongSequenceForm& form) {
              return Strongly(*form.sequence, w, l0);
            },
            // Past the word's letters, w^{0,j} then Top repeated is the same
            // word at every j where Top repeats, and where Bottom does no match
            // reaches past the letters at any j; so its distinct positions
            // decide.
            [&](const WeakSequenceForm& form) {
              return std::ranges::all_of(
                  std::views::iota(std::int64_t{0}, Positions(w)),
                  [&](std::int64_t j) {
                    return Strongly(
                        *form.sequence, PrefixThen(w, j, Top{}), l0);
                  });
            },
            [&](const NegationForm& form) {
              return !Holds(*form.operand, Bar(w), l0);
            },
            [&](const PropertyOrForm& form) {
              return Holds(*form.lhs, w, l0) || Holds(*form.rhs, w, l0);
            },
            [&](const PropertyAndForm& form) {
              return Holds(*form.lhs, w, l0) && Holds(*form.rhs, w, l0);
            },
            [&](const ImplicationForm& form) {
              return std::ranges::all_of(
                  Ends(*form.antecedent, Bar(w), 0, l0), [&](const End& end) {
                    return end.first < 0 ||
                           Holds(
                               *form.consequent, Suffix(w, end.first),
                               end.second);
                  });
            },
            [&](const NexttimeForm& form) {
              // The annex prints |w| = 0. LRM 16.12.10 holds a weak nexttime
              // where no further tick comes, which is |w| <= 1.
              const bool last = !w.forever.has_value() && Size(w) <= 1;
              return last || Holds(*form.operand, Suffix(w, 1), l0);
            },
            [&](const UntilForm& form) {
              for (std::int64_t j = 0; j < Positions(w); ++j) {
                if (Holds(*form.rhs, Suffix(w, j), l0)) return true;
                if (!Holds(*form.lhs, Suffix(w, j), l0)) return false;
              }
              return true;
            },
            [&](const AbortForm& form) {
              if (Holds(*form.operand, w, l0)) return true;
              for (std::int64_t i = 0; i < Positions(w); ++i) {
                if (Satisfies(At(w, i), form.condition, l0) &&
                    Holds(*form.operand, PrefixThen(w, i - 1, Top{}), l0)) {
                  return true;
                }
              }
              return false;
            },
        },
        p.form);
    holds_.emplace(std::move(key), holds);
    return holds;
  }

 private:
  std::map<
      std::tuple<const Sequence*, std::string, std::int64_t, Context>,
      std::set<End>>
      ends_;
  std::map<std::tuple<const Property*, std::string, Context>, bool> holds_;
};

auto MakeSequence(SequenceForm form) -> SequenceRef {
  Flow flow = FlowOf(form);
  return std::make_shared<const Sequence>(
      Sequence{.form = std::move(form), .flow = flow});
}
auto MakeProperty(auto form) -> PropertyRef {
  return std::make_shared<const Property>(Property{.form = std::move(form)});
}

auto Bool(Boolean b) -> SequenceRef {
  return MakeSequence(BooleanForm{.b = std::move(b)});
}
auto Cat(SequenceRef lhs, SequenceRef rhs) -> SequenceRef {
  return MakeSequence(
      ConcatenationForm{.lhs = std::move(lhs), .rhs = std::move(rhs)});
}

// The upper bound of a range, or `$`.
using Bound = std::optional<int>;

// R[*m], R[*m:n] and R[*m:$] (F.3.4.2.1).
auto Repeat(const SequenceRef& r, int m) -> SequenceRef {
  if (m == 0) return MakeSequence(NullRepetitionForm{.operand = r});
  return Cat(Repeat(r, m - 1), r);
}
auto Repeat(const SequenceRef& r, int m, Bound n) -> SequenceRef {
  if (!n.has_value()) {
    const SequenceRef plus =
        MakeSequence(UnboundedRepetitionForm{.operand = r});
    if (m == 0) {
      return MakeSequence(SequenceOrForm{.lhs = Repeat(r, 0), .rhs = plus});
    }
    if (m == 1) return plus;
    return Cat(Repeat(r, m - 1), plus);
  }
  if (m == *n) return Repeat(r, m);
  return MakeSequence(
      SequenceOrForm{.lhs = Repeat(r, m, *n - 1), .rhs = Repeat(r, *n)});
}
auto AnyLength() -> SequenceRef {
  return Repeat(Bool(One()), 0, std::nullopt);
}

// R1 ##[m:n] R2 (F.3.4.2.2).
auto Delay(const SequenceRef& lhs, int m, Bound n, const SequenceRef& rhs)
    -> SequenceRef {
  if (m == 0) {
    const SequenceRef fused = MakeSequence(FusionForm{.lhs = lhs, .rhs = rhs});
    if (n == 0) return fused;
    return MakeSequence(
        SequenceOrForm{.lhs = fused, .rhs = Delay(lhs, 1, n, rhs)});
  }
  const Bound less = n.has_value() ? Bound{*n - 1} : Bound{std::nullopt};
  return Cat(Cat(lhs, Repeat(Bool(One()), m - 1, less)), rhs);
}

// b[->m:n] and b[=m:n] (F.3.4.2.3).
auto Goto(const Boolean& b, int m, Bound n) -> SequenceRef {
  return Repeat(Cat(Repeat(Bool(Negated(b)), 0, std::nullopt), Bool(b)), m, n);
}
auto Nonconsecutive(const Boolean& b, int m, Bound n) -> SequenceRef {
  return Cat(Goto(b, m, n), Repeat(Bool(Negated(b)), 0, std::nullopt));
}

auto Not(PropertyRef p) -> PropertyRef {
  return MakeProperty(NegationForm{.operand = std::move(p)});
}
auto Or(PropertyRef lhs, PropertyRef rhs) -> PropertyRef {
  return MakeProperty(
      PropertyOrForm{.lhs = std::move(lhs), .rhs = std::move(rhs)});
}
auto And(PropertyRef lhs, PropertyRef rhs) -> PropertyRef {
  return MakeProperty(
      PropertyAndForm{.lhs = std::move(lhs), .rhs = std::move(rhs)});
}
auto Implies(SequenceRef antecedent, PropertyRef consequent) -> PropertyRef {
  return MakeProperty(
      ImplicationForm{
          .antecedent = std::move(antecedent),
          .consequent = std::move(consequent)});
}
auto Next(PropertyRef p) -> PropertyRef {
  return MakeProperty(NexttimeForm{.operand = std::move(p)});
}
auto Until(PropertyRef lhs, PropertyRef rhs) -> PropertyRef {
  return MakeProperty(UntilForm{.lhs = std::move(lhs), .rhs = std::move(rhs)});
}
auto Weak(SequenceRef r) -> PropertyRef {
  return MakeProperty(WeakSequenceForm{.sequence = std::move(r)});
}

// The derived property operators of F.3.4.3.
auto Always(const PropertyRef& p) -> PropertyRef {
  return Until(p, Weak(Bool(Zero())));
}
auto SEventually(const PropertyRef& p) -> PropertyRef {
  return Not(Always(Not(p)));
}
auto NextAfter(int m, const PropertyRef& p) -> PropertyRef {
  if (m == 0) return Implies(Bool(One()), p);
  return Next(NextAfter(m - 1, p));
}
auto StrongNextAfter(int m, const PropertyRef& p) -> PropertyRef {
  return Not(NextAfter(m, Not(p)));
}
auto EventuallyWithin(int m, int n, const PropertyRef& p) -> PropertyRef {
  if (m == n) return NextAfter(m, p);
  return Or(EventuallyWithin(m, n - 1, p), NextAfter(n, p));
}
auto AlwaysWithin(int m, int n, const PropertyRef& p) -> PropertyRef {
  if (m == n) return NextAfter(m, p);
  return And(AlwaysWithin(m, n - 1, p), NextAfter(n, p));
}
auto SUntil(const PropertyRef& p, const PropertyRef& q) -> PropertyRef {
  return And(Until(p, q), SEventually(q));
}
auto IfElse(const Boolean& b, const PropertyRef& p, const PropertyRef& q)
    -> PropertyRef {
  return And(Implies(Bool(b), p), Or(Weak(Bool(b)), q));
}

// A form drawn at random: its text as an assertion writes it, and what it is
// in the annex's own forms.
struct DrawnSequence {
  std::string text;
  SequenceRef core;
};
struct DrawnProperty {
  std::string text;
  PropertyRef core;
};

// A Boolean expression or an assigned value, with the locals it reads.
struct NamedBoolean {
  std::string text;
  Boolean b;
  Locals reads;
};
struct NamedValue {
  std::string text;
  Value value;
  Locals reads;
};

auto OverTrace(std::function<bool(std::uint8_t)> holds) -> Boolean {
  return {[holds = std::move(holds)](std::uint8_t values, const Context&) {
    return holds(values);
  }};
}

auto Booleans() -> const std::vector<NamedBoolean>& {
  const auto over_trace = [](std::string text, auto holds) {
    return NamedBoolean{
        .text = std::move(text), .b = OverTrace(holds), .reads = 0};
  };
  static const std::vector<NamedBoolean> booleans{
      over_trace("a", [](std::uint8_t v) { return Bit(v, 0); }),
      over_trace("b", [](std::uint8_t v) { return Bit(v, 1); }),
      over_trace("c", [](std::uint8_t v) { return Bit(v, 2); }),
      over_trace("!a", [](std::uint8_t v) { return !Bit(v, 0); }),
      over_trace("!b", [](std::uint8_t v) { return !Bit(v, 1); }),
      over_trace("!c", [](std::uint8_t v) { return !Bit(v, 2); }),
      over_trace(
          "(a && b)", [](std::uint8_t v) { return Bit(v, 0) && Bit(v, 1); }),
      over_trace(
          "(b || c)", [](std::uint8_t v) { return Bit(v, 1) || Bit(v, 2); }),
      over_trace(
          "(a != c)", [](std::uint8_t v) { return Bit(v, 0) != Bit(v, 2); }),
      NamedBoolean{
          .text = "(x == {c, b, a})",
          .b = {[](std::uint8_t v, const Context& l) {
            return Local(l, 0) == v;
          }},
          .reads = Only(0)},
      NamedBoolean{
          .text = "x[1]",
          .b = {[](std::uint8_t, const Context& l) {
            return Bit(Local(l, 0), 1);
          }},
          .reads = Only(0)},
      NamedBoolean{
          .text = "(y[0] != b)",
          .b = {[](std::uint8_t v, const Context& l) {
            return Bit(Local(l, 1), 0) != Bit(v, 1);
          }},
          .reads = Only(1)},
      NamedBoolean{
          .text = "(x == y)",
          .b = {[](std::uint8_t, const Context& l) {
            return Local(l, 0) == Local(l, 1);
          }},
          .reads = static_cast<Locals>(Only(0) | Only(1))},
  };
  return booleans;
}

auto AssignedValues() -> const std::vector<NamedValue>& {
  static const std::vector<NamedValue> values{
      NamedValue{
          .text = "{c, b, a}",
          .value = [](std::uint8_t v, const Context&) { return v; },
          .reads = 0},
      NamedValue{
          .text = "x + 3'd1",
          .value =
              [](std::uint8_t, const Context& l) {
                return static_cast<std::uint8_t>((Local(l, 0) + 1U) & 7U);
              },
          .reads = Only(0)},
      NamedValue{
          .text = "y ^ {c, b, a}",
          .value =
              [](std::uint8_t v, const Context& l) {
                return static_cast<std::uint8_t>(Local(l, 1) ^ v);
              },
          .reads = Only(1)},
      NamedValue{
          .text = "(x & y)",
          .value =
              [](std::uint8_t, const Context& l) {
                return static_cast<std::uint8_t>(Local(l, 0) & Local(l, 1));
              },
          .reads = static_cast<Locals>(Only(0) | Only(1))},
  };
  return values;
}

// `{b, a} === 2'b01` and `{b, a} === 2'b10`.
auto LowOnly() -> Boolean {
  return OverTrace([](std::uint8_t v) { return (v & 3U) == 1U; });
}
auto HighOnly() -> Boolean {
  return OverTrace([](std::uint8_t v) { return (v & 3U) == 2U; });
}

class Draw {
 public:
  Draw(std::uint32_t seed, bool assigns_locals)
      : random_(seed), assigns_locals_(assigns_locals) {
  }

  auto Below(std::size_t n) -> int {
    return static_cast<int>(random_() % n);
  }

  // One of `forms`, drawn and then made.
  template <typename T, std::size_t N>
  auto OneOf(const std::array<std::function<T()>, N>& forms) -> T {
    return OneOfFirst(N, forms);
  }
  // One of the first `count` of `forms`.
  template <typename T, std::size_t N>
  auto OneOfFirst(
      std::size_t count, const std::array<std::function<T()>, N>& forms) -> T {
    return forms.at(static_cast<std::size_t>(Below(count)))();
  }

  // One of `all` that reads only locals of `in`.
  template <typename T>
  auto Reading(const std::vector<T>& all, Locals in) -> const T& {
    std::vector<const T*> readable;
    for (const T& each : all) {
      if (Without(each.reads, in) == 0) readable.push_back(&each);
    }
    return *readable.at(static_cast<std::size_t>(Below(readable.size())));
  }

  // The operand of a goto or nonconsecutive repetition, a variable alone.
  auto Variable() -> const NamedBoolean& {
    return Booleans().at(static_cast<std::size_t>(Below(3)));
  }

  // An upper bound from `m` to `m + 3`, or `$`.
  auto UpTo(int m) -> Bound {
    if (Below(4) == 0) return std::nullopt;
    return m + Below(4);
  }
  static auto Spell(int m, Bound n) -> std::string {
    return n.has_value() ? std::format("{}:{}", m, *n) : std::format("{}:$", m);
  }

  // A sequence that may read the locals of `in`, the ones flowing into it.
  auto AnySequence(int depth, Locals in) -> DrawnSequence {
    if (depth == 0 || Below(3) == 0) {
      const NamedBoolean& leaf = Reading(Booleans(), in);
      return {.text = leaf.text, .core = Bool(leaf.b)};
    }
    const std::array<std::function<DrawnSequence()>, 14> forms{
        [&]() -> DrawnSequence {
          const DrawnSequence lhs = AnySequence(depth - 1, in);
          const DrawnSequence rhs =
              AnySequence(depth - 1, FlowFrom(in, *lhs.core));
          const int k = Below(4);
          return {
              .text = std::format("({} ##{} {})", lhs.text, k, rhs.text),
              .core = Delay(lhs.core, k, k, rhs.core)};
        },
        [&]() -> DrawnSequence {
          const DrawnSequence lhs = AnySequence(depth - 1, in);
          const DrawnSequence rhs =
              AnySequence(depth - 1, FlowFrom(in, *lhs.core));
          const int m = Below(4);
          const Bound n = UpTo(m);
          return {
              .text = std::format(
                  "({} ##[{}] {})", lhs.text, Spell(m, n), rhs.text),
              .core = Delay(lhs.core, m, n, rhs.core)};
        },
        [&]() -> DrawnSequence {
          const DrawnSequence operand = AnySequence(depth - 1, in);
          const int m = Below(4);
          const Bound n = UpTo(m);
          return {
              .text = std::format("(##[{}] {})", Spell(m, n), operand.text),
              .core = Cat(Repeat(Bool(One()), m, n), operand.core)};
        },
        [&]() -> DrawnSequence {
          const DrawnSequence lhs = AnySequence(depth - 1, in);
          const DrawnSequence rhs = AnySequence(depth - 1, in);
          return {
              .text = std::format("({} or {})", lhs.text, rhs.text),
              .core = MakeSequence(
                  SequenceOrForm{.lhs = lhs.core, .rhs = rhs.core})};
        },
        [&]() -> DrawnSequence {
          const DrawnSequence lhs = AnySequence(depth - 1, in);
          const DrawnSequence rhs = AnySequence(depth - 1, in);
          const SequenceRef pad = AnyLength();
          return {
              .text = std::format("({} and {})", lhs.text, rhs.text),
              .core = MakeSequence(
                  SequenceOrForm{
                      .lhs = MakeSequence(
                          IntersectForm{
                              .lhs = Cat(lhs.core, pad), .rhs = rhs.core}),
                      .rhs = MakeSequence(
                          IntersectForm{
                              .lhs = lhs.core, .rhs = Cat(rhs.core, pad)})})};
        },
        [&]() -> DrawnSequence {
          const DrawnSequence lhs = AnySequence(depth - 1, in);
          const DrawnSequence rhs = AnySequence(depth - 1, in);
          return {
              .text = std::format("({} intersect {})", lhs.text, rhs.text),
              .core = MakeSequence(
                  IntersectForm{.lhs = lhs.core, .rhs = rhs.core})};
        },
        [&]() -> DrawnSequence {
          const DrawnSequence operand = AnySequence(depth - 1, in);
          return {
              .text = std::format("first_match({})", operand.text),
              .core = MakeSequence(FirstMatchForm{.operand = operand.core})};
        },
        [&]() -> DrawnSequence {
          const NamedBoolean& b = Reading(Booleans(), in);
          const DrawnSequence operand = AnySequence(depth - 1, in);
          return {
              .text = std::format("({} throughout {})", b.text, operand.text),
              .core = MakeSequence(
                  IntersectForm{
                      .lhs = Repeat(Bool(b.b), 0, std::nullopt),
                      .rhs = operand.core})};
        },
        [&]() -> DrawnSequence {
          const DrawnSequence lhs = AnySequence(depth - 1, in);
          const DrawnSequence rhs = AnySequence(depth - 1, in);
          const SequenceRef pad = AnyLength();
          return {
              .text = std::format("({} within {})", lhs.text, rhs.text),
              .core = MakeSequence(
                  IntersectForm{
                      .lhs = Cat(Cat(pad, lhs.core), pad), .rhs = rhs.core})};
        },
        [&]() -> DrawnSequence {
          // A later iteration reads what an earlier one leaves flowing, so
          // the operand keeps every local that flows into it.
          DrawnSequence operand = AnySequence(depth - 1, in);
          while (Without(in, FlowFrom(in, *operand.core)) != 0) {
            operand = AnySequence(depth - 1, in);
          }
          const int m = Below(3);
          const Bound n = UpTo(m);
          return {
              .text = std::format("({})[*{}]", operand.text, Spell(m, n)),
              .core = Repeat(operand.core, m, n)};
        },
        [&]() -> DrawnSequence {
          const NamedBoolean& b = Variable();
          const int m = 1 + Below(2);
          const Bound n = UpTo(m);
          return {
              .text = std::format("{}[->{}]", b.text, Spell(m, n)),
              .core = Goto(b.b, m, n)};
        },
        [&]() -> DrawnSequence {
          const NamedBoolean& b = Variable();
          const int m = 1 + Below(2);
          const Bound n = UpTo(m);
          return {
              .text = std::format("{}[={}]", b.text, Spell(m, n)),
              .core = Nonconsecutive(b.b, m, n)};
        },
        [&] { return Assigning(depth, in); },
        [&] { return Assigning(depth, in); },
    };
    return OneOfFirst(forms.size() - (assigns_locals_ ? 0 : 2), forms);
  }

  // (R, v = e, ...), which is R ##0 (1, v = e) ##0 ... (F.3.4.2).
  auto Assigning(int depth, Locals in) -> DrawnSequence {
    DrawnSequence assigned = Nonempty(depth - 1, in);
    Locals flowing = FlowFrom(in, *assigned.core);
    const int count = 1 + Below(2);
    for (int k = 0; k < count; ++k) {
      const int local = Below(kLocals);
      const NamedValue& value = Reading(AssignedValues(), flowing);
      assigned.text += std::format(
          ", {} = {}", kLocalNames.at(static_cast<std::size_t>(local)),
          value.text);
      assigned.core = MakeSequence(
          FusionForm{
              .lhs = assigned.core,
              .rhs = MakeSequence(
                  AssignmentForm{.local = local, .value = value.value})});
      flowing |= Only(local);
    }
    assigned.text = std::format("({})", assigned.text);
    return assigned;
  }

  // A sequence the empty word does not tightly satisfy.
  auto Nonempty(int depth, Locals in) -> DrawnSequence {
    for (;;) {
      DrawnSequence drawn = AnySequence(depth, in);
      Annex annex;
      if (!AdmitsEmpty(annex, *drawn.core, in)) return drawn;
    }
  }

  static auto AdmitsEmpty(Annex& annex, const Sequence& r, Locals in) -> bool {
    return std::ranges::any_of(
        annex.Ends(r, Word{}, 0, Holding(in)),
        [](const End& end) { return end.first < 0; });
  }

  // A sequence a property may take: no empty match, and some match (F.3.2).
  auto PropertySequence(int depth, Locals in) -> DrawnSequence {
    for (;;) {
      DrawnSequence drawn = AnySequence(depth, in);
      Annex annex;
      if (!AdmitsEmpty(annex, *drawn.core, in) &&
          annex.Strongly(
              *drawn.core, Word{.letters = {}, .forever = Top{}},
              Holding(in))) {
        return drawn;
      }
    }
  }

  // A property that is a sequence, which may read the locals of `in`.
  auto SequenceProperty(int depth, Locals in) -> DrawnProperty {
    const DrawnSequence sequence = PropertySequence(depth, in);
    const std::array<std::function<DrawnProperty()>, 3> strengths{
        [&]() -> DrawnProperty {
          return {.text = sequence.text, .core = Weak(sequence.core)};
        },
        [&]() -> DrawnProperty {
          return {
              .text = std::format("strong({})", sequence.text),
              .core =
                  MakeProperty(StrongSequenceForm{.sequence = sequence.core})};
        },
        [&]() -> DrawnProperty {
          return {
              .text = std::format("weak({})", sequence.text),
              .core = Weak(sequence.core)};
        },
    };
    return OneOf(strengths);
  }

  // One whose sequence has two parts that end together.
  auto JoinedSequenceProperty(int depth, Locals in) -> DrawnProperty {
    for (;;) {
      DrawnProperty drawn = SequenceProperty(depth, in);
      if (drawn.text.contains(" intersect ") ||
          drawn.text.contains(" within ")) {
        return drawn;
      }
    }
  }

  // A property that may read the locals of `in`.
  auto AnyProperty(int depth, Locals in) -> DrawnProperty {
    if (depth == 0 || Below(4) == 0) return SequenceProperty(2, in);
    const auto unary = [&](std::string_view op, auto make) -> DrawnProperty {
      const DrawnProperty operand = AnyProperty(depth - 1, in);
      return {
          .text = std::format("({} {})", op, operand.text),
          .core = make(operand.core)};
    };
    const auto binary = [&](std::string_view op, auto make) -> DrawnProperty {
      const DrawnProperty lhs = AnyProperty(depth - 1, in);
      const DrawnProperty rhs = AnyProperty(depth - 1, in);
      return {
          .text = std::format("({} {} {})", lhs.text, op, rhs.text),
          .core = make(lhs.core, rhs.core)};
    };
    const auto implication = [&](std::string_view op,
                                 auto make) -> DrawnProperty {
      const DrawnSequence antecedent = PropertySequence(2, in);
      const DrawnProperty consequent =
          AnyProperty(depth - 1, FlowFrom(in, *antecedent.core));
      return {
          .text =
              std::format("({} {} {})", antecedent.text, op, consequent.text),
          .core = make(antecedent.core, consequent.core)};
    };
    const auto overlapping = [](const SequenceRef& r, const PropertyRef& p) {
      return Implies(r, p);
    };
    const auto nonoverlapping = [](const SequenceRef& r, const PropertyRef& p) {
      return Implies(Cat(r, Bool(One())), p);
    };
    const auto implies = [](const PropertyRef& p, const PropertyRef& q) {
      return Or(Not(p), q);
    };
    const int m = Below(2);
    const int n = m + Below(3);
    const std::array<std::function<DrawnProperty()>, 30> forms{
        [&] { return unary("not", Not); },
        [&] { return binary("and", And); },
        [&] { return binary("or", Or); },
        [&] { return binary("implies", implies); },
        [&] {
          return binary("iff", [&](const PropertyRef& p, const PropertyRef& q) {
            return And(implies(p, q), implies(q, p));
          });
        },
        [&] { return implication("|->", overlapping); },
        [&] { return implication("|=>", nonoverlapping); },
        [&] {
          return implication(
              "#-#", [&](const SequenceRef& r, const PropertyRef& p) {
                return Not(overlapping(r, Not(p)));
              });
        },
        [&] {
          return implication(
              "#=#", [&](const SequenceRef& r, const PropertyRef& p) {
                return Not(nonoverlapping(r, Not(p)));
              });
        },
        [&]() -> DrawnProperty {
          const NamedBoolean& b = Reading(Booleans(), in);
          const DrawnProperty then = AnyProperty(depth - 1, in);
          return {
              .text = std::format("(if ({}) {})", b.text, then.text),
              .core = Implies(Bool(b.b), then.core)};
        },
        [&]() -> DrawnProperty {
          const NamedBoolean& b = Reading(Booleans(), in);
          const DrawnProperty then = AnyProperty(depth - 1, in);
          const DrawnProperty otherwise = AnyProperty(depth - 1, in);
          return {
              .text = std::format(
                  "(if ({}) {} else {})", b.text, then.text, otherwise.text),
              .core = IfElse(b.b, then.core, otherwise.core)};
        },
        [&]() -> DrawnProperty {
          const DrawnProperty first = AnyProperty(depth - 1, in);
          const DrawnProperty second = AnyProperty(depth - 1, in);
          const DrawnProperty rest = AnyProperty(depth - 1, in);
          return {
              .text = std::format(
                  "(case ({{b, a}}) 2'b01: {}; 2'b10: {}; default: {}; "
                  "endcase)",
                  first.text, second.text, rest.text),
              .core = IfElse(
                  LowOnly(), first.core,
                  IfElse(HighOnly(), second.core, rest.core))};
        },
        [&] { return unary("nexttime", Next); },
        [&] {
          return unary(
              std::format("nexttime [{}]", n),
              [&](const PropertyRef& p) { return NextAfter(n, p); });
        },
        [&] {
          return unary("s_nexttime", [&](const PropertyRef& p) {
            return StrongNextAfter(1, p);
          });
        },
        [&] {
          return unary(
              std::format("s_nexttime [{}]", n + 1),
              [&](const PropertyRef& p) { return StrongNextAfter(n + 1, p); });
        },
        [&] { return unary("always", Always); },
        [&] {
          return unary(
              std::format("always [{}:{}]", m, n),
              [&](const PropertyRef& p) { return AlwaysWithin(m, n, p); });
        },
        [&] {
          return unary(
              std::format("always [{}:$]", m), [&](const PropertyRef& p) {
                return m == 0 ? Always(p) : NextAfter(m, Always(p));
              });
        },
        [&] {
          return unary(
              std::format("s_always [{}:{}]", m, n), [&](const PropertyRef& p) {
                return Not(EventuallyWithin(m, n, Not(p)));
              });
        },
        [&] {
          return unary(
              std::format("eventually [{}:{}]", m, n),
              [&](const PropertyRef& p) { return EventuallyWithin(m, n, p); });
        },
        [&] { return unary("s_eventually", SEventually); },
        [&] {
          return unary(
              std::format("s_eventually [{}:{}]", m, n),
              [&](const PropertyRef& p) {
                return Not(AlwaysWithin(m, n, Not(p)));
              });
        },
        [&] {
          return unary(
              std::format("s_eventually [{}:$]", m), [&](const PropertyRef& p) {
                return m == 0 ? SEventually(p)
                              : StrongNextAfter(m, SEventually(p));
              });
        },
        [&] { return binary("until", Until); },
        [&] { return binary("s_until", SUntil); },
        [&] {
          return binary(
              "until_with", [](const PropertyRef& p, const PropertyRef& q) {
                return Until(p, And(p, q));
              });
        },
        [&] {
          return binary(
              "s_until_with", [](const PropertyRef& p, const PropertyRef& q) {
                return SUntil(p, And(p, q));
              });
        },
        // An abort condition reads no local variable (LRM 16.12.14).
        [&]() -> DrawnProperty {
          const NamedBoolean& b = Reading(Booleans(), 0);
          const DrawnProperty operand = AnyProperty(depth - 1, in);
          return {
              .text =
                  std::format("(sync_accept_on ({}) {})", b.text, operand.text),
              .core = MakeProperty(
                  AbortForm{.condition = b.b, .operand = operand.core})};
        },
        [&]() -> DrawnProperty {
          const NamedBoolean& b = Reading(Booleans(), 0);
          const DrawnProperty operand = AnyProperty(depth - 1, in);
          return {
              .text =
                  std::format("(sync_reject_on ({}) {})", b.text, operand.text),
              .core = Not(MakeProperty(
                  AbortForm{.condition = b.b, .operand = Not(operand.core)}))};
        },
    };
    return OneOf(forms);
  }

  auto Trace(int ticks) -> std::vector<std::uint8_t> {
    std::vector<std::uint8_t> trace;
    for (int t = 0; t < ticks; ++t) {
      trace.push_back(static_cast<std::uint8_t>(Below(8)));
    }
    return trace;
  }

 private:
  std::mt19937 random_;
  bool assigns_locals_;
};

constexpr int kProperties = 40;
constexpr int kDeepSequences = 40;
constexpr int kJoinedSequences = 60;
constexpr int kTicks = 24;
// The time the run ends at, after the last tick, where an attempt still in
// flight reports.
constexpr int kEnd = 10 * kTicks;

// The design asserting each property at every tick of `trace`, which writes
// each tick's values between ticks and ends after the last. Each property is
// asserted twice: as a declaration, counting the passes and fails reported at
// each tick, and in a procedure clocked as the property is, where each attempt
// saves the tick it started at (LRM 16.14.6.1) and its action records what it
// concluded and when. Once the run has stopped the design prints both.
auto Design(
    const std::vector<DrawnProperty>& properties, bool declares_locals,
    const std::vector<std::uint8_t>& trace) -> std::string {
  std::string values;
  for (const std::uint8_t v : trace) {
    values += std::format("{}3'd{}", values.empty() ? "" : ", ", v);
  }
  std::string assertions;
  for (std::size_t k = 0; k < properties.size(); ++k) {
    assertions += std::format(
        "  property p{0};\n"
        "{2}"
        "    {1};\n"
        "  endproperty\n"
        "  assert property (@(posedge clk) p{0})\n"
        "    passes[{0}][int'($time) / 10]++;\n"
        "  else\n"
        "    fails[{0}][int'($time) / 10]++;\n"
        "  always @(posedge clk) begin\n"
        "    automatic int start = int'($time / 10);\n"
        "    assert property (p{0}) begin\n"
        "      reports[{0}][start]++;\n"
        "      held[{0}][start] = 1;\n"
        "      at[{0}][start] = int'($time);\n"
        "    end else begin\n"
        "      reports[{0}][start]++;\n"
        "      held[{0}][start] = 0;\n"
        "      at[{0}][start] = int'($time);\n"
        "    end\n"
        "  end\n",
        k, properties[k].text, declares_locals ? "    bit [2:0] x, y;\n" : "");
  }
  return std::format(
      R"(module Test;
  logic clk = 0;
  logic a, b, c;
  int passes [{0}][{1} + 1];
  int fails [{0}][{1} + 1];
  int reports [{0}][{1}];
  bit held [{0}][{1}];
  int at [{0}][{1}];
  logic [2:0] trace [{1}] = '{{{2}}};

  always #5 clk = ~clk;

  initial begin
    for (int t = 0; t < {1}; t++) begin
      {{c, b, a}} = trace[t];
      #10;
    end
    $finish;
  end

{3}
  final
    for (int k = 0; k < {0}; k++) begin
      for (int t = 0; t <= {1}; t++)
        $display("declared %0d %0d %0d %0d", k, t, passes[k][t], fails[k][t]);
      for (int s = 0; s < {1}; s++)
        $display("attempt %0d %0d %0d %0d %0d", k, s, reports[k][s],
                 held[k][s], at[k][s]);
    end
endmodule
)",
      properties.size(), trace.size(), values, assertions);
}

// The ticks a declared assertion's attempts passed at and those they failed at,
// one entry an attempt and kTicks once the run has ended.
struct Verdicts {
  std::vector<std::int64_t> passes;
  std::vector<std::int64_t> fails;
};

// What the annex concludes of one attempt.
struct Conclusion {
  bool holds = false;
  // The tick, counted from the attempt's start, where the trace so far
  // satisfies the property strongly or fails to satisfy it weakly (F.5.3.2);
  // none where no tick of the trace does, so the neutral verdict decides.
  std::optional<std::int64_t> settled;
};

// The annex's conclusion on the attempt starting at each tick of `trace`.
auto Annexed(
    const DrawnProperty& property, const std::vector<std::uint8_t>& trace)
    -> std::vector<Conclusion> {
  Annex annex;
  const Property& p = *property.core;
  std::vector<Conclusion> conclusions;
  for (std::size_t start = 0; start < trace.size(); ++start) {
    Word word;
    for (std::size_t t = start; t < trace.size(); ++t) {
      word.letters.emplace_back(Values{.bits = trace[t]});
    }
    std::optional<Conclusion> settled;
    for (std::int64_t j = 0; j < Size(word) && !settled.has_value(); ++j) {
      if (annex.Holds(p, PrefixThen(word, j, Bottom{}), Context{})) {
        settled = Conclusion{.holds = true, .settled = j};
      } else if (!annex.Holds(p, PrefixThen(word, j, Top{}), Context{})) {
        settled = Conclusion{.holds = false, .settled = j};
      }
    }
    conclusions.push_back(settled.value_or(
        Conclusion{
            .holds = annex.Holds(p, word, Context{}),
            .settled = std::nullopt}));
  }
  return conclusions;
}

// What Lyra's design recorded of one attempt.
struct Report {
  int reports = 0;
  bool held = false;
  int at = 0;
};

struct Recorded {
  std::vector<Verdicts> declared;
  std::vector<std::vector<Report>> attempts;
};

auto Read(std::string_view out, std::size_t properties) -> Recorded {
  Recorded recorded{
      .declared = std::vector<Verdicts>(properties),
      .attempts = std::vector<std::vector<Report>>(
          properties, std::vector<Report>(kTicks))};
  std::istringstream lines{std::string(out)};
  std::string word;
  while (lines >> word) {
    std::size_t k = 0;
    if (word == "declared") {
      std::int64_t tick = 0;
      std::size_t passes = 0;
      std::size_t fails = 0;
      lines >> k >> tick >> passes >> fails;
      if (k < properties) {
        Verdicts& verdicts = recorded.declared[k];
        verdicts.passes.insert(verdicts.passes.end(), passes, tick);
        verdicts.fails.insert(verdicts.fails.end(), fails, tick);
      }
    } else if (word == "attempt") {
      std::size_t start = 0;
      Report report;
      int held = 0;
      lines >> k >> start >> report.reports >> held >> report.at;
      report.held = held != 0;
      if (k < properties && start < recorded.attempts[k].size()) {
        recorded.attempts[k][start] = report;
      }
    }
  }
  return recorded;
}

// The tick an attempt reported at, kTicks where it reported once the run had
// ended.
auto ReportTick(const Report& report) -> std::int64_t {
  return report.at == kEnd ? kTicks : (report.at - 5) / 10;
}

// The tick the attempt starting at `start` settles at, kTicks where none does.
auto SettlesAt(const Conclusion& annexed, std::int64_t start) -> std::int64_t {
  return annexed.settled.has_value() ? start + *annexed.settled : kTicks;
}

// Whether Lyra's report of the attempt starting at `start` agrees with the
// annex: the same verdict, at the tick it settles.
auto Agrees(const Report& report, const Conclusion& annexed, std::int64_t start)
    -> bool {
  return report.reports == 1 && report.held == annexed.holds &&
         ReportTick(report) == SettlesAt(annexed, start);
}

auto Spelled(const std::vector<std::int64_t>& ticks) -> std::string {
  std::string spelled;
  for (const std::int64_t tick : ticks) spelled += std::format(" {}", tick);
  return spelled;
}

auto Spelled(bool holds, std::optional<std::int64_t> tick) -> std::string {
  return std::format(
      "{}@{}", holds ? 'P' : 'F',
      tick.has_value() ? std::to_string(*tick) : std::string("end"));
}

// A seed, and whether the properties drawn from it declare local variables.
class AssertionVerdicts
    : public testing::TestWithParam<std::tuple<std::uint32_t, bool>> {};

TEST_P(AssertionVerdicts, EveryAttemptConcludesAsTheAnnexReadsItsTrace) {
  const auto lyra = ResolveLyra();
  ASSERT_TRUE(std::filesystem::exists(lyra)) << lyra.string();
  const std::uint32_t seed = std::get<0>(GetParam());
  const bool with_locals = std::get<1>(GetParam());
  Draw draw(seed, with_locals);
  std::vector<DrawnProperty> properties;
  for (int k = 0; k < kProperties; ++k) {
    properties.push_back(draw.AnyProperty(3, 0));
  }
  const std::vector<std::uint8_t> trace = draw.Trace(kTicks);
  // Deep enough for an operator to stand in one that begins it at several ticks
  // and to wait itself.
  for (int k = 0; k < kDeepSequences; ++k) {
    properties.push_back(draw.SequenceProperty(3, 0));
  }
  for (int k = 0; k < kJoinedSequences; ++k) {
    properties.push_back(draw.JoinedSequenceProperty(3, 0));
  }

  auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << Design(properties, with_locals, trace);
  const auto program = *tmp_or / "sim";
  const std::vector<std::string> build = {
      "build",
      "--top",
      "Test",
      "--cache-dir",
      (*tmp_or / "cache").string(),
      "-o",
      program.string(),
      src.string()};
  const auto built = RunChildProcess(lyra, build);
  ASSERT_THAT(built, ExitedWithCode(0))
      << built.stdout_text << built.stderr_text;
  const auto ran = RunChildProcess(program, {});
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;

  std::string spelled;
  for (const std::uint8_t v : trace) spelled += static_cast<char>('0' + v);
  const Recorded recorded = Read(ran.stdout_text, properties.size());
  for (std::size_t k = 0; k < properties.size(); ++k) {
    const std::vector<Conclusion> annexed = Annexed(properties[k], trace);
    Verdicts settles;
    std::string expected;
    std::string reported;
    bool agree = true;
    for (std::size_t start = 0; start < annexed.size(); ++start) {
      const Conclusion& conclusion = annexed[start];
      const Report& report = recorded.attempts[k][start];
      const auto from = static_cast<std::int64_t>(start);
      (conclusion.holds ? settles.passes : settles.fails)
          .push_back(SettlesAt(conclusion, from));
      agree = agree && Agrees(report, conclusion, from);
      expected += " " + Spelled(
                            conclusion.holds,
                            conclusion.settled.has_value()
                                ? std::optional{from + *conclusion.settled}
                                : std::nullopt);
      const std::int64_t tick = ReportTick(report);
      reported += " " + Spelled(
                            report.held, tick == kTicks ? std::nullopt
                                                        : std::optional{tick});
      if (report.reports != 1) {
        reported += std::format("(x{})", report.reports);
      }
    }
    const auto context = [&] {
      return std::format(
          "seed {}, property {}: {}\n  the trace, c b a as bits 2 1 0: {}"
          "\n  per attempt, the verdict and the tick it settles at:"
          "\n    the annex:{}\n    Lyra:     {}",
          seed, k, properties[k].text, spelled, expected, reported);
    };
    EXPECT_TRUE(agree) << context();
    // A declared assertion's report does not say which attempt it is of.
    const Verdicts& declared = recorded.declared[k];
    std::ranges::sort(settles.passes);
    std::ranges::sort(settles.fails);
    EXPECT_TRUE(
        declared.passes == settles.passes && declared.fails == settles.fails)
        << context() << "\n  Declared, it passed at" << Spelled(declared.passes)
        << "\n  and failed at" << Spelled(declared.fails);
  }
}

INSTANTIATE_TEST_SUITE_P(
    Drawn, AssertionVerdicts,
    testing::Combine(testing::Values(1U, 2U, 3U, 4U, 5U), testing::Bool()));

// A property waiting `length` ticks for something, and what an attempt of it
// beginning at tick `start` of a trace comes to: the tick it settles at, the
// end of the trace where the run ends first, and whether it holds.
struct WaitingProperty {
  std::string text;
  std::function<std::pair<std::int64_t, bool>(
      const std::vector<std::uint8_t>& trace, std::int64_t start,
      std::int64_t length)>
      settles;
};

// How many attempts wait at once decides how many blocks of rows they take. So
// each form is asked for with fewer waiting than one block holds and with more,
// and two have an attempt of every tick wait.
TEST(AssertionVerdictsOfLongWaits, AreThoseOfShortOnes) {
  constexpr std::int64_t kLongTrace = 600;
  constexpr std::int64_t kFrom = 61;
  constexpr std::int64_t kTo = 67;
  const auto high = [](const std::vector<std::uint8_t>& trace, std::int64_t t,
                       unsigned bit) {
    return Bit(trace.at(static_cast<std::size_t>(t)), bit);
  };
  const std::vector<WaitingProperty> forms{
      {.text = "a |-> ##{0} b",
       .settles =
           [&](const auto& trace, std::int64_t start, std::int64_t length) {
             if (!high(trace, start, 0)) return std::pair{start, true};
             if (start + length >= kLongTrace)
               return std::pair{kLongTrace, true};
             return std::pair{start + length, high(trace, start + length, 1)};
           }},
      {.text = "a |-> ##[1:{0}] c",
       .settles =
           [&](const auto& trace, std::int64_t start, std::int64_t length) {
             if (!high(trace, start, 0)) return std::pair{start, true};
             for (std::int64_t t = start + 1; t <= start + length; ++t) {
               if (t == kLongTrace) return std::pair{t, true};
               if (high(trace, t, 2)) return std::pair{t, true};
             }
             return std::pair{start + length, false};
           }},
      {.text = "##{0} b",
       .settles =
           [&](const auto& trace, std::int64_t start, std::int64_t length) {
             if (start + length >= kLongTrace) {
               return std::pair{kLongTrace, true};
             }
             return std::pair{start + length, high(trace, start + length, 1)};
           }},
      {.text = "##[1:{0}] c",
       .settles =
           [&](const auto& trace, std::int64_t start, std::int64_t length) {
             for (std::int64_t t = start + 1; t <= start + length; ++t) {
               if (t == kLongTrace || high(trace, t, 2)) {
                 return std::pair{t, true};
               }
             }
             return std::pair{start + length, false};
           }},
      {.text = "a |-> !c[*{0}] ##1 b",
       .settles =
           [&](const auto& trace, std::int64_t start, std::int64_t length) {
             if (!high(trace, start, 0)) return std::pair{start, true};
             for (std::int64_t t = start; t < start + length; ++t) {
               if (t == kLongTrace) return std::pair{t, true};
               if (high(trace, t, 2)) return std::pair{t, false};
             }
             if (start + length == kLongTrace) {
               return std::pair{kLongTrace, true};
             }
             return std::pair{start + length, high(trace, start + length, 1)};
           }},
      {.text = "a |-> ##{0} b ##[1:$] c",
       .settles =
           [&](const auto& trace, std::int64_t start, std::int64_t length) {
             if (!high(trace, start, 0)) return std::pair{start, true};
             if (start + length >= kLongTrace)
               return std::pair{kLongTrace, true};
             if (!high(trace, start + length, 1)) {
               return std::pair{start + length, false};
             }
             for (std::int64_t t = start + length + 1; t < kLongTrace; ++t) {
               if (high(trace, t, 2)) return std::pair{t, true};
             }
             return std::pair{kLongTrace, true};
           }},
  };

  // `c` is rare, so attempts wait for it about as long as the lengths asked.
  std::mt19937 random(1);
  std::vector<std::uint8_t> trace;
  std::string values;
  for (std::int64_t t = 0; t < kLongTrace; ++t) {
    const bool a = random() % 2 == 0;
    const bool b = random() % 3 != 0;
    const bool c = random() % 60 == 0;
    trace.push_back(
        static_cast<std::uint8_t>(
            (a ? 1U : 0U) | (b ? 2U : 0U) | (c ? 4U : 0U)));
    values += std::format("{}{}", values.empty() ? "" : ", ", trace.back());
  }
  std::string assertions;
  std::vector<std::string> texts;
  std::vector<Verdicts> settles;
  for (const WaitingProperty& form : forms) {
    for (std::int64_t length = kFrom; length <= kTo; ++length) {
      const std::string text =
          std::vformat(form.text, std::make_format_args(length));
      assertions += std::format(
          "  assert property (@(posedge clk) {1})\n"
          "    passes[{0}][int'($time) / 10]++;\n"
          "  else\n"
          "    fails[{0}][int'($time) / 10]++;\n",
          texts.size(), text);
      texts.push_back(text);
      Verdicts each;
      for (std::int64_t start = 0; start < kLongTrace; ++start) {
        const auto [at, holds] = form.settles(trace, start, length);
        (holds ? each.passes : each.fails).push_back(at);
      }
      settles.push_back(std::move(each));
    }
  }
  const auto tmp_or = MakeScratchDir();
  ASSERT_TRUE(tmp_or.has_value()) << tmp_or.error();
  const auto src = *tmp_or / "test.sv";
  std::ofstream(src) << std::format(
      R"(module Test;
  logic clk = 0;
  logic a, b, c;
  int passes [{0}][{1} + 1];
  int fails [{0}][{1} + 1];
  logic [2:0] trace [{1}] = '{{{2}}};
  always #5 clk = ~clk;
  initial begin
    for (int t = 0; t < {1}; t++) begin
      {{c, b, a}} = trace[t];
      #10;
    end
    $finish;
  end
{3}
  final
    for (int k = 0; k < {0}; k++)
      for (int t = 0; t <= {1}; t++)
        $display("declared %0d %0d %0d %0d", k, t, passes[k][t], fails[k][t]);
endmodule
)",
      texts.size(), kLongTrace, values, assertions);
  const std::vector<std::string> run = {
      "run",       "--top", "Test", "--cache-dir", (*tmp_or / "cache").string(),
      src.string()};
  const auto ran = RunChildProcess(ResolveLyra(), run);
  ASSERT_THAT(ran, ExitedWithCode(0)) << ran.stdout_text << ran.stderr_text;
  const Recorded recorded = Read(ran.stdout_text, texts.size());
  for (std::size_t k = 0; k < texts.size(); ++k) {
    std::ranges::sort(settles[k].passes);
    std::ranges::sort(settles[k].fails);
    EXPECT_EQ(recorded.declared[k].passes, settles[k].passes) << texts[k];
    EXPECT_EQ(recorded.declared[k].fails, settles[k].fails) << texts[k];
    EXPECT_FALSE(settles[k].fails.empty()) << texts[k];
  }
}

}  // namespace
