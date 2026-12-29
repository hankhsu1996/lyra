#include "tests/framework/random_class.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <initializer_list>
#include <iterator>
#include <map>
#include <optional>
#include <random>
#include <ranges>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"

namespace lyra::test {

namespace {

constexpr std::string_view kNames = "abcd";
constexpr int kMostVariables = 4;
constexpr int kMostVariableBits = 9;
constexpr int kMostVariableBitsBesideAnArray = 4;
constexpr int kMostElements = 2;
constexpr int kSizeBits = 2;

auto NameOf(std::size_t v) -> std::string {
  return std::string{kNames.substr(v, 1)};
}

// The generator's choices. A library's distributions are free to differ from
// one implementation to the next, so each choice is made here from the
// engine's own numbers, which the standard fixes ([rand.predef]).
class Choices {
 public:
  explicit Choices(std::uint64_t number) : engine_(number) {
  }

  // From 0 up to but not including `count`.
  auto Below(int count) -> int {
    return static_cast<int>(engine_() % static_cast<std::uint64_t>(count));
  }
  auto Between(int low, int high) -> int {
    return low + Below(high - low + 1);
  }
  auto Percent(int chance) -> bool {
    return Below(100) < chance;
  }
  auto OneOf(std::initializer_list<std::string_view> texts)
      -> std::string_view {
    return *std::next(texts.begin(), Below(static_cast<int>(texts.size())));
  }
  auto OneOf(std::initializer_list<int> values) -> int {
    return *std::next(values.begin(), Below(static_cast<int>(values.size())));
  }

 private:
  std::mt19937_64 engine_;
};

// What an expression may name.
struct Named {
  std::string name;
  int width = 1;
  VariableSet reads = 0;
};

// Writes expressions over what it is handed, noting which of it they name.
// Every operand is written before the text around it is, since a call's
// arguments are evaluated in an order each compiler picks.
class ExpressionWriter {
 public:
  ExpressionWriter(Choices& choices, std::vector<Named> named)
      : choices_(&choices), named_(std::move(named)) {
  }

  [[nodiscard]] auto Reads() const -> VariableSet {
    return reads_;
  }

  // A constant, or something named, whole or in part.
  auto Leaf() -> std::string {
    if (choices_->Percent(30)) {
      const int k = choices_->Below(10);
      switch (choices_->Below(5)) {
        case 0:
          return std::format("{}", k);
        case 1:
          return std::format("-{}", k);
        case 2:
          return std::format("3'd{}", k % 8);
        case 3:
          return std::format("3'sd{}", k % 4);
        default:
          return std::format("8'h{:x}", k * 7);
      }
    }
    const Named& of = Any();
    switch (choices_->Below(7)) {
      case 0:
        return std::format("{}[0]", of.name);
      case 1:
        return std::format("{}[{}:0]", of.name, of.width - 1);
      case 2:
        return std::format("$signed({})", of.name);
      case 3:
        return std::format("$unsigned({})", of.name);
      default:
        return of.name;
    }
  }

  // Something of a size of its own, as a concatenation or a reduction takes.
  auto SizedLeaf() -> std::string {
    const Named& of = Any();
    switch (choices_->Below(4)) {
      case 0:
        return std::format("{}[0]", of.name);
      case 1:
        return std::format("2'({})", of.name);
      case 2:
        return std::format("{{2{{{}[0]}}}}", of.name);
      default:
        return of.name;
    }
  }

  auto Value(int depth) -> std::string {
    if (depth == 0) {
      return Leaf();
    }
    const int form = choices_->Below(16);
    if (form < 5) {
      const std::string lhs = Operand(depth);
      const std::string_view op =
          choices_->OneOf({"+", "-", "*", "&", "|", "^", "~^"});
      return std::format("({} {} {})", lhs, op, Operand(depth));
    }
    switch (form) {
      case 5: {
        const std::string lhs = Operand(depth);
        const std::string_view op = choices_->OneOf({"<<", ">>", ">>>", "<<<"});
        return std::format("({} {} {})", lhs, op, choices_->Below(4));
      }
      case 6: {
        const std::string lhs = Operand(depth);
        return std::format("({} >> ({} & 3))", lhs, Operand(depth));
      }
      case 7: {
        const std::string lhs = Operand(depth);
        const std::string_view op = choices_->OneOf({"/", "%"});
        return std::format("({} {} {})", lhs, op, DivisorNeverZero());
      }
      case 8: {
        const std::string on = Test(depth - 1);
        const std::string where_true = Operand(depth);
        return std::format("({} ? {} : {})", on, where_true, Operand(depth));
      }
      case 9: {
        const std::string high = SizedLeaf();
        return std::format("{{{}, {}}}", high, SizedLeaf());
      }
      case 10: {
        const std::string_view op = choices_->OneOf({"-", "~", "+"});
        return std::format("({}({}))", op, Operand(depth));
      }
      case 11: {
        const int width = choices_->OneOf({3, 6, 9});
        return std::format("{}'({})", width, Operand(depth));
      }
      case 12:
        return std::format("({} ** 2)", Operand(depth));
      case 13: {
        const std::string_view counted =
            choices_->OneOf({"'0", "'1", "'0, '1", "'x, '1"});
        return std::format("$countbits({}, {})", Operand(depth), counted);
      }
      case 14: {
        const std::string_view function =
            choices_->OneOf({"$countones", "$clog2"});
        return std::format("{}({})", function, Operand(depth));
      }
      default: {
        const std::string_view op = choices_->OneOf({"&", "|", "^", "~&"});
        return std::format("({}{})", op, SizedLeaf());
      }
    }
  }

  // An expression that is true or false.
  auto Test(int depth) -> std::string {
    const int form = choices_->Below(depth == 0 ? 6 : 10);
    if (form < 6) {
      const std::string lhs = Value(depth);
      const std::string_view op =
          choices_->OneOf({"==", "==", "!=", "<", "<=", ">", ">="});
      return std::format("({} {} {})", lhs, op, Value(depth));
    }
    switch (form) {
      case 6: {
        const std::string lhs = Test(depth - 1);
        const std::string_view op = choices_->OneOf({"&&", "||", "->", "<->"});
        return std::format("({} {} {})", lhs, op, Test(depth - 1));
      }
      case 7:
        return std::format("(!{})", Test(depth - 1));
      case 8: {
        const std::string_view function =
            choices_->OneOf({"$onehot", "$onehot0"});
        return std::format("{}({})", function, Value(depth));
      }
      default: {
        const std::string sought = Value(depth);
        const std::string member = Leaf();
        const int low = choices_->Below(4);
        return std::format(
            "({} inside {{{}, [{}:{}]}})", sought, member, low,
            choices_->Between(3, 9));
      }
    }
  }

  // A test of one variable, or of two different ones, each read whole.
  auto PlainTest() -> std::string {
    const int k = choices_->Between(-2, 7);
    const Named& of = Any();
    const Named* const other = Other(of);
    switch (choices_->Below(other == nullptr ? 3 : 6)) {
      case 0:
        return std::format("(int'({}) == {})", of.name, k);
      case 1:
        return std::format("(int'({}) != {})", of.name, k);
      case 2:
        return std::format("(int'({}) inside {{[{}:7], -1}})", of.name, k);
      case 3:
        reads_ |= other->reads;
        return std::format("(int'({}) == int'({}))", of.name, other->name);
      case 4:
        reads_ |= other->reads;
        return std::format("(int'({}) < int'({}))", of.name, other->name);
      default:
        reads_ |= other->reads;
        return std::format(
            "(int'({}) + int'({}) == {})", of.name, other->name, k);
    }
  }

 private:
  auto DivisorNeverZero() -> std::string {
    switch (choices_->Below(4)) {
      case 0:
        return "3";
      case 1:
        return "-3";
      case 2:
        return "2";
      default:
        return std::format("({} | 1)", Leaf());
    }
  }

  // One that is not `of`, or nothing where there is no other.
  auto Other(const Named& of) -> const Named* {
    if (named_.size() < 2) {
      return nullptr;
    }
    const auto at = static_cast<std::size_t>(&of - named_.data());
    const int past = choices_->Between(1, static_cast<int>(named_.size()) - 1);
    return &named_[(at + static_cast<std::size_t>(past)) % named_.size()];
  }

  auto Any() -> const Named& {
    const Named& of = named_[static_cast<std::size_t>(
        choices_->Below(static_cast<int>(named_.size())))];
    reads_ |= of.reads;
    return of;
  }
  auto Operand(int depth) -> std::string {
    return Value(choices_->Below(depth));
  }

  Choices* choices_;
  std::vector<Named> named_;
  VariableSet reads_ = 0;
};

// The kinds of class made. One that holds an array or calls a function has only
// hard constraints: the standard has a size and a function's arguments chosen
// ahead of what depends on them (LRM 18.5.7.1, 18.5.11), so which soft
// constraints can still be kept is not read off the finished answer.
enum class ClassKind : std::uint8_t {
  kConstraints,
  kArray,
  kFunctions,
};

class ClassMaker {
 public:
  explicit ClassMaker(std::uint64_t number) : choices_(number) {
  }

  auto Make() -> RandomClass {
    if (choices_.Percent(24)) {
      kind_ = choices_.Percent(50) ? ClassKind::kArray : ClassKind::kFunctions;
    }
    if (kind_ == ClassKind::kArray) {
      made_.array = RandomArray{
          .width = choices_.Between(1, 2), .is_signed = choices_.Percent(30)};
    }
    MakeVariables();
    // Half the classes read their variables whole and plainly, so that what
    // their constraints do to each other is not lost among expressions almost
    // nothing satisfies.
    plain_ = kind_ == ClassKind::kConstraints && choices_.Percent(50);
    const int count = choices_.Between(1, 5);
    for (int n = 0; n < count; ++n) {
      AddConstraint();
    }
    return std::move(made_);
  }

 private:
  void MakeVariables() {
    const int most =
        made_.array ? kMostVariableBitsBesideAnArray : kMostVariableBits;
    const int count = choices_.Between(2, kMostVariables);
    int bits = 0;
    for (int v = 0; v < count; ++v) {
      const RandomVariable variable{
          .width = choices_.Between(1, 3),
          .is_signed = choices_.Percent(30),
          .cyclic = false};
      if (bits + variable.width > most) {
        break;
      }
      bits += variable.width;
      made_.variables.push_back(variable);
    }
    // A cyclic variable may stand in no distribution, `unique`, ordering or
    // soft constraint (LRM 18.5.3, 18.5.4, 18.5.9, 18.5.13).
    if (choices_.Percent(10)) {
      const int v = AnyVariable();
      made_.variables[static_cast<std::size_t>(v)].cyclic = true;
      cyclic_ = v;
    }
  }

  auto AnyVariable() -> int {
    return choices_.Below(static_cast<int>(made_.variables.size()));
  }

  // The variables a constraint may name, which leave a cyclic one out where
  // the constraint may not name it.
  auto Nameable(bool cyclic_allowed) -> std::vector<int> {
    std::vector<int> out;
    for (int v = 0; std::cmp_less(v, made_.variables.size()); ++v) {
      if (cyclic_allowed || v != cyclic_) {
        out.push_back(v);
      }
    }
    return out;
  }

  auto Writer(bool cyclic_allowed) -> ExpressionWriter {
    std::vector<Named> named;
    for (const int v : Nameable(cyclic_allowed)) {
      named.push_back(NamedVariable(static_cast<std::size_t>(v)));
    }
    return {choices_, std::move(named)};
  }

  [[nodiscard]] auto NamedVariable(std::size_t v) const -> Named {
    return {
        .name = NameOf(v),
        .width = made_.variables[v].width,
        .reads = VariableSet{1} << v};
  }

  auto WithIndex(Condition condition) -> Condition {
    condition.index = conditions_++;
    return condition;
  }

  auto MakeCondition(bool cyclic_allowed, bool plain) -> Condition {
    ExpressionWriter writer = Writer(cyclic_allowed);
    std::string test = plain ? writer.PlainTest() : writer.Test(2);
    return WithIndex(
        {.loop = "",
         .expression = std::move(test),
         .reads = writer.Reads(),
         .calls = false,
         .index = 0});
  }

  // One that reads the array: at each element, between neighbours, its size, a
  // reduction of it (LRM 18.5.7.2), or an element its size may not hold.
  auto MakeArrayCondition() -> Condition {
    ExpressionWriter writer = Writer(true);
    std::string loop;
    std::string test;
    switch (choices_.Below(5)) {
      case 0: {
        std::vector<Named> named{
            {.name = "q[i]", .width = made_.array->width, .reads = 0}};
        for (std::size_t v = 0; v < made_.variables.size(); ++v) {
          named.push_back(NamedVariable(v));
        }
        writer = ExpressionWriter(choices_, std::move(named));
        loop = "foreach (q[i]) ";
        test = writer.Test(1);
        break;
      }
      case 1:
        loop = "foreach (q[i]) if (i > 0) ";
        test =
            std::format("(q[i] {} q[i-1])", choices_.OneOf({"!=", "<=", ">="}));
        break;
      case 2: {
        const std::string_view op = choices_.OneOf({"==", "<", ">", "!="});
        test = std::format("(q.size() {} {})", op, writer.Value(1));
        break;
      }
      case 3: {
        const std::string_view reduced = choices_.OneOf({"sum", "or", "xor"});
        const std::string_view op = choices_.OneOf({"==", "<", ">"});
        test = std::format(
            "(q.{}() with (int'(item)) {} {})", reduced, op, writer.Value(1));
        break;
      }
      default: {
        const std::string_view op = choices_.OneOf({"==", "!=", "<"});
        test =
            std::format("((q.size() > 1) -> (q[1] {} {}))", op, writer.Leaf());
        break;
      }
    }
    return WithIndex(
        {.loop = std::move(loop),
         .expression = std::move(test),
         .reads = writer.Reads(),
         .calls = false,
         .index = 0});
  }

  // What a function is handed is solved before the other variables of the
  // constraint, and it is an error where those orders go round in a circle
  // (LRM 18.5.11), so every call is handed the first variable.
  auto MakeCallingCondition() -> Condition {
    ExpressionWriter handed(choices_, {NamedVariable(0)});
    ExpressionWriter writer = Writer(true);
    const std::string_view function = choices_.OneOf({"twice", "mixed"});
    const std::string argument = handed.Leaf();
    const std::string_view op = choices_.OneOf({"==", "<", ">", "!="});
    std::string test =
        std::format("({}({}) {} {})", function, argument, op, writer.Value(1));
    return WithIndex(
        {.loop = "",
         .expression = std::move(test),
         .reads = handed.Reads() | writer.Reads(),
         .calls = true,
         .index = 0});
  }

  auto MakeHardCondition() -> Condition {
    if (kind_ == ClassKind::kArray && choices_.Percent(70)) {
      return MakeArrayCondition();
    }
    if (kind_ == ClassKind::kFunctions && choices_.Percent(60)) {
      return MakeCallingCondition();
    }
    return MakeCondition(true, plain_);
  }

  auto MakeDistribution(int subject) -> Distribution {
    const RandomVariable& of =
        made_.variables[static_cast<std::size_t>(subject)];
    const int lowest = of.is_signed ? -(1 << (of.width - 1)) : 0;
    const int highest = lowest + (1 << of.width) - 1;
    Distribution made{.subject = subject, .items = {}, .default_weight = 0};
    const int count = choices_.Between(1, 3);
    int all = 0;
    for (int n = 0; n < count; ++n) {
      const int low = choices_.Between(lowest, highest);
      const int high =
          choices_.Percent(50) ? low : choices_.Between(low, highest);
      const int weight = choices_.OneOf({0, 1, 1, 3, 9});
      all += weight;
      const bool per_value = choices_.Percent(50);
      std::optional<int> weighed_by;
      if (choices_.Percent(20)) {
        const std::vector<int> named = Nameable(false);
        weighed_by = named[static_cast<std::size_t>(
            choices_.Below(static_cast<int>(named.size())))];
      }
      made.items.push_back(
          {.low = low,
           .high = high,
           .weight = weight,
           .weighed_by = weighed_by,
           .per_value = per_value});
    }
    if (all == 0) {
      made.items.front().weight = 1;
    }
    made.default_weight = choices_.OneOf({0, 0, 1, 4});
    return made;
  }

  void AddConstraint() {
    Constraint made;
    const int kind = kind_ == ClassKind::kConstraints ? choices_.Below(18) : 0;
    bool guardable = true;
    if (kind < 5) {
      made.body = MakeHardCondition();
    } else if (kind < 8) {
      made.soft = true;
      made.body = MakeCondition(false, plain_);
    } else if (kind < 12) {
      const std::vector<int> subjects = Nameable(false);
      made.soft = choices_.Percent(40);
      made.body = MakeDistribution(
          subjects[static_cast<std::size_t>(
              choices_.Below(static_cast<int>(subjects.size())))]);
    } else if (kind == 12) {
      std::optional<AllDifferent> alike = MakeAllDifferent();
      if (!alike) {
        return;
      }
      made.body = *std::move(alike);
    } else if (kind < 16) {
      std::optional<DisableSoft> disabled = MakeDisable();
      if (!disabled) {
        return;
      }
      made.body = *disabled;
    } else {
      std::optional<SolvedBefore> order = MakeOrder();
      if (!order) {
        return;
      }
      made.body = *order;
      guardable = false;
    }
    const bool disables = std::holds_alternative<DisableSoft>(made.body);
    if (guardable && choices_.Percent(disables ? 60 : 30)) {
      Condition condition = MakeCondition(!made.soft, plain_);
      made.guard = Guard{
          .condition = std::move(condition), .negated = choices_.Percent(40)};
    }
    made_.constraints.push_back(std::move(made));
  }

  // The largest set of variables of one type, or nothing where no two are.
  auto MakeAllDifferent() -> std::optional<AllDifferent> {
    std::map<std::pair<int, bool>, std::vector<int>> by_type;
    for (const int v : Nameable(false)) {
      const RandomVariable& of = made_.variables[static_cast<std::size_t>(v)];
      by_type[{of.width, of.is_signed}].push_back(v);
    }
    AllDifferent largest;
    for (const auto& [type, alike] : by_type) {
      if (alike.size() > largest.variables.size()) {
        largest.variables = alike;
      }
    }
    if (largest.variables.size() < 2) {
      return std::nullopt;
    }
    return largest;
  }

  // One that drops something: it names a variable some soft constraint before
  // it names, or is not made where there is none.
  auto MakeDisable() -> std::optional<DisableSoft> {
    std::vector<int> named;
    for (int v = 0; std::cmp_less(v, made_.variables.size()); ++v) {
      if (std::ranges::any_of(
              made_.constraints, [&](const Constraint& constraint) {
                return (NamedBySoft(constraint) & (VariableSet{1} << v)) != 0;
              })) {
        named.push_back(v);
      }
    }
    if (named.empty()) {
      return std::nullopt;
    }
    return DisableSoft{
        .variable = named[static_cast<std::size_t>(
            choices_.Below(static_cast<int>(named.size())))]};
  }

  // One names the earlier declared first, so no orders of a class go round in
  // a circle.
  auto MakeOrder() -> std::optional<SolvedBefore> {
    const std::vector<int> among = Nameable(false);
    if (among.size() < 2) {
      return std::nullopt;
    }
    const int first = choices_.Below(static_cast<int>(among.size()) - 1);
    const int after =
        choices_.Between(first + 1, static_cast<int>(among.size()) - 1);
    return SolvedBefore{
        .first = among[static_cast<std::size_t>(first)],
        .after = among[static_cast<std::size_t>(after)]};
  }

  Choices choices_;
  RandomClass made_;
  ClassKind kind_ = ClassKind::kConstraints;
  bool plain_ = false;
  std::optional<int> cyclic_;
  int conditions_ = 0;
};

auto TextOf(const Distribution& weighed) -> std::string {
  std::string items;
  for (const WeightedRange& item : weighed.items) {
    items += items.empty() ? "" : ", ";
    items += item.low == item.high
                 ? std::format("{}", item.low)
                 : std::format("[{}:{}]", item.low, item.high);
    items += std::format(
        " {} {}", item.per_value ? ":=" : ":/",
        item.weighed_by
            ? std::format(
                  "$unsigned({})",
                  NameOf(static_cast<std::size_t>(*item.weighed_by)))
            : std::format("{}", item.weight));
  }
  if (weighed.default_weight != 0) {
    items += std::format(", default :/ {}", weighed.default_weight);
  }
  return std::format(
      "{} dist {{{}}};", NameOf(static_cast<std::size_t>(weighed.subject)),
      items);
}

auto TextOf(const Constraint& constraint) -> std::string {
  const std::string stated = std::visit(
      Overloaded{
          [](const Condition& condition) {
            return std::format("{};", condition.expression);
          },
          [](const Distribution& weighed) { return TextOf(weighed); },
          [](const AllDifferent& alike) {
            std::string names;
            for (const int v : alike.variables) {
              names += names.empty() ? "" : ", ";
              names += NameOf(static_cast<std::size_t>(v));
            }
            return std::format("unique {{{}}};", names);
          },
          [](const SolvedBefore& order) {
            return std::format(
                "solve {} before {};",
                NameOf(static_cast<std::size_t>(order.first)),
                NameOf(static_cast<std::size_t>(order.after)));
          },
          [](const DisableSoft& disabled) {
            return std::format(
                "disable soft {};",
                NameOf(static_cast<std::size_t>(disabled.variable)));
          }},
      constraint.body);
  const auto* condition = std::get_if<Condition>(&constraint.body);
  const std::string whole = std::format(
      "{}{}{}", condition != nullptr ? condition->loop : "",
      constraint.soft ? "soft " : "", stated);
  if (!constraint.guard) {
    return whole;
  }
  const Guard& guard = *constraint.guard;
  return guard.negated
             ? std::format(
                   "if ({}) {{ }} else {{ {} }}", guard.condition.expression,
                   whole)
             : std::format("{} -> {{ {} }}", guard.condition.expression, whole);
}

// Every condition the class states, wherever it states it.
auto ConditionsOf(const RandomClass& drawn) -> std::vector<const Condition*> {
  std::vector<const Condition*> out;
  for (const Constraint& constraint : drawn.constraints) {
    if (constraint.guard) {
      out.push_back(&constraint.guard->condition);
    }
    if (const auto* body = std::get_if<Condition>(&constraint.body)) {
      out.push_back(body);
    }
  }
  return out;
}

auto SignText(bool is_signed) -> std::string_view {
  return is_signed ? "signed " : "";
}

// What the class declares: its random variables, then its constraints.
auto MembersText(const RandomClass& drawn) -> std::string {
  std::string text;
  for (std::size_t v = 0; v < drawn.variables.size(); ++v) {
    const RandomVariable& of = drawn.variables[v];
    text += std::format(
        "    {} bit {}[{}:0] {};\n", of.cyclic ? "randc" : "rand",
        SignText(of.is_signed), of.width - 1, NameOf(v));
  }
  if (drawn.array) {
    text += std::format(
        "    rand bit {}[{}:0] q [];\n"
        "    constraint size {{ q.size() <= {}; }}\n",
        SignText(drawn.array->is_signed), drawn.array->width - 1,
        kMostElements);
  }
  for (std::size_t n = 0; n < drawn.constraints.size(); ++n) {
    text += std::format(
        "    constraint k{} {{ {} }}\n", n, TextOf(drawn.constraints[n]));
  }
  return text;
}

auto KindOf(const Constraint& constraint) -> std::string {
  const std::string_view kind = std::visit(
      Overloaded{
          [](const Condition& condition) -> std::string_view {
            if (condition.calls) {
              return "condition calling a function";
            }
            return condition.loop.empty() ? "condition"
                                          : "condition on each element";
          },
          [](const Distribution& weighed) -> std::string_view {
            const bool by_a_variable = std::ranges::any_of(
                weighed.items, [](const WeightedRange& item) {
                  return item.weighed_by.has_value();
                });
            return by_a_variable ? "dist weighed by a variable" : "dist";
          },
          [](const AllDifferent&) -> std::string_view { return "unique"; },
          [](const SolvedBefore&) -> std::string_view {
            return "solve before";
          },
          [](const DisableSoft&) -> std::string_view {
            return "disable soft";
          }},
      constraint.body);
  return std::format(
      "{}{}{}", constraint.soft ? "soft " : "", kind,
      constraint.guard ? " under a condition" : "");
}

}  // namespace

auto NamedBySoft(const Constraint& constraint) -> VariableSet {
  if (!constraint.soft) {
    return 0;
  }
  if (const auto* condition = std::get_if<Condition>(&constraint.body)) {
    return condition->reads;
  }
  const auto& weighed = std::get<Distribution>(constraint.body);
  VariableSet named = VariableSet{1} << weighed.subject;
  for (const WeightedRange& item : weighed.items) {
    named |= item.weighed_by ? VariableSet{1} << *item.weighed_by : 0;
  }
  return named;
}

auto RandomClassOf(std::uint64_t number) -> RandomClass {
  return ClassMaker(number).Make();
}

auto Reductions(const RandomClass& drawn) -> std::vector<RandomClass> {
  std::vector<RandomClass> out;
  for (std::size_t n = 0; n < drawn.constraints.size(); ++n) {
    RandomClass less = drawn;
    less.constraints.erase(
        less.constraints.begin() + static_cast<std::ptrdiff_t>(n));
    out.push_back(std::move(less));
  }
  for (std::size_t n = 0; n < drawn.constraints.size(); ++n) {
    if (drawn.constraints[n].guard) {
      RandomClass less = drawn;
      less.constraints[n].guard.reset();
      out.push_back(std::move(less));
    }
  }
  for (std::size_t n = 0; n < drawn.constraints.size(); ++n) {
    const auto* weighed = std::get_if<Distribution>(&drawn.constraints[n].body);
    const std::size_t items = weighed != nullptr ? weighed->items.size() : 0;
    for (std::size_t i = 0; i < items; ++i) {
      if (weighed->items[i].weighed_by) {
        RandomClass less = drawn;
        std::get<Distribution>(less.constraints[n].body)
            .items[i]
            .weighed_by.reset();
        out.push_back(std::move(less));
      }
    }
  }
  for (std::size_t v = 0; v < drawn.variables.size(); ++v) {
    if (drawn.variables[v].cyclic) {
      RandomClass less = drawn;
      less.variables[v].cyclic = false;
      out.push_back(std::move(less));
    }
  }
  return out;
}

auto AssignmentBits(const RandomClass& drawn) -> int {
  int bits = 0;
  for (const RandomVariable& variable : drawn.variables) {
    bits += variable.width;
  }
  if (drawn.array) {
    bits += kSizeBits + (kMostElements * drawn.array->width);
  }
  return bits;
}

auto ValueIn(const RandomClass& drawn, std::uint32_t assignment, std::size_t v)
    -> int {
  int from = 0;
  for (std::size_t before = 0; before < v; ++before) {
    from += drawn.variables[before].width;
  }
  const RandomVariable& of = drawn.variables[v];
  const int held = static_cast<int>(assignment >> static_cast<unsigned>(from)) &
                   ((1 << of.width) - 1);
  const bool negative = of.is_signed && (held >> (of.width - 1)) != 0;
  return negative ? held - (1 << of.width) : held;
}

auto KindsOf(const RandomClass& drawn) -> std::string {
  std::vector<std::string> kinds;
  for (const Constraint& constraint : drawn.constraints) {
    kinds.push_back(KindOf(constraint));
  }
  std::ranges::sort(kinds);
  if (std::ranges::any_of(drawn.variables, &RandomVariable::cyclic)) {
    kinds.emplace_back("randc");
  }
  if (drawn.array) {
    kinds.emplace_back("an array");
  }
  std::string text;
  for (const std::string& kind : kinds) {
    text += text.empty() ? kind : std::format(", {}", kind);
  }
  return text;
}

auto TextOf(const RandomClass& drawn, std::string_view name) -> std::string {
  return std::format("  class {};\n{}  endclass\n", name, MembersText(drawn));
}

auto CheckedTextOf(const RandomClass& drawn, std::string_view name)
    -> std::string {
  // The first variable is the lowest bits of an assignment.
  std::string joined;
  int bits = 0;
  for (std::size_t v = 0; v < drawn.variables.size(); ++v) {
    joined = NameOf(v) + (joined.empty() ? "" : ", ") + joined;
    bits += drawn.variables[v].width;
  }
  std::string put_array;
  std::string now_array;
  if (drawn.array) {
    const int width = drawn.array->width;
    const int elements_from = bits + kSizeBits;
    // The size's bits can say one more than the array may hold. No assignment
    // sets that size, so it is read back only where a call drew past the bound.
    put_array = std::format(
        "      q = new[from[{} +: {}] % {}];\n"
        "      foreach (q[i]) q[i] = from[{} + i * {} +: {}];\n",
        bits, kSizeBits, kMostElements + 1, elements_from, width, width);
    now_array = std::format(
        "      now[{} +: {}] = {}'(q.size() > {} ? {} : q.size());\n"
        "      foreach (q[i]) now[{} + i * {} +: {}] = q[i];\n",
        bits, kSizeBits, kSizeBits, kMostElements, kMostElements + 1,
        elements_from, width, width);
  }
  std::string text = std::format(
      "  class {} extends Drawn;\n{}"
      "    function void put(bit [15:0] from);\n"
      "      {{{}}} = from[{}:0];\n{}"
      "    endfunction\n"
      "    function bit [15:0] now();\n"
      "      now = 16'({{{}}});\n{}"
      "    endfunction\n"
      "    function bit [15:0] holds();\n"
      "      holds = '1;\n",
      name, MembersText(drawn), joined, bits - 1, put_array, joined, now_array);
  for (const Condition* condition : ConditionsOf(drawn)) {
    text += std::format(
        "      {}if (!{}) holds[{}] = 0;\n", condition->loop,
        condition->expression, condition->index);
  }
  return text + "    endfunction\n  endclass\n";
}

auto DeclarationsOfDrawnClasses() -> std::string_view {
  return "  class Drawn;\n"
         "    virtual function void put(bit [15:0] from); endfunction\n"
         "    virtual function bit [15:0] now(); return 0; endfunction\n"
         "    virtual function bit [15:0] holds(); return 0; endfunction\n"
         "  endclass\n"
         "  function automatic int twice(int x);\n"
         "    return x * 2;\n"
         "  endfunction\n"
         "  function automatic bit [2:0] mixed(bit [2:0] x);\n"
         "    return x ^ (x >> 1);\n"
         "  endfunction\n";
}

}  // namespace lyra::test
