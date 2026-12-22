#include "lyra/hir/assertion_clock.hpp"

#include <cstdint>
#include <set>
#include <utility>
#include <variant>

#include "lyra/base/arena.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/operands.hpp"

namespace lyra::hir {

namespace {

// A walk of the clock flow of a property (LRM 16.13.3): each part under the
// clock flowing into it, which a clocking event written over it begins anew.
class ClockFlow {
 public:
  explicit ClockFlow(const PropertyTrees& trees) : trees_(trees) {
  }

  // A sequence reads at each Boolean of it and counts at each delay, but for a
  // delay that only goes on from one part to the next: `##0` and, after a
  // head, `##1`.
  void Sequence(SequenceExprId id, AssertionClockId in_force) {
    const SequenceExpr& node = trees_.sequences->Get(id);
    const diag::FailureContext at(node.span);
    const auto of = [&](SequenceExprId part) { Sequence(part, in_force); };
    const auto reads = [&] { read_.insert(in_force); };
    std::visit(
        Overloaded{
            [&](const SequenceBoolean&) { reads(); },
            [&](const SequenceDelay& s) {
              const std::uint32_t goes_on = s.head.has_value() ? 1 : 0;
              if (s.delay.max.value_or(goes_on + 1) > goes_on) reads();
              if (s.head.has_value()) of(*s.head);
              of(s.tail);
            },
            [&](const SequenceRepetition& s) { of(s.body); },
            [&](const SequenceBooleanRepetition&) { reads(); },
            [&](const SequenceBinary& s) {
              of(s.lhs);
              of(s.rhs);
            },
            [&](const SequenceThroughout& s) {
              reads();
              of(s.sequence);
            },
            [&](const SequenceFirstMatch& s) { of(s.sequence); },
            [&](const SequenceMatchItems& s) { of(s.sequence); },
            [&](const SequenceInstance& s) {
              of(trees_.sequence_instantiations->Get(s.instantiation).body);
            },
            [&](const SequenceClocking& s) {
              names_clock_ = true;
              Sequence(s.operand, s.clock);
            }},
        node.data);
  }

  void Property(PropertyExprId id, AssertionClockId in_force) {
    const PropertyExpr& node = trees_.properties->Get(id);
    const diag::FailureContext at(node.span);
    const auto of = [&](PropertyExprId part) { Property(part, in_force); };
    const auto of_sequence = [&](SequenceExprId part) {
      Sequence(part, in_force);
    };
    const auto reads = [&] { read_.insert(in_force); };
    std::visit(
        Overloaded{
            [&](const PropertySequence& p) { of_sequence(p.sequence); },
            [&](const PropertyImplication& p) {
              of_sequence(p.antecedent);
              of(p.consequent);
            },
            [&](const PropertyFollowedBy& p) {
              of_sequence(p.antecedent);
              of(p.consequent);
            },
            [&](const PropertyNot& p) { of(p.operand); },
            [&](const PropertyBinary& p) {
              of(p.lhs);
              of(p.rhs);
            },
            [&](const PropertyConditional& p) {
              reads();
              of(p.then_property);
              if (p.else_property.has_value()) of(*p.else_property);
            },
            [&](const PropertyCase& p) {
              reads();
              for (const PropertyCaseItem& item : p.items) of(item.property);
              if (p.default_property.has_value()) of(*p.default_property);
            },
            [&](const PropertyNextTime& p) {
              reads();
              of(p.operand);
            },
            [&](const PropertyRange& p) {
              reads();
              of(p.operand);
            },
            [&](const PropertyUntil& p) {
              reads();
              of(p.lhs);
              of(p.rhs);
            },
            [&](const PropertyAbort& p) {
              if (p.synchronous) reads();
              of(p.operand);
            },
            // A recursive property enters itself again (LRM 16.12.17), which
            // reads nothing more under a clock it has been entered under.
            [&](const PropertyInstance& p) {
              if (entered_.emplace(p.instantiation, in_force).second) {
                of(trees_.property_instantiations->Get(p.instantiation).body);
              }
            },
            [&](const PropertyClocking& p) {
              names_clock_ = true;
              Property(p.operand, p.clock);
            }},
        node.data);
  }

  // The clocks the parts walked read or count at.
  [[nodiscard]] auto Read() const -> const std::set<AssertionClockId>& {
    return read_;
  }
  // Whether a clocking event is written in one of them.
  [[nodiscard]] auto NamesClock() const -> bool {
    return names_clock_;
  }

 private:
  PropertyTrees trees_;
  std::set<AssertionClockId> read_;
  bool names_clock_ = false;
  std::set<std::pair<PropertyInstantiationId, AssertionClockId>> entered_;
};

}  // namespace

auto LeadingClock(
    const PropertyTrees& trees, SequenceExprId id, AssertionClockId in_force)
    -> AssertionClockId {
  const SequenceExpr& node = trees.sequences->Get(id);
  const diag::FailureContext at(node.span);
  const auto of = [&](SequenceExprId first) {
    return LeadingClock(trees, first, in_force);
  };
  return std::visit(
      Overloaded{
          [&](const SequenceBoolean&) { return in_force; },
          // With no head the delay itself is what the sequence begins with,
          // and `##0 s` is `s` (Annex F.3.4.2.2).
          [&](const SequenceDelay& s) {
            if (s.head.has_value()) return of(*s.head);
            return s.delay.max == 0 ? of(s.tail) : in_force;
          },
          [&](const SequenceRepetition& s) { return of(s.body); },
          [&](const SequenceBooleanRepetition&) { return in_force; },
          [&](const SequenceBinary& s) { return of(s.lhs); },
          [&](const SequenceThroughout& s) { return of(s.sequence); },
          [&](const SequenceFirstMatch& s) { return of(s.sequence); },
          [&](const SequenceMatchItems& s) { return of(s.sequence); },
          [&](const SequenceInstance& s) {
            return of(trees.sequence_instantiations->Get(s.instantiation).body);
          },
          [&](const SequenceClocking& s) {
            return LeadingClock(trees, s.operand, s.clock);
          }},
      node.data);
}

auto LeadingClocks(
    const PropertyTrees& trees, PropertyExprId id, AssertionClockId in_force)
    -> std::set<AssertionClockId> {
  using Clocks = std::set<AssertionClockId>;
  const PropertyExpr& node = trees.properties->Get(id);
  const diag::FailureContext at(node.span);
  const auto of = [&](PropertyExprId operand) {
    return LeadingClocks(trees, operand, in_force);
  };
  const auto of_sequence = [&](SequenceExprId sequence) {
    return Clocks{LeadingClock(trees, sequence, in_force)};
  };
  return std::visit(
      Overloaded{
          [&](const PropertySequence& p) { return of_sequence(p.sequence); },
          [&](const PropertyImplication& p) {
            return of_sequence(p.antecedent);
          },
          [&](const PropertyFollowedBy& p) {
            return of_sequence(p.antecedent);
          },
          [&](const PropertyNot& p) { return of(p.operand); },
          [&](const PropertyBinary& p) {
            Clocks clocks = of(p.lhs);
            clocks.merge(of(p.rhs));
            return clocks;
          },
          [&](const PropertyConditional&) { return Clocks{in_force}; },
          [&](const PropertyCase&) { return Clocks{in_force}; },
          [&](const PropertyNextTime&) { return Clocks{in_force}; },
          [&](const PropertyRange&) { return Clocks{in_force}; },
          [&](const PropertyUntil&) { return Clocks{in_force}; },
          [&](const PropertyAbort& p) {
            return p.synchronous ? Clocks{in_force} : of(p.operand);
          },
          [&](const PropertyInstance& p) {
            return of(trees.property_instantiations->Get(p.instantiation).body);
          },
          [&](const PropertyClocking& p) {
            return LeadingClocks(trees, p.operand, p.clock);
          }},
      node.data);
}

auto ClocksRead(
    const PropertyTrees& trees, SequenceExprId id, AssertionClockId in_force)
    -> std::set<AssertionClockId> {
  ClockFlow flow(trees);
  flow.Sequence(id, in_force);
  return flow.Read();
}

auto ClocksRead(
    const PropertyTrees& trees, PropertyExprId id, AssertionClockId in_force)
    -> std::set<AssertionClockId> {
  ClockFlow flow(trees);
  flow.Property(id, in_force);
  return flow.Read();
}

auto NamesClock(const PropertyTrees& trees, SequenceExprId id) -> bool {
  ClockFlow flow(trees);
  flow.Sequence(id, AssertionClockId{0});
  return flow.NamesClock();
}

auto NamesClock(const PropertyTrees& trees, PropertyExprId id) -> bool {
  ClockFlow flow(trees);
  flow.Property(id, AssertionClockId{0});
  return flow.NamesClock();
}

}  // namespace lyra::hir
