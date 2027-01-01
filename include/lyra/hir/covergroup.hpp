#pragma once

#include <cstddef>
#include <cstdint>
#include <format>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/fields.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/hir/keyed_registry.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// What a bin construct counts toward (LRM 19.5, 19.5.5, 19.5.6).
enum class BinKind : std::uint8_t {
  kBins,
  kIgnoreBins,
  kIllegalBins,
};

// How many bins one construct makes (LRM 19.5.1): one, one per value (`b[]`),
// or the number its brackets give (`b[N]`).
struct OneBin {
  auto operator==(const OneBin&) const -> bool = default;
};

struct BinPerValue {
  auto operator==(const BinPerValue&) const -> bool = default;
};

struct FixedBins {
  ExprId count;

  auto operator==(const FixedBins&) const -> bool = default;
};

using BinArray = std::variant<OneBin, BinPerValue, FixedBins>;

// A `with` filter (LRM 19.5.1.1): each value the bins would hold is kept where
// `keeps` holds of it, the value being `item`.
struct BinFilter {
  ProceduralVarId item;
  ExprId keeps;

  auto operator==(const BinFilter&) const -> bool = default;
};

// Bins of values (LRM 19.5.1): from a range list, each element a value or a
// value range, or from an array or queue the set expression evaluates to (LRM
// 19.5.1.2), each value compared under the mask a wildcard bin gives (LRM
// 19.5.4).
struct ValueBins {
  BinArray array;
  bool wildcard = false;
  std::vector<ExprId> elements;
  std::optional<ExprId> set;
  std::optional<BinFilter> filter;

  auto operator==(const ValueBins&) const -> bool = default;
};

// How a transition step repeats (LRM 19.5.2).
enum class StepRepetition : std::uint8_t {
  kOnce,
  kConsecutive,
  kGoTo,
  kNonconsecutive,
};

struct TransitionStep {
  std::vector<ExprId> values;
  StepRepetition repetition = StepRepetition::kOnce;
  // Absent where the source wrote no count, and `most` absent where it wrote
  // one count, which is then the most as well (LRM 19.5.2).
  std::optional<ExprId> least;
  std::optional<ExprId> most;

  auto operator==(const TransitionStep&) const -> bool = default;
};

// Bins of value sequences (LRM 19.5.2): one bin for every sequence the list
// names, or with `per_sequence` (`b[]`) one for each sequence of values.
struct TransitionBins {
  bool per_sequence = false;
  bool wildcard = false;
  std::vector<std::vector<TransitionStep>> sequences;

  auto operator==(const TransitionBins&) const -> bool = default;
};

// The bin of every value no other bin of the coverpoint holds (LRM 19.5), one
// per value where the source wrote `default[]`.
struct DefaultBins {
  bool per_value = false;

  auto operator==(const DefaultBins&) const -> bool = default;
};

// The bin of every sequence no transition bin completes (LRM 19.5.2).
struct DefaultSequenceBins {
  auto operator==(const DefaultSequenceBins&) const -> bool = default;
};

using BinForm =
    std::variant<ValueBins, TransitionBins, DefaultBins, DefaultSequenceBins>;

// One bin construct of a coverpoint, in the order the source declares them,
// named for its report and the database.
struct BinConstruct {
  std::string name;
  BinKind kind = BinKind::kBins;
  std::optional<ExprId> iff;
  BinForm form;

  auto operator==(const BinConstruct&) const -> bool = default;
};

// `option.<member> = value` or `type_option.<member> = value` written in a
// covergroup, a coverpoint or a cross (LRM 19.7): the member at `member` of the
// library's structure for that one's options.
struct OptionSetting {
  bool type_option = false;
  base::ComponentIndex member;
  ExprId value;

  auto operator==(const OptionSetting&) const -> bool = default;
};

// A coverpoint (LRM 19.5): the expression sampled, absent where the covergroup
// is never sampled, its guard, its options, its bins, and the coverpoint of a
// covergroup it extends that it replaces in the count (LRM 19.4.1). Its name is
// what its report and the database print; one the source gave no label and no
// variable names is named by the compiler, by a name no identifier can spell
// (LRM 19.5). What counts its values is published with the covergroup, at the
// coverpoint's place.
struct Coverpoint {
  std::string name;
  std::optional<ExprId> expression;
  std::optional<ExprId> iff;
  std::vector<OptionSetting> options;
  std::vector<BinConstruct> bins;
  std::optional<CoverpointRef> replaces;

  auto operator==(const Coverpoint&) const -> bool = default;
};

// A cross bin's selection of the cross's tuples (LRM 19.6.1), as a tree whose
// nodes are held by the cross and named by their position there.
struct CrossSelectIdTag {
  static constexpr bool kStableWithinBody = true;
};
using CrossSelectId = base::Id<CrossSelectIdTag>;

// Every tuple of the cross.
struct SelectAll {
  auto operator==(const SelectAll&) const -> bool = default;
};

// `binsof(cp)` or `binsof(cp.bin)`, `intersect` a range list where written: the
// tuples whose component of the coverpoint `point` is a bin of it, or one the
// bin construct `construct` made.
struct SelectBinsOf {
  CoverpointRef point;
  std::optional<BinConstructId> construct;
  std::vector<ExprId> intersect;

  auto operator==(const SelectBinsOf&) const -> bool = default;
};

struct SelectNot {
  CrossSelectId operand;

  auto operator==(const SelectNot&) const -> bool = default;
};

struct SelectAnd {
  CrossSelectId left;
  CrossSelectId right;

  auto operator==(const SelectAnd&) const -> bool = default;
};

struct SelectOr {
  CrossSelectId left;
  CrossSelectId right;

  auto operator==(const SelectOr&) const -> bool = default;
};

// How many of a tuple's value combinations a filter or a set has to hold for
// the tuple to be selected (LRM 19.6.1.2): one where the source wrote no
// `matches`, every one for `matches $`, or the number written.
struct OneMatch {
  auto operator==(const OneMatch&) const -> bool = default;
};

struct EveryMatch {
  auto operator==(const EveryMatch&) const -> bool = default;
};

using MatchesRequired = std::variant<OneMatch, EveryMatch, ExprId>;

// `select with (filter) matches n` (LRM 19.6.1.2): the tuples of `candidates`
// for which enough of the value combinations of their bins satisfy `filter`,
// each coverpoint's value being its variable of `values`, one for each of the
// cross's targets, in their order.
struct SelectWith {
  CrossSelectId candidates;
  std::vector<ProceduralVarId> values;
  ExprId filter;
  MatchesRequired matches;

  auto operator==(const SelectWith&) const -> bool = default;
};

// A set expression of the cross's tuple type (LRM 19.6.1.4).
struct SelectSet {
  ExprId tuples;
  MatchesRequired matches;

  auto operator==(const SelectSet&) const -> bool = default;
};

using CrossSelect = std::variant<
    SelectAll, SelectBinsOf, SelectNot, SelectAnd, SelectOr, SelectWith,
    SelectSet>;

struct CrossBin {
  std::string name;
  BinKind kind = BinKind::kBins;
  CrossSelectId select;
  std::optional<ExprId> iff;

  auto operator==(const CrossBin&) const -> bool = default;
};

// A cross (LRM 19.6) of coverpoints of the same covergroup or of one it
// extends, and the cross of a covergroup it extends that it replaces in the
// count (LRM 19.4.1). Its name is what its report and the database print.
struct Cross {
  std::string name;
  std::vector<CoverpointRef> targets;
  std::optional<ExprId> iff;
  std::vector<OptionSetting> options;
  base::Arena<CrossSelect, CrossSelectId> selects;
  std::vector<CrossBin> bins;
  std::optional<CrossRef> replaces;

  auto operator==(const Cross&) const -> bool = default;
};

// A block whose beginning or end samples a covergroup (LRM 19.3): a named
// block, or the body of a task, function or method, of the instance or class
// declaring the covergroup, named by its scope there.
struct BlockEvent {
  ProceduralScopeId block;
  bool at_begin = false;

  auto operator==(const BlockEvent&) const -> bool = default;
};

// The covergroup is sampled only by calling `sample`.
struct SampledByCall {
  auto operator==(const SampledByCall&) const -> bool = default;
};

// The covergroup is sampled at each occurrence of an event (LRM 19.3), whose
// expressions are the covergroup's.
struct SampledOnEvent {
  EventControl event;

  auto operator==(const SampledOnEvent&) const -> bool = default;
};

// The covergroup is sampled where blocks begin or end (LRM 19.3).
struct SampledAtBlocks {
  std::vector<BlockEvent> events;

  auto operator==(const SampledAtBlocks&) const -> bool = default;
};

// The covergroup is stopped as it is made and stays so for the whole run (LRM
// 19.8). It then holds no expression that only a sample evaluates, which are
// each coverpoint's own and every guard.
struct NeverSampled {
  auto operator==(const NeverSampled&) const -> bool = default;
};

using CoverageSampling =
    std::variant<SampledByCall, SampledOnEvent, SampledAtBlocks, NeverSampled>;

// Whether anything samples the covergroup.
[[nodiscard]] inline auto IsSampled(const CoverageSampling& sampling) -> bool {
  return std::visit(
      Overloaded{
          [](const SampledByCall&) { return true; },
          [](const SampledOnEvent&) { return true; },
          [](const SampledAtBlocks&) { return true; },
          [](const NeverSampled&) { return false; }},
      sampling);
}

// A formal of a covergroup or of its `sample` (LRM 19.3, 19.8.1): a variable of
// the covergroup's body, and how a construction or a sample hands its value.
struct CovergroupFormal {
  ProceduralVarId var;
  ParamDirection direction = ParamDirection::kInput;

  auto operator==(const CovergroupFormal&) const -> bool = default;
};

// A covergroup (LRM 19.3) as the source declares it, in a module, an interface,
// a program, a package, the compilation-unit scope or a class: its formals,
// which its expressions read; the formals of an overriding `sample` (LRM
// 19.8.1); how it is sampled; its options; its coverpoints and crosses. Every
// expression it holds lives in `body`, and every variable those expressions
// read that the source did not declare outside the covergroup -- a formal, a
// formal of `sample`, the object embedding it, a value a `with` filter
// declares -- is a variable of `body`.
//
// A covergroup a class embeds (LRM 19.4) reads the embedding object's members
// through `embedding`, the object it is made by. One extending another (LRM
// 19.4.1) names `base`, takes its formals and items, and lists only the items
// it declares, each naming the one it replaces. What declares the base need not
// be what declares this covergroup (LRM 6.22, 8.25): `base_declarer` is how
// this covergroup's own declarer reaches it, where it tells the base's type
// from others.
struct CovergroupDecl {
  std::vector<CovergroupFormal> formals;
  std::vector<CovergroupFormal> sample_formals;
  std::optional<ProceduralVarId> embedding;
  CoverageSampling sampling;
  std::vector<OptionSetting> options;
  base::Arena<Coverpoint, CoverpointId> coverpoints;
  base::Arena<Cross, CrossId> crosses;
  std::optional<CovergroupId> base;
  std::optional<DeclarerReach> base_declarer;
  ProceduralBody body;
  base::Registry<ProceduralScopeDecl, ProceduralScopeId> procedural_scopes;
  // The name of the scope declaring the covergroup, as far as its text fixes
  // it, which the covergroup's own name follows (LRM 21.2.1.5).
  FixedName declared_in;
  source::SpanId span;

  auto operator==(const CovergroupDecl&) const -> bool = default;
};

// Every covergroup type one compilation unit names: the ones it declares and
// the ones it reaches in other units, each under one identity, as the unit's
// class registry holds its classes. A covergroup this unit declares is
// nameable from the moment the source names it, as a class is (LRM 26.3); one
// of another unit enters under the pair every unit names it by, the first time
// it is named, and a pair naming this unit lands on its own covergroup. What a
// covergroup's bodies do is the code of the scope replicating it, held there.
class CovergroupRegistry {
 public:
  explicit CovergroupRegistry(std::string unit_name)
      : entries_(std::move(unit_name)) {
  }

  // A covergroup this unit declares, at `path`. A covergroup is one declaration
  // of its unit wherever its text was elaborated, as a class is, so a path
  // declared again is the covergroup already there.
  auto DeclareOwn(support::DefPath path) -> CovergroupId {
    return entries_
        .Enter(
            CovergroupKey{
                .unit_name = entries_.UnitName(), .path = std::move(path)})
        .first;
  }

  // The covergroup `key` names, given an identity the first time it enters.
  auto Import(const CovergroupKey& key) -> CovergroupId {
    if (const std::optional<CovergroupId> known = Find(key)) {
      return *known;
    }
    if (DeclaresItself(entries_.UnitName(), key)) {
      throw InternalError(
          std::format(
              "hir::CovergroupRegistry::Import: unit '{}' declares no "
              "covergroup '{}' and a name reached one -- please report this "
              "as a bug",
              key.unit_name, support::DisplayOf(key.path)));
    }
    return entries_.Enter(key).first;
  }

  [[nodiscard]] auto Find(const CovergroupKey& key) const
      -> std::optional<CovergroupId> {
    return entries_.Find(key);
  }

  // What the covergroup is to every unit naming it, computed once by the unit
  // declaring it: every layout of its class, in that unit and in any unit
  // naming it, is read off this one form. For one of another unit it is what
  // that unit published, its types taken into this unit's pool.
  void Publish(CovergroupId id, PublishedCovergroup published) {
    entries_.SetContent(id, std::move(published));
  }

  [[nodiscard]] auto IsPublished(CovergroupId id) const -> bool {
    return entries_.HasContent(id);
  }

  [[nodiscard]] auto Published(CovergroupId id) const
      -> const PublishedCovergroup& {
    return entries_.ContentOf(id);
  }

  [[nodiscard]] auto KeyOf(CovergroupId id) const -> const CovergroupKey& {
    return entries_.KeyOf(id);
  }

  [[nodiscard]] auto PathOf(CovergroupId id) const -> const support::DefPath& {
    return KeyOf(id).path;
  }

  // Whether this unit declares the covergroup.
  [[nodiscard]] auto IsOwn(CovergroupId id) const -> bool {
    return entries_.IsOwn(id);
  }

  [[nodiscard]] auto Ids() const -> base::IdRange<CovergroupId> {
    return entries_.Ids();
  }

  // The covergroups this unit declares, and those of other units it reaches,
  // each in the order it named them.
  [[nodiscard]] auto OwnIds() const -> std::vector<CovergroupId> {
    return entries_.OwnIds();
  }
  [[nodiscard]] auto ImportedIds() const -> std::vector<CovergroupId> {
    return entries_.ImportedIds();
  }

  [[nodiscard]] auto size() const -> std::size_t {
    return entries_.size();
  }

  auto operator==(const CovergroupRegistry&) const -> bool = default;

  // A structural walk reads what equality compares.
  static constexpr std::size_t kFieldCount = 1;

 private:
  friend struct base::FieldAccess;

  KeyedRegistry<CovergroupKey, CovergroupId, PublishedCovergroup> entries_;
};

}  // namespace lyra::hir
