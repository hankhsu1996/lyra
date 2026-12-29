#pragma once

#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <unordered_map>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/takeover.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/value/concepts.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

// What the variable a member's `own` value lies in answers of itself, which
// the type of its cell decides: it takes, as a whole write, the value of its
// own type lying at `bytes`, whoever waits on it told what moved (LRM 4.3), it
// says what type that is, and it makes the value the member is kept in with
// others.
struct OwnValueAccess {
  void (*take)(const ErasedReference& own, const void* bytes);
  auto (*type)(const ErasedReference& own) -> const value::ValueType&;
  auto (*make_shared_value)(const ErasedReference& own) -> SharedValue;
};

// The members of scopes that references were bound into (LRM 23.3.3), which are
// what every name of a variable or a net a continuous drive gives is read
// through.
//
// A variable one continuous assignment drives -- an input port declared as a
// variable, whose connection is that assignment, or a variable its unit's text
// assigns the whole of another object (LRM 10.3.2, 23.3.3) -- is such a member,
// and holds a value of its own: the variable its declaration makes, which the
// member names from its construction on and which an assignment computing its
// value writes. An assignment that gives it the whole of another object of its
// type, unchanged, is carried by the run, which decides from what acts on each
// name which storage the member names.
//
// Binding records what was bound from a member in turn -- a port handed on to a
// child's port, or a `ref` port connected to it -- since each is another name
// of what the member names: all of them, and every wait enrolled through any of
// them, go where the member does.
class BoundMembers {
 public:
  BoundMembers();
  BoundMembers(const BoundMembers&) = delete;
  auto operator=(const BoundMembers&) -> BoundMembers& = delete;
  BoundMembers(BoundMembers&&) = delete;
  auto operator=(BoundMembers&&) -> BoundMembers& = delete;
  ~BoundMembers();

  // Binds `member` to what `bound` names, and with it whatever was bound from
  // `member` before `member` itself was. Where `bound` is a member not bound
  // yet, `member` takes what it names once it is. Where `bound` follows
  // `member`, it names what `member` does already, and nothing changes.
  void Bind(ErasedReference& member, const ErasedReference& bound);

  // Binds `alias` to what `bound` names, as another name of it rather than a
  // member of its own (LRM 23.3.3.2): where `bound` names a member, the alias
  // goes on naming whatever that member names, and a takeover through it acts
  // on that member.
  void Alias(ErasedReference& alias, const ErasedReference& bound);

  // The member `member` is another name of: the one it was bound from, however
  // many bindings away, or itself.
  [[nodiscard]] auto NameOf(const ErasedReference& member) const
      -> const ErasedReference&;

  // Has `members`, all of which name what `left` does, every member bound from
  // one, and every wait enrolled through any of them name what `names` does.
  void MoveTo(
      std::vector<ErasedReference*> members, const ErasedReference& left,
      const ErasedReference& names) const;

  // Binds `member` to `own`, the variable its declaration makes, as the value
  // the member holds of its own.
  void Own(ErasedReference& member, const ErasedReference& own);

  // The value `member` holds of its own.
  [[nodiscard]] auto OwnOf(const ErasedReference& member) const
      -> const ErasedReference&;

  // Keeps, while the design resolves, a connection that gives `member` the
  // whole of `source`, an object of the member's own type, unchanged and with
  // no delay (LRM 23.3.3, 10.3), for the run to carry; `access` is how the run
  // reaches the member's own value.
  void DriveFrom(
      ErasedReference& member, CarriedObject source,
      const OwnValueAccess& access);

 private:
  // A member as the drives the run carries reach it. A second driver of a
  // variable is refused (LRM 10.3.2), so the one that gives it alone writes it.
  class ConnectedPart final : public ConnectedObject {
   public:
    ConnectedPart(const ErasedReference& own, const OwnValueAccess& access)
        : own_(&own), access_(&access) {
    }

    auto WrittenByOneDesignDriver() -> bool override;
    auto OverridesWrites() -> bool override;
    auto Own() -> const ErasedReference& override;
    auto Type() -> const value::ValueType& override;
    auto MakeSharedValue() -> SharedValue override;

   private:
    const ErasedReference* own_;
    const OwnValueAccess* access_;
  };

  struct Member {
    // The members and the `ref` ports bound from this one.
    std::vector<ErasedReference*> bound_from_it;
    // The member this one is bound from, where it is.
    const ErasedReference* bound_under = nullptr;
    // The value the member holds of its own, where its declaration makes one.
    std::optional<ErasedReference> own;
    // The member as the drives the run carries reach it; none where none of
    // them gives it.
    std::unique_ptr<ConnectedPart> connected_part;
  };

  // `members` and every member bound from one, and from those in turn.
  [[nodiscard]] auto Following(std::vector<ErasedReference*> members) const
      -> std::vector<ErasedReference*>;

  // The member a binding to `bound` is recorded under: the one it names, or
  // `bound` itself where its own binding has not run yet. None where it names
  // storage no member stands for.
  [[nodiscard]] static auto RecordedUnder(const ErasedReference& bound)
      -> const ErasedReference*;

  // Makes every alias among `followers` not yet named a name of `member`.
  static void NameAliases(
      std::span<ErasedReference* const> followers, ErasedReference& member);

  // Makes each of `followers` name what `names` does, and enrols there every
  // wait enrolled on `from` through one of them. The waits on `from` are walked
  // once however many follow.
  static void Move(
      std::vector<ErasedReference*> followers, Observable* from,
      const ErasedReference& names);

  std::unordered_map<const ErasedReference*, Member> members_;
};

// What generated code calls to bind a `ref` port, on the engine it runs under.
template <value::LyraValue T>
void BindAlias(VariableRef<T>& alias, const VariableRef<T>& bound) {
  current_runtime().Bound().Alias(alias.AsMember(), bound.Erased());
}

// What generated code calls to bind a reference an object holds, which names
// what it is bound to for as long as the object lasts and is recorded nowhere.
template <value::LyraValue T>
void BindReference(VariableRef<T>& member, const VariableRef<T>& bound) {
  member = bound;
}

// Whether a procedural continuous assignment through `reference` acts on a
// member rather than on the variable it names. A member stands for a variable
// a continuous assignment drives, an object of its own (LRM 10.3.2, 23.3.3), so
// a takeover through it, or through a `ref` port connected to it, is of the
// value it holds of its own and leaves what gives it a value alone. Which of
// the two a reference is follows from how each instance is connected, so it is
// answered here, per reference.
[[nodiscard]] inline auto NamesAMember(const ErasedReference& reference)
    -> bool {
  return reference.member != nullptr;
}

// What generated code calls to bind a member to the value it holds of its own,
// on the engine it runs under.
template <value::LyraValue T>
void BindOwnValue(VariableRef<T>& member, const VariableRef<T>& own) {
  current_runtime().Bound().Own(member.AsMember(), own.Erased());
}

// What a write from foreign code through a member calls first, on the engine
// it runs under.
template <value::LyraValue T>
void Unshare(const VariableRef<T>& reference) {
  current_runtime().Carried().Unshare(reference.Erased());
}

// What generated code binds in place of a member, where a reference to what it
// names is bound for longer than the statement binding it, on the engine it
// runs under: the member pinned.
template <value::LyraValue T>
auto Pin(const VariableRef<T>& reference) -> VariableRef<T> {
  return VariableRef<T>(current_runtime().Carried().Pin(reference.Erased()));
}

// How the run reaches a variable holding a value of type `T`, where a reference
// to the whole of the variable names it: as the cell's own write, which an
// assignment to the variable makes.
template <value::LyraValue T>
inline constexpr OwnValueAccess kOwnValue{
    .take =
        [](const ErasedReference& own, const void* bytes) {
          WholeVariable<typename VariableOf<T>::Type>(own).SetBytes(bytes);
        },
    .type = [](const ErasedReference& own) -> const value::ValueType& {
      return WholeVariable<typename VariableOf<T>::Type>(own).Type();
    },
    .make_shared_value = [](const ErasedReference& own) -> SharedValue {
      return SharedValue::Like(
          WholeVariable<typename VariableOf<T>::Type>(own).HeldStorage());
    }};

// The member a procedural continuous assignment at `level` on `reference`,
// which names one, acts on: the one it is, or is a copy of. Only a force
// reaches a variable a continuous assignment drives (LRM 10.3.2), so anything
// else arrives here only by a lowering defect.
[[nodiscard]] auto ForcedMember(
    const ErasedReference& reference, std::int64_t level) -> ErasedReference&;

// The variable of class `C` a procedural continuous assignment at `level`
// through `reference` is of (LRM 10.6): the one the reference names, or, where
// it stands for a member, the one holding the member's own value.
template <class C>
[[nodiscard]] auto VariableTakenOver(
    const ErasedReference& reference, std::int64_t level) -> C& {
  if (!NamesAMember(reference)) {
    return WholeVariable<C>(reference);
  }
  return WholeVariable<C>(
      current_runtime().Bound().OwnOf(ForcedMember(reference, level)));
}

// Starts a procedural continuous assignment at `level` through `reference`,
// over the variable above, which the name it is of is kept in from here on.
template <class C>
auto BeginTakeoverThrough(
    const ErasedReference& reference, std::int64_t level, std::int64_t first,
    std::int64_t count, base::SourceLocation at,
    TakePositionsOf<typename C::Owned> take_positions) -> std::int64_t {
  current_runtime().Carried().Unshare(reference);
  return VariableTakenOver<C>(reference, level)
      .BeginTakeover(level, first, count, at, take_positions);
}

template <value::LyraValue T>
auto VariableRef<T>::BeginTakeover(
    std::int64_t level, std::int64_t first, std::int64_t count,
    base::SourceLocation at, TakePositionsOf<T> take_positions) const
    -> std::int64_t {
  return BeginTakeoverThrough<Var<T>>(
      erased_, level, first, count, at, take_positions);
}

template <value::LyraValue T>
auto VariableRef<T>::DriveTakeover(
    std::int64_t level, std::int64_t generation, const T& new_val,
    base::SourceLocation at) const -> bool {
  return VariableTakenOver<Var<T>>(erased_, level)
      .DriveTakeover(level, generation, new_val, at);
}

template <value::LyraValue T>
void VariableRef<T>::EndTakeover(
    std::int64_t level, std::int64_t first, std::int64_t count,
    base::SourceLocation at) const {
  VariableTakenOver<Var<T>>(erased_, level)
      .EndTakeover(level, first, count, at);
}

}  // namespace lyra::runtime
