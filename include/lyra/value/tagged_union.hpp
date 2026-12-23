#pragma once

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <new>
#include <span>
#include <string_view>
#include <type_traits>
#include <utility>

#include "lyra/value/element_policy.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/layout.hpp"
#include "lyra/value/pack_element.hpp"

namespace lyra::value {

namespace detail {

// The storage every member of a tagged union lies at the start of, as large as
// the largest and aligned as the strictest (LRM 7.3.2). A member is reached
// where it lies by retyping that start, as C reaches one.
template <typename... Ts>
class UnionStorage {
  using Positions = PackPositions<Ts...>;

 public:
  template <std::size_t I>
  using Member = PackElement<I, Positions>;

  template <std::size_t I>
  [[nodiscard]] auto At() -> Member<I>& {
    return *std::launder(std::bit_cast<Member<I>*>(bytes_.data()));
  }
  template <std::size_t I>
  [[nodiscard]] auto At() const -> const Member<I>& {
    return *std::launder(std::bit_cast<const Member<I>*>(bytes_.data()));
  }

  // Member `I` made of what `make` answers, over storage holding no member. A
  // value `make` answers is made where the member lies ([dcl.init.general]).
  template <std::size_t I, typename Make>
  void Build(Make&& make) {
    ::new (static_cast<void*>(bytes_.data()))
        Member<I>(std::forward<Make>(make)());
  }

 private:
  alignas(Ts...) std::array<std::byte, std::max({sizeof(Ts)...})> bytes_{};
};

}  // namespace detail

// Which member a tagged union is built holding, by its declaration-order
// position, as `std::in_place_index` names a variant's alternative; it carries
// the position as its value, which the union takes for its tag.
template <std::size_t I>
using MemberIndex = std::integral_constant<std::size_t, I>;
template <std::size_t I>
inline constexpr MemberIndex<I> kMemberIndex{};

// What reading and writing a member the tag does not name raise (LRM 11.9).
inline constexpr std::string_view kInconsistentMemberRead =
    "read of a tagged union member inconsistent with the current tag";
inline constexpr std::string_view kInconsistentMemberWrite =
    "write to a tagged union member inconsistent with the current tag";

// A tagged union (LRM 7.3.2, 11.9): its members overlaid, each at the start of
// one storage, and after them the tag, the declaration-order position of the
// member it holds. A member is reached where it lies only once the code
// reaching it has checked the tag, so nothing here checks it. The tag is the
// one thing that knows which member is there, so it is what copying, moving and
// ending a union whose member may own something follow, as a sum type's own
// operations follow its discriminant; one whose members own nothing is its
// bytes, copied and ended as bytes are, as a C++ union of such members is. A
// union built holding a member has every byte the member does not take zero,
// and a copy carries every byte over. What the union answers as a whole value
// is its declaration's own methods, on the type the unit declares over this
// one.
template <typename... Ts>
class TaggedUnion {
  using Storage = detail::UnionStorage<Ts...>;
  // The smallest unsigned integer that counts the members.
  using Tag = std::conditional_t<
      TagBytesFor(sizeof...(Ts)) == 1, std::uint8_t,
      std::conditional_t<
          TagBytesFor(sizeof...(Ts)) == 2, std::uint16_t, std::uint32_t>>;
  // Whether no member owns anything, so the union is its bytes. One entry per
  // member, so a union of any member count states it without one expression
  // nesting over all of them.
  static constexpr std::array<bool, sizeof...(Ts)> kMembersOwningNothing{
      std::is_trivially_copyable_v<Ts>...};
  static constexpr bool kOwnsNothing =
      std::ranges::all_of(kMembersOwningNothing, std::identity{});

 public:
  template <std::size_t I>
  using Member = typename Storage::template Member<I>;

  // LRM 11.9 leaves an uninitialized tagged union undefined, tag included; it
  // holds its first member at that member's default.
  TaggedUnion()
      : TaggedUnion(kMemberIndex<0>, []() -> const Member<0>& {
          return DefaultOf<Member<0>>();
        }) {
  }

  // The union holding member `member` as what `make` answers, as
  // `std::expected::transform` makes the value it holds of what its function
  // answers: a member too large for a frame is made in the union and never
  // passed to it.
  template <std::size_t I, typename Make>
  TaggedUnion(MemberIndex<I> member, Make&& make)
      : tag_(static_cast<Tag>(member())) {
    storage_.template Build<I>(std::forward<Make>(make));
  }

  TaggedUnion(const TaggedUnion&)
    requires kOwnsNothing
  = default;
  TaggedUnion(TaggedUnion&&) noexcept
    requires kOwnsNothing
  = default;
  auto operator=(const TaggedUnion&) -> TaggedUnion&
    requires kOwnsNothing
  = default;
  auto operator=(TaggedUnion&&) noexcept -> TaggedUnion&
    requires kOwnsNothing
  = default;
  ~TaggedUnion()
    requires kOwnsNothing
  = default;

  TaggedUnion(const TaggedUnion& other)
    requires(!kOwnsNothing)
      : storage_(other.storage_), tag_(other.tag_) {
    WithTag([&]<std::size_t I>() {
      storage_.template Build<I>([&]() -> const Member<I>& {
        return other.storage_.template At<I>();
      });
    });
  }
  TaggedUnion(TaggedUnion&& other) noexcept
    requires(!kOwnsNothing)
      : storage_(other.storage_), tag_(other.tag_) {
    WithTag([&]<std::size_t I>() {
      storage_.template Build<I>([&]() -> Member<I>&& {
        return std::move(other.storage_.template At<I>());
      });
    });
  }
  auto operator=(const TaggedUnion& other) -> TaggedUnion&
    requires(!kOwnsNothing)
  {
    if (this != &other) {
      End();
      std::construct_at(this, other);
    }
    return *this;
  }
  auto operator=(TaggedUnion&& other) noexcept -> TaggedUnion&
    requires(!kOwnsNothing)
  {
    if (this != &other) {
      End();
      std::construct_at(this, std::move(other));
    }
    return *this;
  }
  ~TaggedUnion()
    requires(!kOwnsNothing)
  {
    End();
  }

  // The position of the member the tag names, which a check before an access
  // and a pattern compare with the member they name (LRM 11.9, 12.6).
  [[nodiscard]] auto Discriminant() const -> std::int64_t {
    return tag_;
  }

  template <std::size_t I>
  [[nodiscard]] auto Component() & -> Member<I>& {
    return storage_.template At<I>();
  }
  template <std::size_t I>
  [[nodiscard]] auto Component() const& -> const Member<I>& {
    return storage_.template At<I>();
  }

 private:
  void End() {
    WithTag(
        [&]<std::size_t I>() { std::destroy_at(&storage_.template At<I>()); });
  }

  // `f` called with the member the tag names, through a table indexed by the
  // tag, so nothing here is an expression over every member at once, and
  // nothing where the tag names no member, which no value built of the type
  // holds.
  template <typename F>
  void WithTag(F f) const {
    using Entry = void (*)(F&);
    static constexpr auto kEntries =
        []<std::size_t... I>(std::index_sequence<I...>) {
          return std::array<Entry, sizeof...(I)>{
              +[](F& g) { g.template operator()<I>(); }...};
        }(std::index_sequence_for<Ts...>{});
    const std::span<const Entry> entries(kEntries);
    if (tag_ < entries.size()) {
      entries[tag_](f);
    }
  }

  Storage storage_;
  Tag tag_;
};

static_assert(std::is_trivially_copyable_v<TaggedUnion<Int, LogicVector<8>>>);

}  // namespace lyra::value
