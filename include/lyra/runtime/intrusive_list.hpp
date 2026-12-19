#pragma once

#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <span>

namespace lyra::runtime {

// A link in an intrusive list: the list holds no storage of its own, and an
// object is in one by being linked through this. `Node` derives from it and is
// what the list holds -- a wait's membership on a target, a process's
// membership on a disable target, a schedulable in a queue.
//
// Whoever the node serves owns it, and the list only links it. So the relation
// is recorded once and reached from both ends, and leaving the list is an
// unlink: neither side ever searches the other, and neither can hold a stale
// copy of what the other believes. Ending the owner destroys the node, which
// unlinks itself, so nothing is left able to reach what it named -- LRM 9.7
// process control releases a process while it is parked, which is what makes
// that direction reachable.
template <class Node>
struct IntrusiveListNode {
  IntrusiveListNode* prev = nullptr;
  IntrusiveListNode* next = nullptr;

  IntrusiveListNode() = default;
  IntrusiveListNode(const IntrusiveListNode&) = delete;
  auto operator=(const IntrusiveListNode&) -> IntrusiveListNode& = delete;
  // Non-movable: the list points at this address.
  IntrusiveListNode(IntrusiveListNode&&) = delete;
  auto operator=(IntrusiveListNode&&) -> IntrusiveListNode& = delete;
  ~IntrusiveListNode() {
    Unlink();
  }

  // Whether some list holds it.
  [[nodiscard]] auto Linked() const noexcept -> bool {
    return next != nullptr;
  }

  // Detaches from whichever list holds it. Pointer surgery only -- which is why
  // a node needs no pointer back to its list, and why a list is never consulted
  // to leave it. Of a list whose head is one word, the last node's `next` is
  // the head's address, marked, and the first node's `prev` the last node, so
  // a node at either end finds the head through its neighbour where the head
  // has to change.
  void Unlink() noexcept {
    if (next == nullptr) {
      return;
    }
    if (EndsAList(next)) {
      IntrusiveListNode*& first = HeadMarkedBy(next);
      if (first == this) {
        first = nullptr;
      } else {
        prev->next = next;
        first->prev = prev;
      }
    } else {
      next->prev = prev;
      if (prev->next == this) {
        prev->next = next;
      } else {
        HeadMarkedBy(prev->next) = next;
      }
    }
    prev = nullptr;
    next = nullptr;
  }

  // The mark the last node of a list whose head is `first` holds as its
  // `next`: the head's address with its low bit set, which no node's address
  // has.
  [[nodiscard]] static auto EndOf(IntrusiveListNode*& first) noexcept
      -> IntrusiveListNode* {
    return std::bit_cast<IntrusiveListNode*>(
        std::bit_cast<std::uintptr_t>(&first) | kEndMark);
  }

  [[nodiscard]] static auto EndsAList(const IntrusiveListNode* link) noexcept
      -> bool {
    return (std::bit_cast<std::uintptr_t>(link) & kEndMark) != 0;
  }

 private:
  static constexpr std::uintptr_t kEndMark = 1;

  [[nodiscard]] static auto HeadMarkedBy(IntrusiveListNode* end) noexcept
      -> IntrusiveListNode*& {
    return *std::bit_cast<IntrusiveListNode**>(
        std::bit_cast<std::uintptr_t>(end) & ~kEndMark);
  }
};

// The nodes one list currently holds, all of one kind. The ring closes through
// an embedded sentinel, so an unlink touches no list state -- that is what
// keeps it constant-time and list-agnostic -- and moving a whole list onto
// another is a constant-time relink rather than a walk.
//
// The sentinel is a link and no node, so a node can be a class with nothing a
// sentinel could be built as -- an abstract one included -- and every other
// link the ring holds is a node. The list hands out only those, each reached
// from its link at the fixed offset of its base, as Boost.Intrusive reaches a
// value from its base hook.
template <class Node>
class IntrusiveList {
  using Link = IntrusiveListNode<Node>;

 public:
  IntrusiveList() {
    sentinel_.prev = &sentinel_;
    sentinel_.next = &sentinel_;
  }
  IntrusiveList(const IntrusiveList&) = delete;
  auto operator=(const IntrusiveList&) -> IntrusiveList& = delete;
  // Non-movable: the linked nodes point at this sentinel's address.
  IntrusiveList(IntrusiveList&&) = delete;
  auto operator=(IntrusiveList&&) -> IntrusiveList& = delete;
  // A node's owner can outlive the list, so detach what is still linked rather
  // than leave it pointing into freed storage.
  ~IntrusiveList() {
    Clear();
  }

  [[nodiscard]] auto Empty() const noexcept -> bool {
    return sentinel_.next == &sentinel_;
  }

  // The oldest node, of a list that holds one.
  [[nodiscard]] auto Front() noexcept -> Node& {
    return NodeOf(*sentinel_.next);
  }

  // Pushes nodes onto the back of a list one after another, as
  // `std::back_insert_iterator` does, writing the list itself only once the
  // last is pushed and this ends: the list is whole again only then, so
  // nothing may walk it or unlink one of those nodes meanwhile. Each node
  // pushed is in no list.
  class BackInserter {
   public:
    explicit BackInserter(IntrusiveList& list) noexcept
        : list_(&list), last_(list.sentinel_.prev) {
    }
    BackInserter(const BackInserter&) = delete;
    auto operator=(const BackInserter&) -> BackInserter& = delete;
    BackInserter(BackInserter&&) = delete;
    auto operator=(BackInserter&&) -> BackInserter& = delete;
    ~BackInserter() {
      last_->next = &list_->sentinel_;
      list_->sentinel_.prev = last_;
    }

    void Push(Node& node) noexcept {
      Link& link = node;
      link.prev = last_;
      last_->next = &link;
      last_ = &link;
    }

   private:
    IntrusiveList* list_;
    Link* last_;
  };

  void PushBack(Node& node) noexcept {
    Link& link = node;
    link.prev = sentinel_.prev;
    link.next = &sentinel_;
    sentinel_.prev->next = &link;
    sentinel_.prev = &link;
  }

  // Takes the oldest node off the list, or null when there is none.
  auto PopFront() noexcept -> Node* {
    Link* link = sentinel_.next;
    if (link == &sentinel_) {
      return nullptr;
    }
    sentinel_.next = link->next;
    link->next->prev = &sentinel_;
    link->prev = nullptr;
    link->next = nullptr;
    return &NodeOf(*link);
  }

  // Moves every node of `other` onto the back of this list, in order, leaving
  // `other` empty.
  void Append(IntrusiveList& other) noexcept {
    if (other.Empty()) {
      return;
    }
    Link* first = other.sentinel_.next;
    Link* last = other.sentinel_.prev;
    first->prev = sentinel_.prev;
    last->next = &sentinel_;
    sentinel_.prev->next = first;
    sentinel_.prev = last;
    other.sentinel_.prev = &other.sentinel_;
    other.sentinel_.next = &other.sentinel_;
  }

  void Clear() noexcept {
    while (PopFront() != nullptr) {
    }
  }

  // Visits each node. `fn` may unlink the one it is handed -- the walk has
  // already stepped past it -- but must not unlink any other.
  template <class Fn>
  void ForEach(Fn fn) {
    WalkFrom(sentinel_.next, fn);
  }

  // The same from `from`, a node this list holds, to the last.
  template <class Fn>
  void ForEachFrom(Node& from, Fn fn) {
    WalkFrom(&static_cast<Link&>(from), fn);
  }

  // Visits each node until `fn` answers false of a node, which this answers;
  // `fn` leaves such a node linked, so a walk can go on from it. Null where
  // `fn` answered true of every one.
  template <class Fn>
  auto ForEachWhile(Fn fn) -> Node* {
    Link* link = sentinel_.next;
    while (link != &sentinel_) {
      Link* next = link->next;
      Node& node = NodeOf(*link);
      if (!fn(node)) {
        return &node;
      }
      link = next;
    }
    return nullptr;
  }

 private:
  // The node `link` is, which every link the ring holds but the sentinel is.
  static auto NodeOf(Link& link) noexcept -> Node& {
    return static_cast<Node&>(link);
  }

  template <class Fn>
  void WalkFrom(Link* link, Fn& fn) {
    while (link != &sentinel_) {
      Link* next = link->next;
      fn(NodeOf(*link));
      link = next;
    }
  }

  Link sentinel_;
};

// The nodes one list currently holds, all of one kind, in the order they were
// pushed, where the list's head is one word: for a structure holding a head for
// each place something can be enrolled at, nearly all of them empty, where a
// sentinel would double what each costs -- the role Linux gives `hlist_head`
// beside `list_head`. The first node's `prev` is the last, so the back is
// reached from the front; the last node's `next` marks the head's address, so a
// node leaves in constant time without the list, as from the list beside this.
template <class Node>
class IntrusiveHList {
  using Link = IntrusiveListNode<Node>;

 public:
  IntrusiveHList() = default;
  IntrusiveHList(const IntrusiveHList&) = delete;
  auto operator=(const IntrusiveHList&) -> IntrusiveHList& = delete;
  // Non-movable: the last node points at this head's address.
  IntrusiveHList(IntrusiveHList&&) = delete;
  auto operator=(IntrusiveHList&&) -> IntrusiveHList& = delete;
  // A node's owner can outlive the list, so detach what is still linked rather
  // than leave it pointing into freed storage.
  ~IntrusiveHList() {
    Clear();
  }

  [[nodiscard]] auto Empty() const noexcept -> bool {
    return first_ == nullptr;
  }

  // The oldest node, of a list that holds one.
  [[nodiscard]] auto Front() noexcept -> Node& {
    return NodeOf(*first_);
  }

  void PushBack(Node& node) noexcept {
    Link& link = node;
    link.next = End();
    if (first_ == nullptr) {
      link.prev = &link;
      first_ = &link;
      return;
    }
    Link* const last = first_->prev;
    last->next = &link;
    link.prev = last;
    first_->prev = &link;
  }

  // Takes the oldest node off the list, or null when there is none.
  auto PopFront() noexcept -> Node* {
    Link* const link = first_;
    if (link == nullptr) {
      return nullptr;
    }
    link->Unlink();
    return &NodeOf(*link);
  }

  // Moves every node of `other` onto the back of this list, in order, leaving
  // `other` empty.
  void Append(IntrusiveHList& other) noexcept {
    Link* const first = other.first_;
    if (first == nullptr) {
      return;
    }
    Link* const last = first->prev;
    last->next = End();
    other.first_ = nullptr;
    if (first_ == nullptr) {
      first_ = first;
      return;
    }
    Link* const our_last = first_->prev;
    our_last->next = first;
    first->prev = our_last;
    first_->prev = last;
  }

  void Clear() noexcept {
    while (PopFront() != nullptr) {
    }
  }

  // Visits each node. `fn` may unlink the one it is handed -- the walk has
  // already stepped past it -- but must not unlink any other.
  template <class Fn>
  void ForEach(Fn fn) {
    WalkFrom(Begin(), fn);
  }

  // The same from `from`, a node this list holds, to the last.
  template <class Fn>
  void ForEachFrom(Node& from, Fn fn) {
    WalkFrom(&static_cast<Link&>(from), fn);
  }

  // The same until `fn` answers false of a node, which this answers; `fn`
  // leaves such a node linked, so a walk can go on from it. Null where `fn`
  // answered true of every one.
  template <class Fn>
  auto ForEachWhile(Fn fn) -> Node* {
    const Link* const end = End();
    for (Link* link = Begin(); link != end;) {
      Link* const next = link->next;
      Node& node = NodeOf(*link);
      if (!fn(node)) {
        return &node;
      }
      link = next;
    }
    return nullptr;
  }

  // Visits each node of every list `lists` names, each list holding its nodes
  // in the order `rank` puts them, in that order across all of them, as a
  // merge of sorted runs does; a list named by null is passed over. `fn` may
  // unlink the one it is handed -- every walk has already stepped past it --
  // but must not unlink any other.
  template <std::size_t N, class Rank, class Fn>
  static void ForEachInOrder(
      const std::array<IntrusiveHList*, N>& lists, Rank rank, Fn fn) {
    // Where the walk of each list stands: the next node it visits, none once
    // it has visited the last.
    struct Walk {
      Link* at = nullptr;
      const Link* end = nullptr;
    };
    std::array<Walk, N> walks{};
    std::size_t live = 0;
    for (IntrusiveHList* list : lists) {
      if (list != nullptr && !list->Empty()) {
        walks[live] = Walk{.at = list->first_, .end = list->End()};
        ++live;
      }
    }
    // Only a choice between walks needs a comparison, so once one walk is left
    // it is visited through, as a merge copies the rest of its last run.
    while (live > 1) {
      Walk* first = walks.data();
      for (Walk& each : std::span(walks).subspan(1, live - 1)) {
        if (rank(NodeOf(*each.at)) < rank(NodeOf(*first->at))) {
          first = &each;
        }
      }
      Link* const link = first->at;
      if (link->next == first->end) {
        --live;
        *first = walks[live];
      } else {
        first->at = link->next;
      }
      fn(NodeOf(*link));
    }
    for (const Walk& rest : std::span(walks).first(live)) {
      for (Link* link = rest.at; link != rest.end;) {
        Link* const next = link->next;
        fn(NodeOf(*link));
        link = next;
      }
    }
  }

 private:
  static auto NodeOf(Link& link) noexcept -> Node& {
    return static_cast<Node&>(link);
  }

  // What the last node's `next` holds.
  [[nodiscard]] auto End() noexcept -> Link* {
    return Link::EndOf(first_);
  }

  // Where a walk of every node starts: the first, or the end of an empty list.
  [[nodiscard]] auto Begin() noexcept -> Link* {
    return first_ == nullptr ? End() : first_;
  }

  template <class Fn>
  void WalkFrom(Link* link, Fn& fn) {
    const Link* const end = End();
    while (link != end) {
      Link* const next = link->next;
      fn(NodeOf(*link));
      link = next;
    }
  }

  Link* first_ = nullptr;
};

}  // namespace lyra::runtime
