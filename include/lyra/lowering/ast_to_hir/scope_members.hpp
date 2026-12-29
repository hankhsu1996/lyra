#pragma once

#include <cstddef>
#include <ranges>

#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>

#include "lyra/base/work_counter.hpp"

namespace lyra::lowering::ast_to_hir {

// Every member of a front-end scope this layer reads, whichever unit holds the
// scope: what lowering reads has to follow what the units hold, and a member
// read once for each of its siblings is work growing with the square of the
// scope. Every read of a scope's members goes through `MembersOf`, so that
// shows wherever the read is written.
inline constexpr base::WorkCounter kMembersRead{"members read"};

// The members of a front-end scope as a walk meets them, each counted as read
// as the walk passes it.
class CountedMembers {
 public:
  explicit CountedMembers(const slang::ast::Scope& scope)
      : members_(scope.members()) {
  }

  class Iterator {
   public:
    using difference_type = std::ptrdiff_t;
    using value_type = slang::ast::Symbol;

    Iterator() = default;

    explicit Iterator(slang::ast::Scope::iterator at) : at_(at) {
    }

    auto operator*() const -> const slang::ast::Symbol& {
      return *at_;
    }

    auto operator->() const -> const slang::ast::Symbol* {
      return &*at_;
    }

    auto operator++() -> Iterator& {
      kMembersRead.Add(1);
      ++at_;
      return *this;
    }

    auto operator++(int) -> Iterator {
      Iterator before = *this;
      ++*this;
      return before;
    }

    auto operator==(const Iterator& other) const -> bool {
      return at_ == other.at_;
    }

   private:
    slang::ast::Scope::iterator at_;
  };

  [[nodiscard]] auto begin() const -> Iterator {
    return Iterator{members_.begin()};
  }

  [[nodiscard]] auto end() const -> Iterator {
    return Iterator{members_.end()};
  }

 private:
  std::ranges::subrange<slang::ast::Scope::iterator> members_;
};

[[nodiscard]] inline auto MembersOf(const slang::ast::Scope& scope)
    -> CountedMembers {
  return CountedMembers(scope);
}

// The members of `scope` that are a `T`. Every member is read to find them,
// and is counted as read.
template <typename T>
[[nodiscard]] auto MembersOfType(const slang::ast::Scope& scope) {
  return MembersOf(scope) |
         std::views::filter([](const slang::ast::Symbol& member) {
           return T::isKind(member.kind);
         }) |
         std::views::transform(
             [](const slang::ast::Symbol& member) -> const T& {
               return member.as<T>();
             });
}

}  // namespace lyra::lowering::ast_to_hir
