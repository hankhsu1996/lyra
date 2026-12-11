#include "lyra/mir_transform/reaction_order.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <map>
#include <optional>
#include <queue>
#include <set>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/callable_table.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir_transform {

namespace {

// A member of an object: the class of its lineage that declares it, and the
// slot that class gave it.
using Member = std::pair<mir::ClassId, mir::FieldId>;

// The members of objects of its unit's classes a body reads and writes.
struct Effects {
  std::set<Member> reads;
  std::set<Member> writes;
};

// What a node does to a place it takes as storage, or as the object a call is
// entered on.
struct Access {
  bool reads = false;
  bool writes = false;
};

constexpr Access kNoAccess{};
constexpr Access kReads{.reads = true};
constexpr Access kWrites{.writes = true};
constexpr Access kReadsAndWrites{.reads = true, .writes = true};

// Whether a pointer or a reference of `type` may be written through.
auto WritesThrough(const mir::TypePool& types, mir::TypeId type) -> bool {
  const mir::Type& pointer = types.Get(type);
  if (const auto* borrowed = pointer.As<mir::PointerType>()) {
    return borrowed->mutability == support::Mutability::kMutable;
  }
  if (const auto* reference = pointer.As<mir::ReferenceType>()) {
    return reference->mutability == support::Mutability::kMutable;
  }
  return true;
}

// What a call in `block` does to the object it is entered on: a library entry
// writes it where it is declared to and otherwise reads it, and a body of the
// program may do either.
auto AccessOfCall(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const mir::CallExpr& call) -> Access {
  return std::visit(
      Overloaded{
          [&](const mir::Direct& direct) {
            return std::visit(
                Overloaded{
                    [](const mir::CallableTarget&) { return kReadsAndWrites; },
                    [&](const support::BuiltinFn&) {
                      return mir::WritesItsReceiver(unit, block, call) ? kWrites
                                                                       : kReads;
                    },
                    [](const mir::TypeOperationTarget&) { return kReads; },
                    [](const mir::ExternalBringUpTarget&) {
                      return kReadsAndWrites;
                    }},
                direct.target);
          },
          [](const mir::Indirect&) { return kNoAccess; },
          [](const mir::Construct&) { return kNoAccess; },
          [](const mir::Virtual&) { return kReadsAndWrites; }},
      call.callee);
}

// What `taker` does to the place it takes as storage or as an object: an
// assignment writes its target, a borrow or an address taken lends it for
// reading and, where what it makes may be written through, for writing, and a
// step into a part reaches the place without reading or writing it, which the
// node taking the part then does.
auto AccessOf(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const mir::Expr& taker) -> Access {
  return std::visit(
      Overloaded{
          [](const mir::StringLiteral&) { return kNoAccess; },
          [](const mir::NullLiteral&) { return kNoAccess; },
          [](const mir::MachineBoolLiteral&) { return kNoAccess; },
          [](const mir::MachineIntLiteral&) { return kNoAccess; },
          [](const mir::FloatingLiteral&) { return kNoAccess; },
          [](const mir::ReferenceExpr&) { return kNoAccess; },
          [](const mir::UnaryExpr&) { return kNoAccess; },
          [](const mir::BinaryExpr&) { return kNoAccess; },
          [](const mir::CastExpr&) { return kNoAccess; },
          [](const mir::ConditionalExpr&) { return kNoAccess; },
          [](const mir::BlockExpr&) { return kNoAccess; },
          [](const mir::AssignExpr&) { return kWrites; },
          [&](const mir::CallExpr& call) {
            return AccessOfCall(unit, block, call);
          },
          [](const mir::NewExpr&) { return kNoAccess; },
          [](const mir::DerefExpr&) { return kNoAccess; },
          [&](const mir::AddressOfExpr&) {
            return WritesThrough(unit.types, taker.type) ? kReadsAndWrites
                                                         : kReads;
          },
          [&](const mir::BorrowExpr&) {
            return WritesThrough(unit.types, taker.type) ? kReadsAndWrites
                                                         : kReads;
          },
          [](const mir::MoveExpr&) { return kReads; },
          [](const mir::CopyExpr&) { return kReads; },
          [](const mir::DiscriminantExpr&) { return kReads; },
          [](const mir::FieldAccessExpr&) { return kNoAccess; },
          [](const mir::SliceExpr&) { return kNoAccess; },
          [](const mir::IndexExpr&) { return kNoAccess; },
          [](const mir::ClosureExpr&) { return kNoAccess; },
          [](const mir::CompositeExpr&) { return kNoAccess; },
          [](const mir::TaggedUnionExpr&) { return kNoAccess; },
          [](const mir::AwaitExpr&) { return kNoAccess; },
          [](const mir::WaitExpr&) { return kNoAccess; }},
      taker.data);
}

// Whether what a member of type `held` holds is what a drive of a net of type
// `net` acquires (LRM 10.3, 23.3.3.7).
auto AcquiredByADriveOf(
    const mir::TypePool& types, mir::TypeId net, mir::TypeId held) -> bool {
  const std::optional<support::NetDriving> driving = types.Get(net).Driving();
  const auto* library = types.Get(held).As<mir::LibraryType>();
  if (!driving.has_value() || library == nullptr) {
    return false;
  }
  return std::visit(
      Overloaded{
          [&](const support::DrivenByPositions& drive) {
            return library->decl == drive.driver ||
                   library->decl == drive.three_state_driver;
          },
          [&](const support::DrivenWhole& drive) {
            return library->decl == drive.driver;
          }},
      *driving);
}

// Finds what each body reads and writes of the objects of its unit's classes.
class EffectsFinder {
 public:
  explicit EffectsFinder(const mir::CompilationUnit& unit) : unit_(&unit) {
    for (const mir::ClassId cls : unit.classes.Ids()) {
      const mir::DeclaredCallables& declared = unit.CallablesOf(cls);
      for (const mir::CallableId callable : declared.callables) {
        FindDrives(unit.callables.Get(callable).code);
      }
      if (declared.constructor.has_value()) {
        FindDrives(unit.callables.Get(*declared.constructor).code);
      }
    }
  }

  // What `callable` and every body of this unit it calls read and write. A
  // body reached again while it is still being read adds nothing more there,
  // since what it reaches is added where it was first reached.
  auto Of(mir::CallableId callable) -> const Effects& {
    if (const auto known = found_.find(callable); known != found_.end()) {
      return known->second;
    }
    found_.emplace(callable, Effects{});
    Effects effects;
    const mir::CallableCode& code = unit_->callables.Get(callable).code;
    if (code.body.has_value()) {
      Collect(*code.body, effects);
    }
    Effects& kept = found_.at(callable);
    kept = std::move(effects);
    return kept;
  }

 private:
  // Each member holding a drive of a net member, which the drive is acquired
  // on as the object is put together: a write of what the drive carries is
  // what changes the net, and what a body reads of the net is the net, so the
  // drive stands for the net it drives.
  void FindDrives(const mir::CallableCode& code) {
    if (code.body.has_value()) {
      FindDrives(*code.body);
    }
  }

  void FindDrives(const mir::Block& block) {
    for (const mir::Expr& expr : block.exprs) {
      const auto* kept = std::get_if<mir::AssignExpr>(&expr.data);
      const auto* acquired =
          kept != nullptr
              ? std::get_if<mir::CallExpr>(&block.exprs.Get(kept->value).data)
              : nullptr;
      const std::optional<mir::ExprId> net =
          acquired != nullptr ? mir::CalleeReceiver(acquired->callee)
                              : std::nullopt;
      if (!net.has_value() || !AcquiredByADriveOf(
                                  unit_->types, block.exprs.Get(*net).type,
                                  block.exprs.Get(kept->target).type)) {
        continue;
      }
      const std::optional<Member> drive = FieldReached(block, kept->target);
      const std::optional<Member> driven = FieldReached(block, *net);
      if (drive.has_value() && driven.has_value()) {
        drives_.emplace(*drive, *driven);
      }
    }
    for (const mir::Block& child : block.child_scopes) {
      FindDrives(child);
    }
  }

  // The member a place in `block` lies in, a drive standing for the net it
  // drives.
  [[nodiscard]] auto MemberOf(const mir::Block& block, mir::ExprId place) const
      -> std::optional<Member> {
    const std::optional<Member> member = FieldReached(block, place);
    if (!member.has_value()) {
      return std::nullopt;
    }
    const auto drive = drives_.find(*member);
    return drive != drives_.end() ? drive->second : *member;
  }

  // The field of a class a place in `block` reaches first on an object. A
  // member is told by the class declaring it, so the same field reached on
  // another object of that class is the same member; a place reached through a
  // value a call answers, or through a local, is none.
  [[nodiscard]] static auto FieldReached(
      const mir::Block& block, mir::ExprId place) -> std::optional<Member> {
    std::optional<Member> reached;
    mir::ExprId at = place;
    for (;;) {
      const mir::ExprData& data = block.exprs.Get(at).data;
      if (const auto* field = std::get_if<mir::FieldAccessExpr>(&data)) {
        const auto* of_class =
            std::get_if<mir::ClassFieldTarget>(&field->field);
        reached = of_class != nullptr
                      ? std::optional(Member{of_class->owner, of_class->slot})
                      : std::nullopt;
        at = field->receiver;
      } else if (const auto* bits = std::get_if<mir::SliceExpr>(&data)) {
        at = bits->receiver;
      } else if (const auto* element = std::get_if<mir::IndexExpr>(&data)) {
        at = element->receiver;
      } else if (std::holds_alternative<mir::DerefExpr>(data)) {
        break;
      } else {
        return std::nullopt;
      }
    }
    return reached;
  }

  void Collect(const mir::Block& block, Effects& effects) {
    for (const mir::Expr& expr : block.exprs) {
      mir::ForEachOperand(
          expr.data, [&](mir::ExprId operand, mir::OperandUse use) {
            switch (use) {
              case mir::OperandUse::kValue:
              case mir::OperandUse::kPointer:
                return;
              case mir::OperandUse::kStorage:
              case mir::OperandUse::kRead:
              case mir::OperandUse::kObject:
                break;
            }
            const std::optional<Member> member = MemberOf(block, operand);
            if (!member.has_value()) {
              return;
            }
            const Access access = AccessOf(*unit_, block, expr);
            if (access.reads) {
              effects.reads.insert(*member);
            }
            if (access.writes) {
              effects.writes.insert(*member);
            }
          });
      const auto* call = std::get_if<mir::CallExpr>(&expr.data);
      const auto* direct =
          call != nullptr ? std::get_if<mir::Direct>(&call->callee) : nullptr;
      const auto* callee =
          direct != nullptr ? std::get_if<mir::CallableTarget>(&direct->target)
                            : nullptr;
      if (callee != nullptr) {
        const Effects& called = Of(callee->callable);
        effects.reads.insert(called.reads.begin(), called.reads.end());
        effects.writes.insert(called.writes.begin(), called.writes.end());
      }
    }
    for (const mir::Block& child : block.child_scopes) {
      Collect(child, effects);
    }
  }

  const mir::CompilationUnit* unit_;
  std::map<Member, Member> drives_;
  std::unordered_map<mir::CallableId, Effects> found_;
};

// The strongly connected components of a graph, Tarjan's walk made iterative so
// a long chain of processes needs no deep stack: each node's component, the
// components numbered as they close, which puts every component after each
// one it reaches.
struct Components {
  std::vector<std::size_t> of;
  std::size_t count = 0;
};

auto StronglyConnected(const std::vector<std::vector<std::size_t>>& successors)
    -> Components {
  constexpr std::size_t kUnvisited = std::numeric_limits<std::size_t>::max();
  const std::size_t nodes = successors.size();
  std::vector<std::size_t> index(nodes, kUnvisited);
  std::vector<std::size_t> low(nodes, 0);
  std::vector<bool> on_stack(nodes, false);
  std::vector<std::size_t> stack;
  // Each node the walk is inside, with the next of its successors to visit.
  std::vector<std::pair<std::size_t, std::size_t>> walk;
  Components components{.of = std::vector<std::size_t>(nodes, kUnvisited)};
  std::size_t visited = 0;
  const auto enter = [&](std::size_t node) {
    index.at(node) = visited;
    low.at(node) = visited;
    ++visited;
    stack.push_back(node);
    on_stack.at(node) = true;
    walk.emplace_back(node, 0);
  };
  for (std::size_t root = 0; root < nodes; ++root) {
    if (index.at(root) != kUnvisited) {
      continue;
    }
    enter(root);
    while (!walk.empty()) {
      const std::size_t node = walk.back().first;
      const std::size_t next = walk.back().second;
      if (next < successors.at(node).size()) {
        ++walk.back().second;
        const std::size_t to = successors.at(node).at(next);
        if (index.at(to) == kUnvisited) {
          enter(to);
        } else if (on_stack.at(to)) {
          low.at(node) = std::min(low.at(node), index.at(to));
        }
        continue;
      }
      walk.pop_back();
      if (!walk.empty()) {
        const std::size_t parent = walk.back().first;
        low.at(parent) = std::min(low.at(parent), low.at(node));
      }
      if (low.at(node) != index.at(node)) {
        continue;
      }
      std::size_t member = kUnvisited;
      while (member != node) {
        member = stack.back();
        stack.pop_back();
        on_stack.at(member) = false;
        components.of.at(member) = components.count;
      }
      ++components.count;
    }
  }
  return components;
}

}  // namespace

auto OrderOfReactions(
    const mir::CompilationUnit& unit,
    std::span<const mir::CallableId> processes)
    -> std::vector<std::optional<std::uint32_t>> {
  EffectsFinder finder(unit);
  std::vector<const Effects*> effects_of;
  effects_of.reserve(processes.size());
  for (const mir::CallableId process : processes) {
    effects_of.push_back(&finder.Of(process));
  }

  // A process is tied to another where one writes a member the other reads.
  // Counting each member's writers and readers says it: a process is tied
  // through a member it writes where some reader of it is not itself, and
  // through one it reads where some writer of it is not.
  struct Reached {
    std::size_t writers = 0;
    std::size_t readers = 0;
  };
  std::map<Member, Reached> reached;
  for (const Effects* effects : effects_of) {
    for (const Member& written : effects->writes) {
      ++reached[written].writers;
    }
    for (const Member& read : effects->reads) {
      ++reached[read].readers;
    }
  }
  const auto tied = [&](const Effects& effects) {
    return std::ranges::any_of(
               effects.writes,
               [&](const Member& written) {
                 return reached.at(written).readers >
                        (effects.reads.contains(written) ? 1U : 0U);
               }) ||
           std::ranges::any_of(effects.reads, [&](const Member& read) {
             return reached.at(read).writers >
                    (effects.writes.contains(read) ? 1U : 0U);
           });
  };

  // A node for each process, first, and one for each member some process
  // reaches: a process leads to each member it writes, and a member to each
  // process reading it, so a writer reaches its readers through what it
  // writes and the edges are as many as the reads and writes.
  std::vector<std::vector<std::size_t>> successors(processes.size());
  std::map<Member, std::size_t> member_nodes;
  const auto node_of = [&](const Member& member) {
    const auto [at, added] =
        member_nodes.try_emplace(member, successors.size());
    if (added) {
      successors.emplace_back();
    }
    return at->second;
  };
  for (std::size_t process = 0; process < processes.size(); ++process) {
    const Effects& effects = *effects_of.at(process);
    for (const Member& written : effects.writes) {
      const std::size_t member = node_of(written);
      successors.at(process).push_back(member);
    }
    for (const Member& read : effects.reads) {
      const std::size_t member = node_of(read);
      successors.at(member).push_back(process);
    }
  }

  // The components in an order where each comes after every one leading to
  // it, the earliest process a component holds choosing among those ready. A
  // component of a member alone places no process and ranks with the first,
  // so a member no process here writes holds back no reader of it behind
  // processes the reader has no tie to.
  const Components components = StronglyConnected(successors);
  std::vector<std::size_t> earliest(components.count, 0);
  std::vector<std::size_t> leading_in(components.count, 0);
  for (std::size_t process = processes.size(); process-- > 0;) {
    earliest.at(components.of.at(process)) = process;
  }
  for (std::size_t node = 0; node < successors.size(); ++node) {
    const std::size_t component = components.of.at(node);
    for (const std::size_t to : successors.at(node)) {
      if (components.of.at(to) != component) {
        ++leading_in.at(components.of.at(to));
      }
    }
  }
  std::vector<std::vector<std::size_t>> nodes_of(components.count);
  for (std::size_t node = 0; node < successors.size(); ++node) {
    nodes_of.at(components.of.at(node)).push_back(node);
  }
  using Ready = std::pair<std::size_t, std::size_t>;
  std::priority_queue<Ready, std::vector<Ready>, std::greater<>> ready;
  for (std::size_t component = 0; component < components.count; ++component) {
    if (leading_in.at(component) == 0) {
      ready.emplace(earliest.at(component), component);
    }
  }
  std::vector<std::optional<std::uint32_t>> positions(processes.size());
  std::uint32_t placed = 0;
  while (!ready.empty()) {
    const std::size_t component = ready.top().second;
    ready.pop();
    for (const std::size_t node : nodes_of.at(component)) {
      if (node < processes.size() && tied(*effects_of.at(node))) {
        positions.at(node) = placed++;
      }
      for (const std::size_t to : successors.at(node)) {
        const std::size_t reached = components.of.at(to);
        if (reached != component && --leading_in.at(reached) == 0) {
          ready.emplace(earliest.at(reached), reached);
        }
      }
    }
  }
  return positions;
}

}  // namespace lyra::mir_transform
