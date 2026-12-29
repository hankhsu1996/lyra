#pragma once

#include <array>
#include <cstdint>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/operation_bodies.hpp"
#include "lyra/lowering/hir_to_mir/queue_bounds.hpp"
#include "lyra/lowering/hir_to_mir/queue_building.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/mir/array_impls.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

// Which entries an LRM 7.12.1 locator collects: every one whose key holds, the
// first, or the last; and what a locator or `unique` collects of each, the
// element or its index.
enum class LocatedEntries : std::uint8_t { kEvery, kFirst, kLast };
enum class CollectedPart : std::uint8_t { kElement, kIndex };

// Which end a walk of an array's entries starts from.
enum class WalkFrom : std::uint8_t { kFirst, kLast };

// The bodies of the LRM 7.12 methods -- the reductions, the locators, `map` --
// built over the entries of an array of any kind. Each method is built once,
// over the key of an entry: the element itself where the method is asked with
// no `with` clause, as C++'s `std::identity` answers one, and what the clause's
// closure answers where it is asked with one, as a Rust method taking a key
// function calls it. `Bodies`, the kind of array, says how its entries are
// walked and where the element an entry's index names lies,
//
//   void WalkEntries(code, block, array, from, until, each)
//   ExprId EntryElement(at, entry)
//
// and builds `map` itself, whose answer is an array of its own kind and shape
// (LRM 7.12.5). Every kind also holds an element it is given to its bounds the
// one way.
//
// A clause may change the array it walks: what the method then answers is
// unpredictable (LRM 7.12), and the walk still reads only storage the array
// holds. So an entry is held as its index, its element read by a checked step
// at each use, and the walk moves on from the index it holds rather than from
// where the entry lay; the clause's closure copies the element it is handed
// before it runs any of the program's code.
template <typename Bodies>
class ArrayMethodBodies : public OperationBodies {
 public:
  // `value` as an element of an array of this type held to the bounds
  // `bounds(block)` names, at those they give each element (LRM 7.10.5). An
  // array whose elements hold no queue is not asked for its bounds, so a walk
  // storing its elements reads nothing of it for this.
  template <typename BoundsAt>
  auto BoundedElement(
      mir::Builder block, const BoundsAt& bounds, mir::ExprId value)
      -> mir::ExprId {
    if (!HasQueueDimension(Unit().types, block.Get(value).type)) {
      return value;
    }
    return BuildBoundedValue(
        Unit(), block, value,
        BuildElementBounds(Unit(), block, bounds(block), WholeType()));
  }

  // The rows of a kind's table building the LRM 7.12 methods every kind of
  // array has, in the order MIR lists them. Its type is the kind's row type,
  // which the kind declares after naming this as its base.
  static consteval auto ArrayMethodRows() {
    using support::BuiltinFn;
    using Source = mir::TypeOperationTarget;
    return std::array<
        typename Bodies::OperationBody, mir::kArrayMethodsOfEveryKind.size()>{
        {
            {.name = BuiltinFn::kSum,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kSum);
                 }},
            {.name = BuiltinFn::kProduct,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kProduct);
                 }},
            {.name = BuiltinFn::kAnd,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kAnd);
                 }},
            {.name = BuiltinFn::kOr,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kOr);
                 }},
            {.name = BuiltinFn::kXor,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kXor);
                 }},
            {.name = BuiltinFn::kSumWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kSum);
                 }},
            {.name = BuiltinFn::kProductWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kProduct);
                 }},
            {.name = BuiltinFn::kAndWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kAnd);
                 }},
            {.name = BuiltinFn::kOrWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kOr);
                 }},
            {.name = BuiltinFn::kXorWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Reduction(s, hir::ArrayIteratorMethod::kXor);
                 }},
            {.name = BuiltinFn::kFind,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Locator(
                       s, LocatedEntries::kEvery, CollectedPart::kElement);
                 }},
            {.name = BuiltinFn::kFindIndex,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Locator(
                       s, LocatedEntries::kEvery, CollectedPart::kIndex);
                 }},
            {.name = BuiltinFn::kFindFirst,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Locator(
                       s, LocatedEntries::kFirst, CollectedPart::kElement);
                 }},
            {.name = BuiltinFn::kFindFirstIndex,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Locator(
                       s, LocatedEntries::kFirst, CollectedPart::kIndex);
                 }},
            {.name = BuiltinFn::kFindLast,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Locator(
                       s, LocatedEntries::kLast, CollectedPart::kElement);
                 }},
            {.name = BuiltinFn::kFindLastIndex,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Locator(
                       s, LocatedEntries::kLast, CollectedPart::kIndex);
                 }},
            {.name = BuiltinFn::kMin,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Extreme(s, hir::BinaryOp::kLessThan);
                 }},
            {.name = BuiltinFn::kMax,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Extreme(s, hir::BinaryOp::kGreaterThan);
                 }},
            {.name = BuiltinFn::kMinWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Extreme(s, hir::BinaryOp::kLessThan);
                 }},
            {.name = BuiltinFn::kMaxWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Extreme(s, hir::BinaryOp::kGreaterThan);
                 }},
            {.name = BuiltinFn::kUnique,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Unique(s, CollectedPart::kElement);
                 }},
            {.name = BuiltinFn::kUniqueIndex,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Unique(s, CollectedPart::kIndex);
                 }},
            {.name = BuiltinFn::kUniqueWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Unique(s, CollectedPart::kElement);
                 }},
            {.name = BuiltinFn::kUniqueIndexWith,
             .build =
                 [](Bodies& b, const Source& s) {
                   return b.Unique(s, CollectedPart::kIndex);
                 }},
            {.name = BuiltinFn::kMap,
             .build = [](Bodies& b, const Source& s) { return b.Mapped(s); }},
        }};
  }

 protected:
  // One entry while a body visits it: the parameter referring to the array it
  // belongs to, of the reference type it is declared with, and its index, held
  // in a local of the body -- a position, which a fixed-size array's
  // declaration renumbers at the call (LRM 7.12.4), or the associative array's
  // index. The index is what a `with` clause is handed, what an index locator
  // collects, and where the element is read at each use.
  struct HeldEntry {
    mir::LocalId array;
    mir::TypeId array_reference;
    mir::LocalId index;
    mir::TypeId index_type;
  };

  // The entry of the array the parameter `array` refers to whose index the
  // local `index` of `code` holds.
  static auto EntryAt(
      const mir::CallableCode& code, mir::LocalId array, mir::LocalId index)
      -> HeldEntry {
    return HeldEntry{
        .array = array,
        .array_reference = code.locals.Get(array).type,
        .index = index,
        .index_type = code.locals.Get(index).type};
  }

  // The entry of the array the parameter `array` refers to at `index`, held in
  // a local of `code` declared after what `body` holds.
  static auto HoldEntry(
      mir::CallableCode& code, mir::Builder body, mir::LocalId array,
      mir::ExprId index) -> HeldEntry {
    return EntryAt(
        code, array, Declared(code, body, body.Get(index).type, index));
  }

  [[nodiscard]] auto ElementType() const -> mir::TypeId {
    return Members().front();
  }
  // The array an entry belongs to, where it lies, reached through its
  // parameter as the parameter is declared.
  auto ArrayOfEntry(mir::Builder at, const HeldEntry& entry) -> mir::ExprId {
    return at.Deref(
        Unit().types, at.LocalPlace(entry.array, entry.array_reference),
        WholeType());
  }
  auto ElementValueOf(mir::Builder at, const HeldEntry& entry) -> mir::ExprId {
    return at.AsValue(
        Unit().types, static_cast<Bodies&>(*this).EntryElement(at, entry));
  }
  static auto IndexOfEntry(mir::Builder at, const HeldEntry& entry)
      -> mir::ExprId {
    return at.ReadLocal(entry.index, entry.index_type);
  }

  // The closure a method's `with` clause is, which the parameter `parameter`
  // refers to, of the closure type `closure` the method is taken at; the body
  // a call of it runs, and the type it answers.
  struct KeyClosure {
    mir::LocalId parameter;
    mir::TypeId closure;
    mir::CallableId body;
    mir::TypeId answer;
  };

  // The closure an operation taken at a closure type is handed, its second
  // parameter, or none where it is taken at none.
  auto KeyClosureOf(
      const mir::TypeOperationTarget& source,
      const std::vector<mir::LocalId>& p) -> std::optional<KeyClosure> {
    if (source.arguments.empty()) {
      return std::nullopt;
    }
    const mir::TypeId closure = source.arguments.at(0);
    return KeyClosure{
        .parameter = p.at(1),
        .closure = closure,
        .body = Unit().BodyOf(
            Unit()
                .types.Get(closure)
                .template Get<mir::ClosureType>()
                .closure_id),
        .answer = mir::ClosureAnswerType(Unit(), closure)};
  }

  // The key of an entry, and its type: the element itself where the method is
  // asked with no clause, and where it is asked with one, what the clause's
  // closure answers when handed the element where it lies and the index.
  auto KeyOf(
      mir::Builder at, const std::optional<KeyClosure>& key,
      const HeldEntry& entry) -> mir::ExprId {
    if (!key.has_value()) {
      return ElementValueOf(at, entry);
    }
    return at.Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = mir::CallableTarget{.callable = key->body},
                .receiver = Referent(
                    at, key->parameter, key->closure,
                    support::Mutability::kMutable)},
            {mir::Borrow(
                 Unit(), at,
                 static_cast<Bodies&>(*this).EntryElement(at, entry)),
             IndexOfEntry(at, entry)},
            key->answer));
  }
  auto KeyTypeOf(const std::optional<KeyClosure>& key) -> mir::TypeId {
    if (!key.has_value()) {
      return ElementType();
    }
    return key->answer;
  }

  // What a local of `type` a body built holds, as what it answers: moved out
  // where it is a run-time-sized array, the local's end going with the value,
  // and read otherwise.
  auto AnsweredLocal(mir::Builder block, mir::LocalId local, mir::TypeId type)
      -> mir::ExprId {
    if (mir::IsLaidOutContainer(Unit().types, type)) {
      return TakenOutOf(block, local, type);
    }
    return block.ReadLocal(local, type);
  }

  // Whether a walk goes on: `within` holds and the flag `until`, where there
  // is one, is not raised.
  auto GoesOn(
      mir::Builder block, mir::ExprId within, std::optional<mir::LocalId> until)
      -> mir::ExprId {
    std::vector<mir::ExprId> conditions{within};
    if (until.has_value()) {
      conditions.push_back(
          mir::BuildConditionNot(Unit(), block, FlagNow(block, *until)));
    }
    return mir::AllHold(Unit(), block, conditions);
  }

  // A loop of a machine index from `first`, moved by `step`, while
  // `within(block, at)` holds and the flag `until`, where there is one, is not
  // raised, whose body `each(body, at)` states, `at` the local holding the
  // index.
  template <typename Within, typename Each>
  void LoopUntil(
      mir::CallableCode& code, mir::Builder block, mir::ExprId first,
      std::int64_t step, std::optional<mir::LocalId> until, Within within,
      Each each) {
    CountingLoop(
        code, block, first, step,
        [&](mir::Builder at_block, mir::LocalId at) {
          return GoesOn(at_block, within(at_block, at), until);
        },
        each);
  }

  // Every entry of the array the parameter `array` refers to, from the end
  // `from` names until `until`, where there is one, is raised, each held as
  // `each(body, entry)` sees it.
  template <typename Each>
  void Walk(
      mir::CallableCode& code, mir::Builder block, mir::LocalId array,
      WalkFrom from, std::optional<mir::LocalId> until, Each each) {
    static_cast<Bodies&>(*this).WalkEntries(
        code, block, array, from, until, each);
  }

  // LRM 7.12.3: the keys folded by the operator of `method`, the first seeding
  // the fold, at the type the method answers; an array with no entries answers
  // that type's default, which LRM 7.12.3 leaves unstated. A constraint folds
  // the terms of its keys the same way (LRM 18.5.7.2).
  auto Reduction(
      const mir::TypeOperationTarget& source, hir::ArrayIteratorMethod method)
      -> mir::CallableCode {
    const hir::BinaryOp op = hir::ReducingOperator(method).value();
    return Defined(
        Declaration(source), [&](mir::CallableCode& code, mir::Builder block,
                                 const std::vector<mir::LocalId>& p) {
          const std::optional<KeyClosure> key = KeyClosureOf(source, p);
          const mir::TypeId result = code.result_type;
          const mir::LocalId folded = DeclaredAtDefault(code, block, result);
          const mir::LocalId seeded = DeclaredFlag(code, block);
          Walk(
              code, block, p[0], WalkFrom::kFirst, std::nullopt,
              [&](mir::Builder body, const HeldEntry& entry) {
                const mir::LocalId held = Declared(
                    code, body, result,
                    ConvertToType(
                        Unit(), body, KeyOf(body, key, entry), result));
                const mir::ExprId combined = body.Add(BuildMirBinaryExpr(
                    Unit(), body, op, body.ReadLocal(folded, result),
                    body.ReadLocal(held, result), result));
                AssignLocal(
                    Unit(), body, folded,
                    Chosen(
                        body, FlagNow(body, seeded), combined,
                        body.ReadLocal(held, result), result));
                Raise(body, seeded);
              });
          block.AppendStmt(
              mir::ReturnStmt{.value = block.ReadLocal(folded, result)});
        });
  }

  // What a method collects of an entry it keeps: the element, or its index,
  // at the type the queue it answers holds.
  auto CollectedOf(
      mir::Builder body, CollectedPart collected, const HeldEntry& entry,
      mir::TypeId as) -> mir::ExprId {
    switch (collected) {
      case CollectedPart::kElement:
        return ConvertToType(Unit(), body, ElementValueOf(body, entry), as);
      case CollectedPart::kIndex:
        return ConvertToType(Unit(), body, IndexOfEntry(body, entry), as);
    }
    throw InternalError("hir_to_mir: unknown collected part");
  }

  // LRM 7.12.1 `find` and its forms: a queue of what is collected of each entry
  // whose key holds as a condition -- every one in order, or the first or the
  // last, a walk from that end that stops at the first it meets, as Rust's
  // `position` and `rposition` do. An unknown key selects nothing.
  auto Locator(
      const mir::TypeOperationTarget& source, LocatedEntries located,
      CollectedPart collected) -> mir::CallableCode {
    return Defined(
        Declaration(source), [&](mir::CallableCode& code, mir::Builder block,
                                 const std::vector<mir::LocalId>& p) {
          const std::optional<KeyClosure> key = KeyClosureOf(source, p);
          const mir::TypeId result = code.result_type;
          const mir::TypeId kept_type =
              Unit().types.Get(result).ContainerElementType().value();
          const mir::LocalId found = DeclaredAtDefault(code, block, result);
          const mir::LocalId taken = DeclaredFlag(code, block);
          const auto walked = [&](WalkFrom from,
                                  std::optional<mir::LocalId> until) {
            Walk(
                code, block, p[0], from, until,
                [&](mir::Builder body, const HeldEntry& entry) {
                  const mir::ExprId holds = mir::ReduceToCondition(
                      Unit(), body, KeyOf(body, key, entry));
                  mir::Block kept;
                  mir::Builder kept_builder = body.Into(kept);
                  AppendPushBack(
                      Unit(), kept_builder, found, result,
                      CollectedOf(kept_builder, collected, entry, kept_type));
                  Raise(kept_builder, taken);
                  body.AppendIfThen(holds, std::move(kept));
                });
          };
          switch (located) {
            case LocatedEntries::kEvery:
              walked(WalkFrom::kFirst, std::nullopt);
              break;
            case LocatedEntries::kFirst:
              walked(WalkFrom::kFirst, taken);
              break;
            case LocatedEntries::kLast:
              walked(WalkFrom::kLast, taken);
              break;
          }
          block.AppendStmt(
              mir::ReturnStmt{.value = AnsweredLocal(block, found, result)});
        });
  }

  // LRM 7.12.1 `min` / `max`: a queue of the element whose key comes first by
  // `comparison` -- `<` for `min`, `>` for `max` -- the first of several, read
  // at its index once the walk is done, and empty for an array with no
  // entries. A key holding x or z compares unknown, which reads as not first.
  auto Extreme(const mir::TypeOperationTarget& source, hir::BinaryOp comparison)
      -> mir::CallableCode {
    return Defined(
        Declaration(source), [&](mir::CallableCode& code, mir::Builder block,
                                 const std::vector<mir::LocalId>& p) {
          const std::optional<KeyClosure> key = KeyClosureOf(source, p);
          const mir::TypeId result = code.result_type;
          const mir::TypeId key_type = KeyTypeOf(key);
          const mir::LocalId found = DeclaredAtDefault(code, block, result);
          const mir::LocalId seen = DeclaredFlag(code, block);
          const mir::LocalId best = DeclaredAtDefault(code, block, key_type);
          const mir::TypeId index_type =
              mir::ElementIndexType(Unit().types, WholeType());
          const mir::LocalId best_index =
              DeclaredAtDefault(code, block, index_type);
          Walk(
              code, block, p[0], WalkFrom::kFirst, std::nullopt,
              [&](mir::Builder body, const HeldEntry& entry) {
                const mir::LocalId held =
                    Declared(code, body, key_type, KeyOf(body, key, entry));
                const mir::TypeId answer = mir::OneBitAnswerType(
                    Unit(), std::array{key_type, key_type});
                const mir::ExprId comes_first = mir::ReduceToCondition(
                    Unit(), body,
                    body.Add(BuildMirBinaryExpr(
                        Unit(), body, comparison,
                        body.ReadLocal(held, key_type),
                        body.ReadLocal(best, key_type), answer)));
                const std::array better{
                    mir::BuildConditionNot(Unit(), body, FlagNow(body, seen)),
                    comes_first};
                mir::Block taken;
                mir::Builder taken_builder = body.Into(taken);
                AssignLocal(
                    Unit(), taken_builder, best,
                    taken_builder.ReadLocal(held, key_type));
                AssignLocal(
                    Unit(), taken_builder, best_index,
                    IndexOfEntry(taken_builder, entry));
                Raise(taken_builder, seen);
                body.AppendIfThen(
                    mir::AnyHolds(Unit(), body, better), std::move(taken));
              });
          mir::Block answered;
          mir::Builder answered_builder = block.Into(answered);
          AppendPushBack(
              Unit(), answered_builder, found, result,
              ElementValueOf(
                  answered_builder, EntryAt(code, p[0], best_index)));
          block.AppendIfThen(FlagNow(block, seen), std::move(answered));
          block.AppendStmt(
              mir::ReturnStmt{.value = AnsweredLocal(block, found, result)});
        });
  }

  // LRM 7.12.1 `unique` and its index form: what is collected of the first
  // entry of each distinct key, in the order first seen. Keys are one value
  // where their bits are, unknown bits included (LRM 11.4.5 `===`), and the
  // search of the keys seen stops at the first equal one.
  auto Unique(const mir::TypeOperationTarget& source, CollectedPart collected)
      -> mir::CallableCode {
    return Defined(
        Declaration(source), [&](mir::CallableCode& code, mir::Builder block,
                                 const std::vector<mir::LocalId>& p) {
          const std::optional<KeyClosure> key = KeyClosureOf(source, p);
          const mir::TypeId result = code.result_type;
          const mir::TypeId kept_type =
              Unit().types.Get(result).ContainerElementType().value();
          const mir::TypeId key_type = KeyTypeOf(key);
          const mir::TypeId keys_type = mir::QueueOf(Unit().types, key_type);
          const mir::LocalId found = DeclaredAtDefault(code, block, result);
          const mir::LocalId seen_keys =
              DeclaredAtDefault(code, block, keys_type);
          Walk(
              code, block, p[0], WalkFrom::kFirst, std::nullopt,
              [&](mir::Builder body, const HeldEntry& entry) {
                const mir::LocalId held =
                    Declared(code, body, key_type, KeyOf(body, key, entry));
                const mir::LocalId repeated = DeclaredFlag(code, body);
                const mir::LocalId seen_count = DeclaredCount(
                    code, body,
                    ElementCount(
                        Unit(), body, keys_type,
                        body.LocalPlace(seen_keys, keys_type)));
                LoopUntil(
                    code, body, CountLiteral(body, 0), 1, repeated,
                    [&](mir::Builder at, mir::LocalId earlier) {
                      return mir::BuildMachineIntComparison(
                          Unit(), at, mir::BinaryOp::kLessThan,
                          CountNow(at, earlier), CountNow(at, seen_count));
                    },
                    [&](mir::Builder in, mir::LocalId earlier) {
                      mir::Block same;
                      mir::Builder same_builder = in.Into(same);
                      Raise(same_builder, repeated);
                      const mir::ExprId earlier_key = in.AsValue(
                          Unit().types,
                          UncheckedElement(
                              Unit(), in, in.LocalPlace(seen_keys, keys_type),
                              CountNow(in, earlier), key_type,
                              support::Mutability::kReadOnly));
                      in.AppendIfThen(
                          mir::BuildBitIdentity(
                              Unit(), in, in.ReadLocal(held, key_type),
                              earlier_key),
                          std::move(same));
                    });
                mir::Block first;
                mir::Builder first_builder = body.Into(first);
                AppendPushBack(
                    Unit(), first_builder, seen_keys, keys_type,
                    first_builder.ReadLocal(held, key_type));
                AppendPushBack(
                    Unit(), first_builder, found, result,
                    CollectedOf(first_builder, collected, entry, kept_type));
                body.AppendIfThen(
                    mir::BuildConditionNot(
                        Unit(), body, FlagNow(body, repeated)),
                    std::move(first));
              });
          block.AppendStmt(
              mir::ReturnStmt{.value = AnsweredLocal(block, found, result)});
        });
  }

 private:
  // Only `Bodies` builds this, so nothing is taken for a kind it is not.
  friend Bodies;

  ArrayMethodBodies(
      const mir::CompilationUnit& unit, mir::TypeId whole,
      std::vector<mir::TypeId> members, OwnTarget own)
      : OperationBodies(unit, whole, std::move(members), std::move(own)) {
  }
};

}  // namespace lyra::lowering::hir_to_mir
