#include <cstdint>
#include <gtest/gtest.h>
#include <map>
#include <optional>
#include <set>
#include <utility>
#include <variant>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/verify.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "tests/mir_to_lir/lowered.hpp"

namespace lyra::lowering::mir_to_lir {
namespace {

// A namespace unit whose one named body declares a shared pointer and then a
// second one starting as the first, taken either by a move or by a read. A
// shared pointer owns what it points at and has a copy, and a local holding
// one is a slot of its own rather than a variable.
auto UnitTakingASharedPointer(bool moved) -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(diag::SourceSpan{});
  code.result_type = unit.builtins.void_type;
  const mir::TypeId shared = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit.builtins.int_type,
          .ownership = mir::PointerOwnership::kShared}});
  const mir::LocalId source = code.locals.Add(mir::LocalDecl{.type = shared});
  const mir::LocalId taker = code.locals.Add(mir::LocalDecl{.type = shared});
  mir::Builder body(code.Body(), diag::SourceSpan{});
  const mir::ExprId zero = body.Add(
      mir::Expr{
          .data = mir::MachineIntLiteral{.value = 0},
          .type = unit.builtins.int_type});
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = source,
          .init = body.Add(
              mir::Expr{
                  .data = mir::NewExpr{.initializer = zero}, .type = shared})});
  const mir::ExprId named = body.Add(mir::MakeLocalRefExpr(source, shared));
  const mir::ExprId taken =
      moved ? body.Add(
                  mir::Expr{
                      .data = mir::MoveExpr{.operand = named}, .type = shared})
            : body.Add(mir::MakeCopyExpr(named, shared));
  body.AppendStmt(mir::LocalDeclStmt{.target = taker, .init = taken});
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// A namespace unit whose one named body declares a box holding a shared
// pointer, and then a second shared pointer starting as what the box holds,
// moved out of it.
auto UnitMovingOutOfABox() -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(diag::SourceSpan{});
  code.result_type = unit.builtins.void_type;
  const mir::TypeId shared = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit.builtins.int_type,
          .ownership = mir::PointerOwnership::kShared}});
  const mir::TypeId box = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = shared, .ownership = mir::PointerOwnership::kUnique}});
  const mir::LocalId source = code.locals.Add(mir::LocalDecl{.type = box});
  const mir::LocalId taker = code.locals.Add(mir::LocalDecl{.type = shared});
  mir::Builder body(code.Body(), diag::SourceSpan{});
  const mir::ExprId zero = body.Add(
      mir::Expr{
          .data = mir::MachineIntLiteral{.value = 0},
          .type = unit.builtins.int_type});
  const mir::ExprId held = body.Add(
      mir::Expr{.data = mir::NewExpr{.initializer = zero}, .type = shared});
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = source,
          .init = body.Add(
              mir::Expr{
                  .data = mir::NewExpr{.initializer = held}, .type = box})});
  const mir::ExprId contents = body.Add(
      mir::MakeDerefExpr(body.Add(mir::MakeLocalRefExpr(source, box)), shared));
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = taker,
          .init = body.Add(
              mir::Expr{
                  .data = mir::MoveExpr{.operand = contents},
                  .type = shared})});
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// The slot a place names when it is a slot itself, with no step into it.
auto SlotOf(const lir::Place& place) -> std::optional<std::uint32_t> {
  const auto* slot = std::get_if<lir::Use>(&place.base);
  if (slot == nullptr || !place.chain.empty()) {
    return std::nullopt;
  }
  return slot->value.value;
}

// The slot whose box a place opens, when it is a slot followed by one
// dereference.
auto BoxedIn(const lir::Place& place) -> std::optional<std::uint32_t> {
  const auto* slot = std::get_if<lir::Use>(&place.base);
  if (slot == nullptr || place.chain.size() != 1 ||
      !std::holds_alternative<lir::DerefProjection>(place.chain.front())) {
    return std::nullopt;
  }
  return slot->value.value;
}

// Which slots the two locals of the one named body are, which slots that body
// ends the value of, and which give back the storage of the box they hold: the
// source is the slot initialized from no other slot, the taker the one
// initialized from what was read out of the source or out of its box, and an
// end or a release is of the slot its operand was read out of.
struct Slots {
  std::optional<std::uint32_t> source;
  std::optional<std::uint32_t> taker;
  std::set<std::uint32_t> ended;
  std::set<std::uint32_t> released;
};

auto SlotsOf(const lir::Function& function) -> Slots {
  std::map<std::uint32_t, std::uint32_t> read_from;
  std::set<std::uint32_t> read_out_of_a_box;
  Slots slots;
  for (const lir::BasicBlock& block : function.blocks) {
    for (const lir::Instr& instr : block.instrs) {
      const auto* assign = std::get_if<lir::AssignInstr>(&instr.data);
      if (assign == nullptr) {
        continue;
      }
      const auto* defined = std::get_if<lir::Transient>(&assign->destination);
      const auto* load = std::get_if<lir::LoadInstr>(&assign->value);
      if (defined != nullptr && load != nullptr) {
        if (const std::optional<std::uint32_t> slot = SlotOf(load->place)) {
          read_from[defined->value.value] = *slot;
        }
        if (BoxedIn(load->place).has_value()) {
          read_out_of_a_box.insert(defined->value.value);
        }
      }
      const auto* call = std::get_if<lir::CallInstr>(&assign->value);
      const auto* argument = call != nullptr && !call->args.empty()
                                 ? std::get_if<lir::Use>(&call->args.front())
                                 : nullptr;
      const bool of_a_slot =
          argument != nullptr && read_from.contains(argument->value.value);
      // A copy of what was read out of a slot stands for that slot's value.
      if (defined != nullptr && of_a_slot &&
          std::holds_alternative<lir::CopyValueTarget>(call->target)) {
        read_from[defined->value.value] = read_from.at(argument->value.value);
      }
      if (of_a_slot &&
          std::holds_alternative<lir::EndValueTarget>(call->target)) {
        slots.ended.insert(read_from.at(argument->value.value));
      }
      const auto* storage =
          call != nullptr
              ? std::get_if<lir::DynamicStorageTarget>(&call->target)
              : nullptr;
      if (of_a_slot && storage != nullptr &&
          storage->op == lir::DynamicStorageTarget::Op::kDeallocate) {
        slots.released.insert(read_from.at(argument->value.value));
      }
      // A slot made from what another slot holds, used as it is or copied,
      // is the taker; one made from anything else is the source.
      const auto* stored = std::get_if<lir::Place>(&assign->destination);
      const std::optional<std::uint32_t> slot =
          stored != nullptr ? SlotOf(*stored) : std::nullopt;
      if (slot.has_value()) {
        const auto* used = std::get_if<lir::UseInstr>(&assign->value);
        const auto* value =
            used != nullptr ? std::get_if<lir::Use>(&used->operand) : nullptr;
        const bool from_a_slot =
            (value != nullptr &&
             (read_from.contains(value->value.value) ||
              read_out_of_a_box.contains(value->value.value))) ||
            (of_a_slot &&
             std::holds_alternative<lir::CopyValueTarget>(call->target));
        (from_a_slot ? slots.taker : slots.source) = slot;
      }
    }
  }
  return slots;
}

// The function the body named `f` was lowered to, or none.
auto NamedBody(const lir::CompilationUnit& unit) -> const lir::Function* {
  for (const lir::Function& function : unit.functions) {
    if (function.name.ends_with(":f")) {
      return &function;
    }
  }
  return nullptr;
}

// A move hands the value on together with the source's end, whether or not
// its type has a copy: the taker owns the one value and ends it, and the
// source, ending, releases nothing. A read leaves two values, each ended.
TEST(MirToLirMoveTest, AMovedValueIsEndedByWhatTookItAndNotByItsSource) {
  const diag::Result<lir::CompilationUnit> moved =
      Lowered(UnitTakingASharedPointer(true));
  ASSERT_TRUE(moved.has_value());
  EXPECT_NO_THROW(lir::Verify(*moved));
  const lir::Function* moving = NamedBody(*moved);
  ASSERT_NE(moving, nullptr);
  const Slots after_move = SlotsOf(*moving);
  ASSERT_TRUE(after_move.source.has_value());
  ASSERT_TRUE(after_move.taker.has_value());
  EXPECT_EQ(after_move.ended, std::set{*after_move.taker});

  const diag::Result<lir::CompilationUnit> read =
      Lowered(UnitTakingASharedPointer(false));
  ASSERT_TRUE(read.has_value());
  const lir::Function* reading = NamedBody(*read);
  ASSERT_NE(reading, nullptr);
  const Slots after_read = SlotsOf(*reading);
  ASSERT_TRUE(after_read.source.has_value());
  ASSERT_TRUE(after_read.taker.has_value());
  EXPECT_EQ(
      after_read.ended, (std::set{*after_read.source, *after_read.taker}));
}

// A move out of the box a local holds hands what the box holds on together
// with its end, as a move of the local does, so the taker ends it; the box,
// ending, gives back its storage and ends nothing, as rustc's drop of a `Box`
// whose contents were moved out only deallocates.
TEST(MirToLirMoveTest, AValueMovedOutOfABoxLeavesTheBoxOnlyItsStorage) {
  const diag::Result<lir::CompilationUnit> moved =
      Lowered(UnitMovingOutOfABox());
  ASSERT_TRUE(moved.has_value());
  EXPECT_NO_THROW(lir::Verify(*moved));
  const lir::Function* moving = NamedBody(*moved);
  ASSERT_NE(moving, nullptr);
  const Slots slots = SlotsOf(*moving);
  ASSERT_TRUE(slots.source.has_value());
  ASSERT_TRUE(slots.taker.has_value());
  EXPECT_EQ(slots.ended, std::set{*slots.taker});
  EXPECT_EQ(slots.released, std::set{*slots.source});
}

}  // namespace
}  // namespace lyra::lowering::mir_to_lir
