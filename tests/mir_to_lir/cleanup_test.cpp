#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <gtest/gtest.h>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/verify.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "tests/mir_to_lir/lowered.hpp"

namespace lyra::lowering::mir_to_lir {
namespace {

void AppendCall(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::BuiltinFn callee) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeRuntimeCall(
                  unit, block, mir::Direct{.target = callee}, {},
                  unit.builtins.void_type))});
}

// A namespace unit whose one named body holds `extents` extents one after
// another, each a body `fill_body` writes, paired with a cleanup `fill_cleanup`
// writes.
template <typename FillBody, typename FillCleanup>
auto UnitWithExtents(
    int extents, const FillBody& fill_body, const FillCleanup& fill_cleanup)
    -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.result_type = unit.builtins.void_type;
  for (int i = 0; i < extents; ++i) {
    mir::Block body;
    fill_body(unit, mir::Builder(body, source::SpanId{}));
    mir::Block cleanup;
    fill_cleanup(unit, mir::Builder(cleanup, source::SpanId{}));
    mir::Builder code_body(code.Body(), source::SpanId{});
    code_body.AppendFinally(std::move(body), std::move(cleanup));
  }
  AddNamedBody(unit, "g", std::move(code));
  return unit;
}

// A namespace unit whose one named body makes two calls to `callee` in one
// scope.
auto UnitCallingTwice(support::BuiltinFn callee) -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.result_type = unit.builtins.void_type;
  for (int i = 0; i < 2; ++i) {
    AppendCall(unit, mir::Builder(code.Body(), source::SpanId{}), callee);
  }
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// How many calls of `function` name a block of it that unwinding from them
// goes to.
auto InvokesIn(const lir::Function& function) -> int {
  int invokes = 0;
  for (const lir::BasicBlock& block : function.blocks) {
    if (std::holds_alternative<lir::InvokeTerm>(block.terminator.data)) {
      ++invokes;
    }
  }
  return invokes;
}

// How many blocks of `function` go on unwinding out of it.
auto UnwindResumesIn(const lir::Function& function) -> int {
  int resumes = 0;
  for (const lir::BasicBlock& block : function.blocks) {
    if (std::holds_alternative<lir::UnwindResumeTerm>(block.terminator.data)) {
      ++resumes;
    }
  }
  return resumes;
}

// A namespace unit whose body `h` can depart and answers an `int`, and whose
// body `f` keeps one answer of `h` in a local while it calls `h` again.
auto UnitHoldingAnIntAcrossACall() -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  const mir::TypeId int_type = unit.builtins.int_type;

  mir::CallableCode departing = mir::CallableCode::Defined(source::SpanId{});
  departing.result_type = int_type;
  mir::Builder departing_body(departing.Body(), source::SpanId{});
  AppendCall(unit, departing_body, support::BuiltinFn::kDisable);
  departing_body.AppendStmt(
      mir::ReturnStmt{.value = mir::BuildIntLiteral(unit, departing_body, 0)});
  const mir::CallableId h = unit.AddNamespaceCallable(std::move(departing));
  unit.named_callables.push_back(mir::NamedCallable{.name = "h", .body = h});

  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.result_type = unit.builtins.void_type;
  const mir::LocalId held = code.locals.Add(mir::LocalDecl{.type = int_type});
  mir::Builder body(code.Body(), source::SpanId{});
  const auto call_h = [&] {
    return body.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = mir::CallableTarget{h}}, {}, int_type));
  };
  body.AppendStmt(mir::LocalDeclStmt{.target = held, .init = call_h()});
  body.AppendStmt(mir::ExprStmt{.expr = call_h()});
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// A namespace unit whose one named body holds `regions` regions one after
// another, each taking what unwinds out of a call that can depart and handing
// on whatever it takes.
auto UnitWithRegions(int regions) -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  const mir::TypeId effect =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kControlEffect);
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.result_type = unit.builtins.void_type;
  for (int i = 0; i < regions; ++i) {
    const mir::LocalId caught = code.locals.Add(mir::LocalDecl{.type = effect});
    mir::Block body;
    AppendCall(
        unit, mir::Builder(body, source::SpanId{}),
        support::BuiltinFn::kDisable);
    mir::Block handler;
    mir::Builder handler_body(handler, source::SpanId{});
    handler_body.AppendStmt(
        mir::RaiseStmt{.effect = handler_body.ReadLocal(caught, effect)});
    mir::Builder code_body(code.Body(), source::SpanId{});
    code_body.AppendStmt(
        mir::TryStmt{
            .body = code_body.AddScope(std::move(body)),
            .caught = caught,
            .handler = code_body.AddScope(std::move(handler))});
  }
  AddNamedBody(unit, "g", std::move(code));
  return unit;
}

// A namespace unit whose one named body holds two scopes one after another,
// each declaring a variable a process may wait on and making a call that can
// depart while the variable is there.
auto UnitWithAVariableInEachOfTwoScopes() -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  const mir::TypeId cell = mir::LibraryTypeOf(
      unit.types, support::LibraryDecl::kCell, unit.builtins.int_type);
  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.result_type = unit.builtins.void_type;
  for (int i = 0; i < 2; ++i) {
    const mir::LocalId variable = code.locals.Add(mir::LocalDecl{.type = cell});
    mir::Block scope;
    mir::Builder within(scope, source::SpanId{});
    within.AppendStmt(
        mir::LocalDeclStmt{.target = variable, .init = std::nullopt});
    AppendCall(unit, within, support::BuiltinFn::kDisable);
    mir::Builder body(code.Body(), source::SpanId{});
    body.AppendStmt(mir::BlockStmt{.scope = body.AddScope(std::move(scope))});
  }
  AddNamedBody(unit, "h", std::move(code));
  return unit;
}

// What the blocks of `function` reached by unwinding, or those reached
// otherwise, state of its locals' storage, in order.
auto StorageStatementsIn(const lir::Function& function, bool unwinding)
    -> std::vector<std::string> {
  std::vector<std::string> stated;
  const auto record = [&](std::string_view what, const lir::Operand& of) {
    if (const auto* local = std::get_if<lir::Use>(&of)) {
      stated.push_back(std::format("{} %{}", what, local->value.value));
    }
  };
  for (const lir::BasicBlock& block : function.blocks) {
    if (block.is_cleanup != unwinding) {
      continue;
    }
    for (const lir::Instr& instr : block.instrs) {
      if (const auto* used = std::get_if<lir::StorageInstr>(&instr.data)) {
        record(lir::StorageOpName(used->op), lir::Use{.value = used->of});
      } else if (
          const auto* begun =
              std::get_if<lir::BeginStorageInstr>(&instr.data)) {
        record("begin", begun->place.base);
      } else if (
          const auto* ended = std::get_if<lir::EndStorageInstr>(&instr.data)) {
        record("end", ended->place.base);
      }
    }
  }
  return stated;
}

// Two calls that can depart, in one scope.
void AppendTwoDepartingCalls(
    const mir::CompilationUnit& unit, mir::Builder block) {
  AppendCall(unit, block, support::BuiltinFn::kDisable);
  AppendCall(unit, block, support::BuiltinFn::kDisable);
}

// A sum computed and dropped: code that does something and cannot be unwound
// out of.
void AppendSum(const mir::CompilationUnit& unit, mir::Builder block) {
  const mir::ExprId sum = block.Add(
      mir::Expr{
          .data =
              mir::BinaryExpr{
                  .op = mir::BinaryOp::kAdd,
                  .lhs = mir::BuildIntLiteral(unit, block, 1),
                  .rhs = mir::BuildIntLiteral(unit, block, 2)},
          .type = unit.builtins.int_type});
  block.AppendStmt(mir::ExprStmt{.expr = sum});
}

// A cleanup whose code is empty.
constexpr auto kAppendNothing = [](const mir::CompilationUnit&, mir::Builder) {
};

// A function that owes nothing on any way out lets unwinding leave it from
// every call, as rustc's `UnwindAction::Continue`: no call names a block of it
// to unwind to, since nothing there would run. A value whose end does nothing
// -- an `int` held in a local -- is owed no end at all, and leaving the body
// ends every byte of its frame, so the local owes nothing on that way out; a
// cleanup whose code is empty runs nothing either.
TEST(MirToLirCleanupTest, ACallOwingNothingNamesNoBlockToUnwindTo) {
  for (const mir::CompilationUnit& unit :
       {UnitCallingTwice(support::BuiltinFn::kDisable),
        UnitHoldingAnIntAcrossACall(),
        UnitWithExtents(1, AppendTwoDepartingCalls, kAppendNothing)}) {
    const std::optional<lir::CompilationUnit> lowered = Lowered(unit);
    ASSERT_TRUE(lowered.has_value());
    EXPECT_NO_THROW(lir::Verify(*lowered));
    for (const lir::FunctionId id : lowered->functions.Ids()) {
      const lir::Function& function = lowered->functions.Get(id);
      const std::string& name = lowered->functions.Declaration(id).name;
      EXPECT_EQ(InvokesIn(function), 0) << name;
      EXPECT_EQ(UnwindResumesIn(function), 0) << name;
    }
  }
}

// Two calls in one scope that can both depart owe the same on the way out, so
// they unwind into one cleanup block, as rustc's drop tree and clang's calls of
// one scope share one.
TEST(MirToLirCleanupTest, CallsThatOweTheSameShareACleanupBlock) {
  const std::optional<lir::CompilationUnit> lowered =
      Lowered(UnitWithExtents(1, AppendTwoDepartingCalls, AppendSum));
  ASSERT_TRUE(lowered.has_value());
  EXPECT_NO_THROW(lir::Verify(*lowered));
  int calling = 0;
  for (const lir::FunctionId id : lowered->functions.Ids()) {
    const lir::Function& function = lowered->functions.Get(id);
    const std::string& name = lowered->functions.Declaration(id).name;
    std::set<std::uint32_t> unwinds;
    for (const lir::BasicBlock& block : function.blocks) {
      if (const auto* call =
              std::get_if<lir::InvokeTerm>(&block.terminator.data)) {
        unwinds.insert(call->unwind.value);
        EXPECT_TRUE(function.blocks.Get(call->unwind).is_cleanup) << name;
      }
    }
    if (unwinds.empty()) {
      continue;
    }
    ++calling;
    EXPECT_EQ(unwinds.size(), 1U) << name;
  }
  EXPECT_EQ(calling, 1);
}

// Every way unwinding goes on out of a body ends at one block -- the end of
// each chain of what is owed, and what each region with nothing owed outside it
// does not take -- as rustc's unwind drop tree ends at one resume block and
// clang's cleanups and unmatched catches at one `eh.resume`: what a target adds
// at each way out of a function is then paid once a function.
TEST(MirToLirCleanupTest, EveryWayOutByUnwindingResumesAtOneBlock) {
  for (const int count : {1, 3}) {
    for (const mir::CompilationUnit& unit :
         {UnitWithExtents(count, AppendTwoDepartingCalls, AppendSum),
          UnitWithRegions(count)}) {
      const std::optional<lir::CompilationUnit> lowered = Lowered(unit);
      ASSERT_TRUE(lowered.has_value());
      EXPECT_NO_THROW(lir::Verify(*lowered));
      int unwinding = 0;
      for (const lir::FunctionId id : lowered->functions.Ids()) {
        const lir::Function& function = lowered->functions.Get(id);
        if (InvokesIn(function) == 0) {
          continue;
        }
        ++unwinding;
        EXPECT_EQ(UnwindResumesIn(function), 1)
            << lowered->functions.Declaration(id).name;
      }
      EXPECT_EQ(unwinding, 1);
    }
  }
}

// A variable a process may wait on is a local like any other: it has storage of
// its own, in use from its declaration to the end of the scope declaring it
// (LRM 6.21), as clang gives each local of a class type a slot it constructs
// and destroys there. Unwinding out of the body ends the variable and says
// nothing of its bytes, which end with the frame.
TEST(MirToLirCleanupTest, AVariableHasStorageOfItsOwnInItsScope) {
  const std::optional<lir::CompilationUnit> lowered =
      Lowered(UnitWithAVariableInEachOfTwoScopes());
  ASSERT_TRUE(lowered.has_value());
  EXPECT_NO_THROW(lir::Verify(*lowered));
  using Stated = std::vector<std::string>;
  std::vector<std::pair<Stated, Stated>> stated;
  for (const lir::Function& function : lowered->functions) {
    if (InvokesIn(function) != 0) {
      stated.emplace_back(
          StorageStatementsIn(function, false),
          StorageStatementsIn(function, true));
    }
  }
  ASSERT_EQ(stated.size(), 1U);
  const auto& [ordinary, unwinding] = stated.front();
  ASSERT_EQ(ordinary.size(), 8U);
  std::set<std::string> slots;
  Stated ended;
  for (const std::size_t from : {std::size_t{0}, std::size_t{4}}) {
    const std::string slot = ordinary[from].substr(ordinary[from].find('%'));
    slots.insert(slot);
    ended.push_back("end " + slot);
    EXPECT_EQ(
        ordinary[from],
        std::format(
            "{} {}", lir::StorageOpName(lir::StorageInstr::Op::kLive), slot));
    EXPECT_EQ(ordinary[from + 1], "begin " + slot);
    EXPECT_EQ(ordinary[from + 2], "end " + slot);
    EXPECT_EQ(
        ordinary[from + 3],
        std::format(
            "{} {}", lir::StorageOpName(lir::StorageInstr::Op::kDead), slot));
  }
  EXPECT_EQ(slots.size(), 2U);
  EXPECT_EQ(unwinding, ended);
}

// The values a statement makes, by what is owed at its end: a string is ended
// and its bytes go out of use, a vector wider than any register has bytes and
// nothing to end, and an `int` is held in a register.
enum class Yielded : std::uint8_t { kString, kWideVector, kInt };

auto TypeOf(mir::CompilationUnit& unit, Yielded yielded) -> mir::TypeId {
  switch (yielded) {
    case Yielded::kString:
      return unit.builtins.string;
    case Yielded::kWideVector:
      return unit.types.Intern(
          mir::Type{mir::IntegralType{
              .bit_width = 200,
              .signedness = mir::Signedness::kUnsigned,
              .state_kind = mir::IntegralStateKind::kTwoState}});
    case Yielded::kInt:
      return unit.builtins.int_type;
  }
  throw InternalError("a kind of value the test does not know");
}

// A namespace unit whose body `h` can depart and answers a value of the kind
// `kind`, and whose body `f`, a task or a function, drops what a block
// expression yields: one call of `h` inside the block, dropped there, and
// another the block's value is.
auto UnitDroppingWhatABlockYields(Yielded kind, bool in_a_task)
    -> mir::CompilationUnit {
  mir::CompilationUnit unit = NamespaceUnit();
  const mir::TypeId type = TypeOf(unit, kind);

  mir::CallableCode departing = mir::CallableCode::Defined(source::SpanId{});
  departing.result_type = type;
  const mir::LocalId answer =
      departing.locals.Add(mir::LocalDecl{.type = type});
  mir::Builder departing_body(departing.Body(), source::SpanId{});
  departing_body.AppendStmt(
      mir::LocalDeclStmt{.target = answer, .init = std::nullopt});
  AppendCall(unit, departing_body, support::BuiltinFn::kDisable);
  departing_body.AppendStmt(
      mir::ReturnStmt{.value = departing_body.ReadLocal(answer, type)});
  const mir::CallableId h = unit.AddNamespaceCallable(std::move(departing));
  unit.named_callables.push_back(mir::NamedCallable{.name = "h", .body = h});

  mir::CallableCode code = mir::CallableCode::Defined(source::SpanId{});
  code.result_type = in_a_task ? unit.types.Intern(
                                     mir::Type{mir::CoroutineType{
                                         .payload = unit.builtins.void_type}})
                               : unit.builtins.void_type;
  mir::Block scope;
  mir::Builder within(scope, source::SpanId{});
  const auto call_h = [&] {
    return within.Add(
        mir::MakeCallExpr(
            mir::Direct{.target = mir::CallableTarget{h}}, {}, type));
  };
  within.AppendStmt(mir::ExprStmt{.expr = call_h()});
  const mir::ExprId yielded = call_h();
  mir::Builder body(code.Body(), source::SpanId{});
  const mir::BlockId added = body.AddScope(std::move(scope));
  const mir::ExprId block = body.Add(
      mir::Expr{
          .data = mir::BlockExpr{.scope = added, .value = yielded},
          .type = type});
  body.AppendStmt(mir::ExprStmt{.expr = block});
  body.AppendStmt(mir::ReturnStmt{});
  AddNamedBody(unit, "f", std::move(code));
  return unit;
}

// What the blocks of `function` reached by unwinding, or those reached
// otherwise, state of the values it makes: each ended, and each one's bytes put
// out of use, in order.
auto EndsOfMadeValuesIn(const lir::Function& function, bool unwinding)
    -> std::vector<std::string> {
  std::vector<std::string> stated;
  for (const lir::BasicBlock& block : function.blocks) {
    if (block.is_cleanup != unwinding) {
      continue;
    }
    for (const lir::Instr& instr : block.instrs) {
      if (const auto* storage = std::get_if<lir::StorageInstr>(&instr.data)) {
        if (!function.locals.Get(storage->of).NamesStorage()) {
          stated.push_back(std::format("bytes %{}", storage->of.value));
        }
        continue;
      }
      const auto* assign = std::get_if<lir::AssignInstr>(&instr.data);
      const auto* call = assign == nullptr
                             ? nullptr
                             : std::get_if<lir::CallInstr>(&assign->value);
      if (call != nullptr &&
          std::holds_alternative<lir::EndValueTarget>(call->target)) {
        stated.push_back(
            std::format(
                "value %{}",
                std::get<lir::Use>(call->args.front()).value.value));
      }
    }
  }
  return stated;
}

// The bytes of a value a statement makes go out of use where the statement
// ends, whether ending the value does something, as a string's does, or
// nothing, as a wide vector's, and whether a block expression yielded it or the
// statement made it itself. A value is ended ahead of the bytes it lies in. A
// task states the same where a call is unwound out of, which made no value but
// had its bytes in use, since a region of the task takes what unwinds; a
// function lets unwinding end its frame and names no block for it. A value held
// in a register has no bytes, so neither body states anything of it.
TEST(MirToLirCleanupTest, AMadeValuesBytesEndWithTheStatementMakingIt) {
  for (const bool in_a_task : {false, true}) {
    for (const Yielded yielded :
         {Yielded::kString, Yielded::kWideVector, Yielded::kInt}) {
      SCOPED_TRACE(
          std::format(
              "task {}, value {}", in_a_task, std::to_underlying(yielded)));
      const std::optional<lir::CompilationUnit> lowered =
          Lowered(UnitDroppingWhatABlockYields(yielded, in_a_task));
      ASSERT_TRUE(lowered.has_value());
      EXPECT_NO_THROW(lir::Verify(*lowered));
      EXPECT_NO_THROW(lir::VerifyStorage(*lowered));
      int making = 0;
      for (const lir::Function& function : lowered->functions) {
        const std::vector<std::string> ordinary =
            EndsOfMadeValuesIn(function, false);
        const std::vector<std::string> unwinding =
            EndsOfMadeValuesIn(function, true);
        if (ordinary.empty()) {
          EXPECT_TRUE(unwinding.empty());
          continue;
        }
        ++making;
        std::vector<std::string> bytes;
        std::vector<std::string> expected;
        for (const std::string& stated : ordinary) {
          if (stated.starts_with("bytes ")) {
            bytes.push_back(stated);
            if (yielded == Yielded::kString) {
              expected.push_back("value " + stated.substr(6));
            }
            expected.push_back(stated);
          }
        }
        // A vector a block yields is copied out of it, whose bytes end too.
        EXPECT_GE(bytes.size(), 2U);
        EXPECT_EQ(ordinary, expected);
        if (in_a_task) {
          EXPECT_EQ(unwinding.size(), 2U);
          for (const std::string& stated : unwinding) {
            EXPECT_EQ(std::ranges::count(bytes, stated), 1) << stated;
          }
        } else {
          EXPECT_EQ(InvokesIn(function), 0);
          EXPECT_TRUE(unwinding.empty());
        }
      }
      EXPECT_EQ(making, yielded == Yielded::kInt ? 0 : 1);
    }
  }
}

// The lowering of `unit` refuses it, saying a cleanup is what holds the way out
// it could not lower.
void ExpectRefused(const mir::CompilationUnit& unit, std::string_view what) {
  try {
    std::ignore = Lowered(unit);
    ADD_FAILURE() << "lowered a cleanup that " << what;
  } catch (const InternalError& error) {
    EXPECT_NE(std::string(error.what()).find("cleanup"), std::string::npos)
        << error.what();
  }
}

// A cleanup runs on every way out of its body, a departure included, so a way
// out starting inside one would have nowhere to go. The unit's verification
// refuses such a cleanup, and a build that skips it still has the lowering
// refuse it, however the body reaches the cleanup.
TEST(MirToLirCleanupTest, ACleanupThatCouldLeaveIsRefused) {
  const auto departs = [](const mir::CompilationUnit& unit,
                          mir::Builder block) {
    AppendCall(unit, block, support::BuiltinFn::kDisable);
  };
  ExpectRefused(
      UnitWithExtents(1, kAppendNothing, departs),
      "can depart, reached by falling off its body's end");
  ExpectRefused(
      UnitWithExtents(1, departs, departs),
      "can depart, reached by a departure from its body");
  ExpectRefused(
      UnitWithExtents(
          1, departs,
          [](const mir::CompilationUnit&, mir::Builder block) {
            block.AppendStmt(mir::ReturnStmt{});
          }),
      "returns, reached by a departure from its body");
}

}  // namespace
}  // namespace lyra::lowering::mir_to_lir
