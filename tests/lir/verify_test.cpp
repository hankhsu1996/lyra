#include "lyra/lir/verify.hpp"

#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/record_id.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lir {
namespace {

// A unit holding one body, which takes a machine integer and has two slots of
// a pair of them, and runs `instr` before it returns.
struct PairBody {
  CompilationUnit unit;
  TypeId integer;
  TypeId pair;
  Function fn;
  ValueId x;
  ValueId slot;
  ValueId other;

  PairBody() {
    integer = unit.types.Intern(
        Type{MachineIntType{
            .width = MachineIntWidth::k32, .signedness = Signedness::kSigned}});
    pair = unit.types.Intern(Type{TupleType{.elements = {integer, integer}}});
    fn.name = "f";
    fn.result_type = unit.types.Intern(Type{VoidType{}});
    x = fn.values.Add(
        Local{.name = "x", .type = integer, .kind = LocalKind::kParam});
    fn.params.push_back(x);
    slot = fn.values.Add(
        Local{.name = "slot", .type = pair, .kind = LocalKind::kPlace});
    other = fn.values.Add(
        Local{.name = "other", .type = pair, .kind = LocalKind::kPlace});
  }

  // A record of the aggregate `kind` declares, holding two machine integers.
  auto RecordOfTwo(RecordKind kind) -> TypeId {
    const RecordId id = unit.records.Add(
        RecordDecl{
            .defining_unit = std::nullopt,
            .path = {},
            .linkage = support::Linkage::kExternal,
            .kind = kind,
            .elements = {integer, integer},
            .methods = {}});
    return unit.types.Intern(Type{RecordType{.declaration = id}});
  }

  // A machine integer the unit lays out as data.
  auto IntegerConstant() -> Operand {
    unit.constants = base::Translation<ConstantId, ConstantDecl>(
        1, {ConstantDecl{
               .type = integer,
               .value = lir::Constant{ConstantIntegral{
                   .value = IntegralConstant{
                       .value_words = {1}, .state_words = {}}}}}});
    return ConstantRef{.constant = ConstantId{.value = 0}, .type = integer};
  }

  // A value of `type` the body defines once.
  auto Transient(TypeId type) -> Destination {
    return lir::Transient{
        .value = fn.values.Add(
            Local{.name = "t", .type = type, .kind = LocalKind::kTemp})};
  }

  void VerifyRunning(Instr instr) {
    fn.blocks.push_back(
        BasicBlock{
            .instrs = {std::move(instr)},
            .terminator = Terminator{.data = ReturnTerm{}}});
    unit.functions.Add(FunctionAttributes{}, std::move(fn));
    Verify(unit);
  }
};

auto PlaceOf(ValueId local) -> Place {
  return Place{.base = Use{.value = local}, .chain = {}};
}

void ExpectRefused(PairBody& body, Instr instr, const std::string& because) {
  try {
    body.VerifyRunning(std::move(instr));
    FAIL() << "the verifier accepted it";
  } catch (const InternalError& error) {
    EXPECT_NE(std::string(error.what()).find(because), std::string::npos)
        << error.what();
  }
}

// A value made where it is put initializes storage holding nothing yet.
TEST(LirVerifyTest, AValueMadeIntoAnEmptySlotInitializesIt) {
  PairBody body;
  const Operand one = body.IntegerConstant();
  EXPECT_NO_THROW(body.VerifyRunning(
      Instr{
          .data = AssignInstr{
              .destination = PlaceOf(body.slot),
              .value = AggregateInstr{.parts = {one, one}}}}));
}

// An aggregate is built of every part its type places, a product's components
// as a fixed-size array's elements, so a part too few or too many names
// storage the type does not have.
TEST(LirVerifyTest, AnAggregateIsBuiltOfEveryPartItsTypePlaces) {
  const auto building = [](bool of_an_array, std::size_t count,
                           const std::string& because) {
    PairBody body;
    const TypeId type = of_an_array
                            ? body.unit.types.Intern(
                                  Type{UnpackedArrayType{
                                      .element_type = body.integer, .size = 2}})
                            : body.pair;
    const Operand one = body.IntegerConstant();
    const Instr built{
        .data = AssignInstr{
            .destination = body.Transient(type),
            .value =
                AggregateInstr{.parts = std::vector<Operand>(count, one)}}};
    if (because.empty()) {
      EXPECT_NO_THROW(body.VerifyRunning(built));
    } else {
      ExpectRefused(body, built, because);
    }
  };
  building(false, 2, "");
  building(false, 3, "every part its type places");
  building(true, 2, "");
  building(true, 1, "every part its type places");
}

// An aggregate is copied out of data, so each of its parts is a constant the
// unit lays out; a value with any other part is made where it lies, part by
// part.
TEST(LirVerifyTest, AnAggregateIsBuiltOnlyOfConstants) {
  PairBody body;
  const Operand one = body.IntegerConstant();
  ExpectRefused(
      body,
      Instr{
          .data =
              AssignInstr{
                  .destination = PlaceOf(body.slot),
                  .value =
                      AggregateInstr{.parts = {one, Use{.value = body.x}}}}},
      "no constant the unit lays out as data");
}

// A broken function is reported where its body was declared, the instruction
// it breaks at having been lowered from no piece of source of its own, and by
// its name alone where its body was declared nowhere.
TEST(LirVerifyTest, ABrokenFunctionIsReportedWhereItsBodyWasDeclared) {
  const auto reported = [](source::SpanId declared) {
    PairBody body;
    body.fn.span = declared;
    const Operand one = body.IntegerConstant();
    try {
      body.VerifyRunning(
          Instr{
              .data = AssignInstr{
                  .destination = body.Transient(body.pair),
                  .value = AggregateInstr{.parts = {one, one, one}}}});
    } catch (const InternalError& error) {
      return diag::InternalFailure(error);
    }
    ADD_FAILURE() << "the verifier accepted it";
    return diag::Diagnostic{};
  };
  constexpr source::SpanId kDeclared{
      .owner = {.value = 0}, .local_id = {.value = 0}};
  EXPECT_EQ(reported(kDeclared).span, kDeclared);
  const diag::Diagnostic nowhere = reported(source::SpanId{});
  EXPECT_EQ(nowhere.span, source::SpanId{});
  EXPECT_TRUE(nowhere.message.ends_with("(in function 'f')"))
      << nowhere.message;
}

// A read makes no value: what it answers is owned by the storage it read, so
// putting it in storage would leave two owners of one value.
TEST(LirVerifyTest, AReadIsNeverPutIntoStorage) {
  PairBody body;
  ExpectRefused(
      body,
      Instr{
          .data =
              AssignInstr{
                  .destination = PlaceOf(body.slot),
                  .value = LoadInstr{.place = PlaceOf(body.other)}}},
      "where nothing is made");
}

// A slot and the return place hold nothing until the body makes a value there,
// so a value may be built in either part by part, as clang builds an
// initializer list into its destination and rustc's clone shim builds `Self`.
TEST(LirVerifyTest, AValueIsBuiltPartByPartInStorageHoldingNothingYet) {
  const auto building = [](bool in_the_return_place) {
    PairBody body;
    if (in_the_return_place) {
      body.fn.result_type = body.pair;
      body.fn.return_place = body.slot;
    }
    Place first = PlaceOf(body.slot);
    first.chain.emplace_back(
        ComponentProjection{.index = base::ComponentIndex{.value = 0}});
    EXPECT_NO_THROW(body.VerifyRunning(
        Instr{
            .data = AssignInstr{
                .destination = std::move(first),
                .value = UseInstr{.operand = Use{.value = body.x}}}}));
  };
  building(false);
  building(true);
}

// What a parameter points at holds whatever its caller left there, so nothing
// is initialized there or in any part of it; a value is built there anew only
// by ending the one it holds in the same statement.
TEST(LirVerifyTest, AValueIsBuiltWhereAParameterPointsOnlyInPlaceOfOne) {
  const auto pointed = [](PairBody& body) {
    const TypeId to_pair = body.unit.types.Intern(
        Type{PointerType{
            .pointee = body.pair,
            .ownership = PointerOwnership::kBorrowed,
            .mutability = support::Mutability::kMutable}});
    const ValueId at = body.fn.values.Add(
        Local{.name = "at", .type = to_pair, .kind = LocalKind::kParam});
    body.fn.params.push_back(at);
    return Place{.base = Use{.value = at}, .chain = {DerefProjection{}}};
  };

  PairBody initialized;
  const Operand one = initialized.IntegerConstant();
  const Place into = pointed(initialized);
  ExpectRefused(
      initialized,
      Instr{
          .data =
              AssignInstr{
                  .destination = into,
                  .value = AggregateInstr{.parts = {one, one}}}},
      "already holds one");

  PairBody in_a_part;
  Place part = pointed(in_a_part);
  part.chain.emplace_back(
      ComponentProjection{.index = base::ComponentIndex{.value = 0}});
  ExpectRefused(
      in_a_part,
      Instr{
          .data =
              AssignInstr{
                  .destination = std::move(part),
                  .value = UseInstr{.operand = Use{.value = in_a_part.x}}}},
      "already holds one");

  PairBody replaced;
  const Operand two = replaced.IntegerConstant();
  const Place over = pointed(replaced);
  EXPECT_NO_THROW(replaced.VerifyRunning(
      Instr{
          .data = EndAndReplaceInstr{
              .place = over, .value = AggregateInstr{.parts = {two, two}}}}));
}

// A union is tagged where its member is then made, so the storage holds
// nothing yet and the tag names one of the type's own members; tagging a union
// already there would overwrite the member it holds without ending it.
TEST(LirVerifyTest, AUnionIsTaggedOnlyInEmptyStorageWithAMemberItHas) {
  // A body tagging a union, at `member`, in a slot or where a parameter points.
  const auto tagging = [](std::uint32_t member, bool in_a_slot,
                          const std::string& because) {
    PairBody body;
    const TypeId union_type = body.RecordOfTwo(RecordKind::kTaggedUnion);
    Place place = PlaceOf(body.fn.values.Add(
        Local{.name = "u", .type = union_type, .kind = LocalKind::kPlace}));
    if (!in_a_slot) {
      const TypeId to_union = body.unit.types.Intern(
          Type{PointerType{
              .pointee = union_type,
              .ownership = PointerOwnership::kBorrowed,
              .mutability = support::Mutability::kMutable}});
      const ValueId at = body.fn.values.Add(
          Local{.name = "at", .type = to_union, .kind = LocalKind::kParam});
      body.fn.params.push_back(at);
      place = Place{.base = Use{.value = at}, .chain = {DerefProjection{}}};
    }
    const Instr tag{
        .data = SetDiscriminantInstr{
            .place = std::move(place),
            .member = base::ComponentIndex{.value = member}}};
    if (because.empty()) {
      EXPECT_NO_THROW(body.VerifyRunning(tag));
    } else {
      ExpectRefused(body, tag, because);
    }
  };
  tagging(1, true, "");
  tagging(2, true, "a member its type does not have");
  tagging(1, false, "already holds one");
}

// Only a tagged union keeps a tag (LRM 7.3.2), so a read of one in anything
// else reads bytes that hold some other value.
TEST(LirVerifyTest, ATagIsReadOnlyOfATaggedUnion) {
  PairBody body;
  const TypeId structure = body.RecordOfTwo(RecordKind::kStruct);
  const ValueId held = body.fn.values.Add(
      Local{.name = "s", .type = structure, .kind = LocalKind::kPlace});
  ExpectRefused(
      body,
      Instr{
          .data =
              AssignInstr{
                  .destination = body.Transient(body.integer),
                  .value = DiscriminantInstr{.place = PlaceOf(held)}}},
      "no tagged union");
}

// A call of a function of the unit states what the function takes and answers,
// since below this layer two references are one machine address and a call at
// the wrong type would still link.
TEST(LirVerifyTest, ACallStatesWhatTheFunctionItEntersTakesAndAnswers) {
  // A body calling a function that takes a machine integer and answers a pair
  // with `args`, keeping the answer at `answered`.
  const auto calling = [](auto&& args_of, auto&& answered_of,
                          const std::string& because) {
    PairBody body;
    Function callee;
    callee.name = "callee";
    callee.result_type = body.pair;
    callee.params.push_back(callee.values.Add(
        Local{.name = "p", .type = body.integer, .kind = LocalKind::kParam}));
    const FunctionId called = body.unit.functions.Add(
        FunctionAttributes{.can_unwind = false}, std::move(callee));
    const Instr call{
        .data = AssignInstr{
            .destination = body.Transient(answered_of(body)),
            .value = CallInstr{
                .target = FunctionTarget{.function = called},
                .args = args_of(body)}}};
    if (because.empty()) {
      EXPECT_NO_THROW(body.VerifyRunning(call));
    } else {
      ExpectRefused(body, call, because);
    }
  };
  const auto one_integer = [](PairBody& body) {
    return std::vector<Operand>{Use{.value = body.x}};
  };
  const auto a_pair = [](PairBody& body) { return body.pair; };
  calling(one_integer, a_pair, "");
  calling(
      [](PairBody&) { return std::vector<Operand>{}; }, a_pair,
      "states 0 arguments where it takes 1");
  calling(
      [](PairBody& body) {
        return std::vector<Operand>{Use{.value = body.slot}};
      },
      a_pair, "of another type than its parameter");
  calling(
      one_integer, [](PairBody& body) { return body.integer; },
      "at another type than it answers");
}

// A body of a class hands its own object to what a class it derives from
// declares, so a receiver meets its parameter as an address of the same kind of
// any object, and nothing else does.
TEST(LirVerifyTest, OnlyAReceiverMeetsAnAddressOfAnotherClass) {
  // A body calling a function of two parameters, `first` and `second`, with
  // arguments of `first_handed` and `second_handed`.
  const auto calling = [](auto&& types_of, const std::string& because) {
    PairBody body;
    const auto [first, second, first_handed, second_handed] = types_of(body);
    Function callee;
    callee.name = "callee";
    callee.result_type = body.unit.types.Intern(Type{VoidType{}});
    callee.params.push_back(callee.values.Add(
        Local{.name = "a", .type = first, .kind = LocalKind::kParam}));
    callee.params.push_back(callee.values.Add(
        Local{.name = "b", .type = second, .kind = LocalKind::kParam}));
    const FunctionId called = body.unit.functions.Add(
        FunctionAttributes{.can_unwind = false}, std::move(callee));
    const ValueId one = body.fn.values.Add(
        Local{.name = "p", .type = first_handed, .kind = LocalKind::kParam});
    const ValueId other = body.fn.values.Add(
        Local{.name = "q", .type = second_handed, .kind = LocalKind::kParam});
    const Instr call{
        .data = AssignInstr{
            .destination = body.Transient(body.fn.result_type),
            .value = CallInstr{
                .target = FunctionTarget{.function = called},
                .args = {Use{.value = one}, Use{.value = other}}}}};
    if (because.empty()) {
      EXPECT_NO_THROW(body.VerifyRunning(call));
    } else {
      ExpectRefused(body, call, because);
    }
  };
  const auto object = [](PairBody& body, std::uint32_t id) {
    return body.unit.types.Intern(
        Type{ObjectType{.class_id = ClassId{.value = id}}});
  };
  const auto address = [](PairBody& body, TypeId pointee,
                          PointerOwnership ownership) {
    return body.unit.types.Intern(
        Type{PointerType{
            .pointee = pointee,
            .ownership = ownership,
            .mutability = support::Mutability::kReadOnly}});
  };
  struct Types {
    TypeId first;
    TypeId second;
    TypeId first_handed;
    TypeId second_handed;
  };
  calling(
      [&](PairBody& body) {
        const TypeId base =
            address(body, object(body, 0), PointerOwnership::kBorrowed);
        const TypeId derived =
            address(body, object(body, 1), PointerOwnership::kBorrowed);
        return Types{
            .first = base,
            .second = body.integer,
            .first_handed = derived,
            .second_handed = body.integer};
      },
      "");
  calling(
      [&](PairBody& body) {
        const TypeId base =
            address(body, object(body, 0), PointerOwnership::kBorrowed);
        const TypeId shared =
            address(body, object(body, 1), PointerOwnership::kShared);
        return Types{
            .first = base,
            .second = body.integer,
            .first_handed = shared,
            .second_handed = body.integer};
      },
      "of another type than its parameter");
  calling(
      [&](PairBody& body) {
        const TypeId base =
            address(body, object(body, 0), PointerOwnership::kBorrowed);
        const TypeId derived =
            address(body, object(body, 1), PointerOwnership::kBorrowed);
        return Types{
            .first = base,
            .second = base,
            .first_handed = base,
            .second_handed = derived};
      },
      "of another type than its parameter");
}

// Where the instructions and the terminator of the block `id` of an unwinding
// body are written, and where the body is declared.
constexpr source::SpanId kDeclared{
    .owner = {.value = 0}, .local_id = {.value = 0}};

constexpr auto InstructionsOf(BlockId id) -> source::SpanId {
  return source::SpanId{
      .owner = {.value = 0}, .local_id = {.value = (2 * id.value) + 1}};
}

constexpr auto TerminatorOf(BlockId id) -> source::SpanId {
  return source::SpanId{
      .owner = {.value = 0}, .local_id = {.value = (2 * id.value) + 2}};
}

// A unit holding a body of `blocks`, declared as `caller` says, and a callee
// with no body of its own declared as `callee_attributes` says, whose function
// the body's calls name.
struct UnwindingBody {
  CompilationUnit unit;
  TypeId void_type;
  FunctionId callee;
  Function body;

  explicit UnwindingBody(FunctionAttributes callee_attributes) {
    void_type = unit.types.Intern(Type{VoidType{}});
    Function declared;
    declared.name = "callee";
    declared.result_type = void_type;
    callee = unit.functions.Add(callee_attributes, std::move(declared));
  }

  [[nodiscard]] auto Call() const -> CallInstr {
    return CallInstr{.target = FunctionTarget{.function = callee}, .args = {}};
  }

  // A value answering nothing the body defines once.
  auto Transient() -> Destination {
    return lir::Transient{
        .value = body.values.Add(
            Local{.name = "t", .type = void_type, .kind = LocalKind::kTemp})};
  }

  // A call as an instruction, answering nothing.
  auto CallInstruction() -> Instr {
    return Instr{
        .data = AssignInstr{.destination = Transient(), .value = Call()}};
  }

  // A block ending in a call that returns to `returned` and unwinds to
  // `unwind`.
  auto Invoking(BlockId returned, BlockId unwind) -> BasicBlock {
    return BasicBlock{
        .instrs = {},
        .terminator =
            Terminator{
                .data =
                    InvokeTerm{
                        .destination = Transient(),
                        .call = Call(),
                        .returned = returned,
                        .unwind = unwind}},
        .is_cleanup = false};
  }

  void Verify(FunctionAttributes caller, std::vector<BasicBlock> blocks) {
    body.name = "f";
    body.span = kDeclared;
    body.result_type = void_type;
    for (std::uint32_t at = 0; at < blocks.size(); ++at) {
      BasicBlock& block = blocks[at];
      for (Instr& instr : block.instrs) {
        instr.span = InstructionsOf(BlockId{at});
      }
      block.terminator.span = TerminatorOf(BlockId{at});
    }
    body.blocks = std::move(blocks);
    unit.functions.Add(caller, std::move(body));
    lir::Verify(unit);
  }
};

void ExpectRefusedUnwinding(
    UnwindingBody& unwinding, FunctionAttributes caller,
    std::vector<BasicBlock> blocks, std::string_view because,
    source::SpanId where) {
  try {
    unwinding.Verify(caller, std::move(blocks));
    FAIL() << "the verifier accepted it";
  } catch (const InternalError& error) {
    EXPECT_NE(
        std::string_view{error.what()}.find(because), std::string_view::npos)
        << error.what();
    EXPECT_EQ(diag::InternalFailure(error).span, where) << error.what();
  }
}

auto Returning(std::vector<Instr> instrs) -> BasicBlock {
  return BasicBlock{
      .instrs = std::move(instrs),
      .terminator = Terminator{.data = ReturnTerm{}},
      .is_cleanup = false};
}

auto Resuming() -> BasicBlock {
  return BasicBlock{
      .instrs = {},
      .terminator = Terminator{.data = UnwindResumeTerm{}},
      .is_cleanup = true};
}

// A function declared not to unwind lets no unwinding out of it: a call that
// can be unwound out of, as an instruction, leaves with nothing to take it, and
// going on unwinding leaves too. In a function that can unwind, the same call
// is unwinding passing through a body that owes nothing.
TEST(LirVerifyTest, AFunctionDeclaredNotToUnwindLetsNoUnwindingOut) {
  {
    UnwindingBody unwinding(FunctionAttributes{.can_unwind = true});
    EXPECT_NO_THROW(unwinding.Verify(
        FunctionAttributes{.can_unwind = true},
        {Returning({unwinding.CallInstruction()})}));
  }
  {
    UnwindingBody unwinding(FunctionAttributes{.can_unwind = true});
    std::vector<BasicBlock> blocks{Returning({unwinding.CallInstruction()})};
    ExpectRefusedUnwinding(
        unwinding, FunctionAttributes{.can_unwind = false}, std::move(blocks),
        "declared not to unwind", InstructionsOf(BlockId{0}));
  }
  {
    UnwindingBody unwinding(FunctionAttributes{.can_unwind = true});
    std::vector<BasicBlock> blocks{
        unwinding.Invoking(BlockId{1}, BlockId{2}), Returning({}), Resuming()};
    ExpectRefusedUnwinding(
        unwinding, FunctionAttributes{.can_unwind = false}, std::move(blocks),
        "declared not to unwind", TerminatorOf(BlockId{2}));
  }
}

// A cleanup leaves only by running to its end: a block reached only by
// unwinding calls nothing that can be unwound out of, and control reaches one
// only by unwinding. A call names a block to unwind to only where its callee
// can be unwound out of.
TEST(LirVerifyTest, ACleanupLeavesOnlyByRunningToItsEnd) {
  {
    UnwindingBody unwinding(FunctionAttributes{.can_unwind = true});
    Instr call = unwinding.CallInstruction();
    std::vector<BasicBlock> blocks{BasicBlock{
        .instrs = {std::move(call)},
        .terminator = Terminator{.data = UnwindResumeTerm{}},
        .is_cleanup = true}};
    ExpectRefusedUnwinding(
        unwinding, FunctionAttributes{.can_unwind = true}, std::move(blocks),
        "reached only by unwinding calls", InstructionsOf(BlockId{0}));
  }
  {
    UnwindingBody unwinding(FunctionAttributes{.can_unwind = true});
    std::vector<BasicBlock> blocks{
        BasicBlock{
            .instrs = {},
            .terminator = Terminator{.data = BranchTerm{.target = BlockId{1}}},
            .is_cleanup = false},
        Resuming()};
    ExpectRefusedUnwinding(
        unwinding, FunctionAttributes{.can_unwind = true}, std::move(blocks),
        "control passes between", TerminatorOf(BlockId{0}));
  }
  {
    UnwindingBody unwinding(FunctionAttributes{.can_unwind = false});
    std::vector<BasicBlock> blocks{
        unwinding.Invoking(BlockId{1}, BlockId{2}), Returning({}), Resuming()};
    ExpectRefusedUnwinding(
        unwinding, FunctionAttributes{.can_unwind = true}, std::move(blocks),
        "its callee cannot", TerminatorOf(BlockId{0}));
  }
}

// Unwinding is taken only on a way out by unwinding, and goes on from there in
// an ordinary block, while what is not taken goes on in a block reached only by
// unwinding.
TEST(LirVerifyTest, UnwindingIsTakenOnlyOnAWayOutByUnwinding) {
  const FunctionAttributes may_unwind{.can_unwind = true};
  // Block 0 calls, returning to 1 and unwinding to `unwind`; block 2 is the
  // taking point, marked as `taken_in_cleanup` says; block 3 goes on
  // unwinding out of the body.
  const auto verifying = [&](bool taken_in_cleanup, BlockId unwind,
                             BlockId then, BlockId otherwise,
                             std::string_view because) {
    UnwindingBody unwinding(may_unwind);
    std::vector<BasicBlock> blocks;
    blocks.push_back(unwinding.Invoking(BlockId{1}, unwind));
    blocks.push_back(Returning({}));
    blocks.push_back(
        BasicBlock{
            .instrs = {},
            .terminator =
                Terminator{
                    .data =
                        ReceiveDepartureTerm{
                            .departure = unwinding.Transient(),
                            .then = then,
                            .otherwise = otherwise}},
            .is_cleanup = taken_in_cleanup});
    blocks.push_back(Resuming());
    if (because.empty()) {
      EXPECT_NO_THROW(unwinding.Verify(may_unwind, std::move(blocks)));
    } else {
      ExpectRefusedUnwinding(
          unwinding, may_unwind, std::move(blocks), because,
          TerminatorOf(BlockId{2}));
    }
  };
  verifying(true, BlockId{2}, BlockId{1}, BlockId{3}, "");
  verifying(true, BlockId{2}, BlockId{3}, BlockId{3}, "what is taken goes on");
  verifying(
      true, BlockId{2}, BlockId{1}, BlockId{1}, "what is not taken goes on");
  verifying(
      false, BlockId{3}, BlockId{1}, BlockId{3}, "taken somewhere other than");
}

// A type's default is reached through what the type is told to the library by,
// so no call states what it answers.
TEST(LirVerifyTest, ATypesDefaultAnswersAValueOfThatType) {
  const support::ValueOperation default_value =
      support::DefaultItem::kDeclaredDefault;
  CompilationUnit unit;
  const TypeId integer = unit.types.Intern(
      Type{MachineIntType{
          .width = MachineIntWidth::k32, .signedness = Signedness::kSigned}});
  const TypeId other = unit.types.Intern(
      Type{MachineIntType{
          .width = MachineIntWidth::k64, .signedness = Signedness::kSigned}});
  Function fn;
  fn.name = "default";
  fn.result_type = other;
  fn.blocks.push_back(
      BasicBlock{.instrs = {}, .terminator = Terminator{.data = ReturnTerm{}}});
  const FunctionId function =
      unit.functions.Add(FunctionAttributes{}, std::move(fn));
  unit.type_operations.emplace(
      TypeOperation{.type = integer, .answers = default_value}, function);
  try {
    Verify(unit);
    FAIL() << "a default of another type passed";
  } catch (const InternalError& refused) {
    EXPECT_NE(
        std::string_view{refused.what()}.find("a value of another type"),
        std::string_view::npos);
  }
}

// A unit leaves here complete, so a call naming a function reaches a body.
TEST(LirVerifyTest, EveryFunctionDeclaredIsDefined) {
  CompilationUnit unit;
  unit.functions.Declare(FunctionAttributes{});
  try {
    Verify(unit);
    FAIL() << "a declared function with no body passed";
  } catch (const InternalError& refused) {
    EXPECT_NE(
        std::string_view{refused.what()}.find("defines nothing"),
        std::string_view::npos);
  }
}

}  // namespace
}  // namespace lyra::lir
