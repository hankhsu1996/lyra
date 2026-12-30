#include "lyra/lir/verify.hpp"

#include <cstddef>
#include <cstdint>
#include <functional>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/lir/class_id.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/function_registry.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/lir/record_id.hpp"
#include "lyra/lir/referent.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lir {
namespace {

// A unit holding one body, which takes a machine integer and where a pair of
// them lies, has two slots of such a pair, and runs `instr` before it returns.
struct PairBody {
  CompilationUnit unit;
  TypeId integer;
  TypeId pair;
  Function fn;
  LocalId x;
  LocalId at;
  LocalId slot;
  LocalId other;

  PairBody() {
    integer = unit.types.Intern(
        Type{MachineIntType{
            .width = MachineIntWidth::k32, .signedness = Signedness::kSigned}});
    pair = unit.types.Intern(Type{TupleType{.elements = {integer, integer}}});
    fn.result_type = unit.types.Intern(Type{VoidType{}});
    x = fn.AddArg("x", integer);
    at = fn.AddArg("at", AddressOf(pair));
    slot = fn.locals.Add(
        LocalDecl{.name = "slot", .type = pair, .kind = LocalKind::kPlace});
    other = fn.locals.Add(
        LocalDecl{.name = "other", .type = pair, .kind = LocalKind::kPlace});
  }

  // The type of an address a value of `pointee` is written through.
  [[nodiscard]] auto AddressOf(TypeId pointee) const -> TypeId {
    return unit.types.Intern(
        Type{PointerType{
            .pointee = pointee,
            .ownership = PointerOwnership::kBorrowed,
            .mutability = support::Mutability::kMutable}});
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
        1,
        {ConstantDecl{
            .type = integer, .value = lir::Constant{ConstantInt{.value = 1}}}});
    return ConstantRef{.constant = ConstantId{.value = 0}, .type = integer};
  }

  // A value of `type` the body defines once.
  auto Transient(TypeId type) -> Destination {
    return lir::Transient{
        .value = fn.locals.Add(
            LocalDecl{.name = "t", .type = type, .kind = LocalKind::kValue})};
  }

  void VerifyRunning(Instr instr) {
    fn.blocks.Add(
        BasicBlock{
            .instrs = {std::move(instr)},
            .terminator = Terminator{.data = ReturnTerm{}}});
    unit.functions.Add(FunctionDecl{.name = "f"}, std::move(fn));
    Verify(unit);
  }
};

auto PlaceOf(LocalId local) -> Place {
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
    const TypeId type =
        of_an_array ? body.unit.types.Intern(
                          Type{ArrayType{.element = body.integer, .size = 2}})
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
  const auto pointed = [](const PairBody& body) {
    return Place{.base = Use{.value = body.at}, .chain = {DerefProjection{}}};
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
  // A body tagging a union, at `member`, in a slot or where an address points.
  const auto tagging = [](std::uint32_t member, bool in_a_slot,
                          const std::string& because) {
    PairBody body;
    const TypeId union_type = body.RecordOfTwo(RecordKind::kTaggedUnion);
    Place place = PlaceOf(body.fn.locals.Add(
        LocalDecl{.name = "u", .type = union_type, .kind = LocalKind::kPlace}));
    if (!in_a_slot) {
      const LocalId at = body.fn.locals.Add(
          LocalDecl{
              .name = "to_union",
              .type = body.AddressOf(union_type),
              .kind = LocalKind::kValue});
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
  const LocalId held = body.fn.locals.Add(
      LocalDecl{.name = "s", .type = structure, .kind = LocalKind::kPlace});
  ExpectRefused(
      body,
      Instr{
          .data =
              AssignInstr{
                  .destination = body.Transient(body.integer),
                  .value = DiscriminantInstr{.place = PlaceOf(held)}}},
      "no tagged union");
}

// An operator computes over two values of one type, which is the type of what
// it answers unless it compares: two machine integers of one width and
// different signedness are one type below this layer, so nothing after it tells
// which of the two an ordering or a shift was meant at. An address is the
// exception, moved by a count of any machine integer type.
TEST(LirVerifyTest, AnOperatorComputesOverValuesOfOneType) {
  const auto computing = [](BinaryOp op, auto&& types_of,
                            const std::string& because) {
    PairBody body;
    const TypeId other = body.unit.types.Intern(
        Type{MachineIntType{
            .width = MachineIntWidth::k32,
            .signedness = Signedness::kUnsigned}});
    const auto [lhs, rhs, answered] = types_of(body, other);
    const auto value_of = [&](TypeId type) {
      return Use{
          .value = body.fn.locals.Add(
              LocalDecl{.name = "v", .type = type, .kind = LocalKind::kValue})};
    };
    const Instr computed{
        .data = AssignInstr{
            .destination = body.Transient(answered),
            .value = BinaryInstr{
                .op = op, .lhs = value_of(lhs), .rhs = value_of(rhs)}}};
    if (because.empty()) {
      EXPECT_NO_THROW(body.VerifyRunning(computed));
    } else {
      ExpectRefused(body, computed, because);
    }
  };
  computing(
      BinaryOp::kAdd,
      [](PairBody& body, TypeId) {
        return std::tuple{body.integer, body.integer, body.integer};
      },
      "");
  computing(
      BinaryOp::kShr,
      [](PairBody& body, TypeId other) {
        return std::tuple{body.integer, other, body.integer};
      },
      "values of two types");
  computing(
      BinaryOp::kLessThan,
      [](PairBody& body, TypeId other) {
        return std::tuple{
            body.integer, other,
            body.unit.types.Intern(Type{MachineBoolType{}})};
      },
      "values of two types");
  computing(
      BinaryOp::kAdd,
      [](PairBody& body, TypeId other) {
        return std::tuple{body.integer, body.integer, other};
      },
      "another type than the values it computes over");
  computing(
      BinaryOp::kAdd,
      [](PairBody& body, TypeId other) {
        const TypeId address = body.AddressOf(body.integer);
        return std::tuple{address, other, address};
      },
      "");
}

// A switch transfers on a machine integer, and names each value once: which of
// two targets a value named twice goes to is stated nowhere.
TEST(LirVerifyTest, ASwitchNamesEachValueOnce) {
  const auto switching = [](std::int64_t second, bool on_an_integer,
                            const std::string& because) {
    PairBody body;
    constexpr BlockId kDone{.value = 1};
    body.fn.blocks.Add(
        BasicBlock{
            .instrs = {},
            .terminator = Terminator{
                .data = SwitchTerm{
                    .discriminant =
                        Use{.value = on_an_integer ? body.x : body.at},
                    .targets =
                        {SwitchTarget{.value = 1, .target = kDone},
                         SwitchTarget{.value = second, .target = kDone}},
                    .otherwise = kDone}}});
    body.fn.blocks.Add(
        BasicBlock{
            .instrs = {}, .terminator = Terminator{.data = ReturnTerm{}}});
    body.unit.functions.Add(FunctionDecl{.name = "f"}, std::move(body.fn));
    if (because.empty()) {
      EXPECT_NO_THROW(Verify(body.unit));
      return;
    }
    try {
      Verify(body.unit);
      ADD_FAILURE() << "the verifier accepted it";
    } catch (const InternalError& error) {
      EXPECT_NE(std::string(error.what()).find(because), std::string::npos)
          << error.what();
    }
  };
  switching(2, true, "");
  switching(1, true, "names the value 1 twice");
  switching(2, false, "something other than a machine integer");
}

// A branch goes one of two ways, so a value of more than two says nothing of
// which.
TEST(LirVerifyTest, ABranchIsTakenOnAMachineBoolean) {
  const auto branching = [](Type type, const std::string& because) {
    PairBody body;
    constexpr BlockId kDone{.value = 1};
    body.fn.blocks.Add(
        BasicBlock{
            .instrs = {},
            .terminator = Terminator{
                .data = CondBranchTerm{
                    .condition =
                        ConstOperand{
                            .value = {ConstantInt{.value = 1}},
                            .type = body.unit.types.Intern(std::move(type))},
                    .if_true = kDone,
                    .if_false = kDone}}});
    body.fn.blocks.Add(
        BasicBlock{
            .instrs = {}, .terminator = Terminator{.data = ReturnTerm{}}});
    body.unit.functions.Add(FunctionDecl{.name = "f"}, std::move(body.fn));
    if (because.empty()) {
      EXPECT_NO_THROW(Verify(body.unit));
      return;
    }
    try {
      Verify(body.unit);
      ADD_FAILURE() << "the verifier accepted it";
    } catch (const InternalError& error) {
      EXPECT_NE(std::string(error.what()).find(because), std::string::npos)
          << error.what();
    }
  };
  branching(Type{MachineBoolType{}}, "");
  branching(
      Type{MachineIntType{
          .width = MachineIntWidth::k32, .signedness = Signedness::kSigned}},
      "something other than a machine boolean");
}

// A constant is laid out by the type it is stated at, so one of another kind
// would be data that means something else, whether it is an operand, a part of
// a structure or data of the unit.
TEST(LirVerifyTest, AConstantIsStatedAtATypeItIsAValueOf) {
  const auto stating = [](auto&& type_of, Constant value,
                          const std::string& because) {
    for (const bool as_an_operand : {true, false}) {
      PairBody body;
      const TypeId type = type_of(body);
      Instr instr{.data = BeginStorageInstr{.place = PlaceOf(body.other)}};
      if (as_an_operand) {
        instr.data = AssignInstr{
            .destination = body.Transient(type),
            .value = UseInstr{
                .operand = ConstOperand{.value = value, .type = type}}};
      } else {
        body.unit.constants = base::Translation<ConstantId, ConstantDecl>(
            1, {ConstantDecl{.type = type, .value = value}});
      }
      if (because.empty()) {
        EXPECT_NO_THROW(body.VerifyRunning(std::move(instr)));
      } else {
        ExpectRefused(body, std::move(instr), because);
      }
    }
  };
  const auto integer = [](PairBody& body) { return body.integer; };
  const auto pair = [](PairBody& body) { return body.pair; };
  const auto text = [](PairBody& body) {
    return body.unit.types.Intern(Type{MachineCStringType{}});
  };
  const auto string = [](PairBody& body) {
    return body.unit.types.Intern(
        Type{LibraryType{.decl = support::LibraryDecl::kString, .args = {}}});
  };
  const Constant one{ConstantInt{.value = 1}};
  const Constant characters{ConstantPointer{.to = TextReferent{.text = "a"}}};
  stating(integer, one, "");
  stating(text, characters, "");
  stating(string, characters, "an address");
  stating(integer, characters, "an address");
  stating(integer, {ConstantFloating{.value = 1.0}}, "a floating-point value");
  stating(integer, {ConstantNull{}}, "a null");
  stating(pair, {ConstantRecord{.parts = {one, one}}}, "");
  stating(pair, {ConstantRecord{.parts = {one}}}, "another shape");
  stating(pair, {ConstantRecord{.parts = {one, characters}}}, "an address");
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
    callee.result_type = body.pair;
    callee.AddArg("p", body.integer);
    const FunctionId called = body.unit.functions.Add(
        FunctionDecl{.name = "callee", .can_unwind = false}, std::move(callee));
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
    callee.result_type = body.unit.types.Intern(Type{VoidType{}});
    callee.AddArg("a", first);
    callee.AddArg("b", second);
    const FunctionId called = body.unit.functions.Add(
        FunctionDecl{.name = "callee", .can_unwind = false}, std::move(callee));
    const LocalId one = body.fn.locals.Add(
        LocalDecl{
            .name = "p", .type = first_handed, .kind = LocalKind::kValue});
    const LocalId other = body.fn.locals.Add(
        LocalDecl{
            .name = "q", .type = second_handed, .kind = LocalKind::kValue});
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

// Whether a function is declared to be unwound out of.
enum class Unwinds : std::uint8_t { kNever, kMayUnwind };

auto Declared(std::string name, Unwinds unwinds) -> FunctionDecl {
  return FunctionDecl{
      .name = std::move(name), .can_unwind = unwinds == Unwinds::kMayUnwind};
}

// A unit holding a body of `blocks`, which unwinds as `caller` says, and a
// callee whose own body holds nothing, which unwinds as it is made to and which
// the body's calls name.
struct UnwindingBody {
  CompilationUnit unit;
  TypeId void_type;
  FunctionId callee;
  Function body;

  explicit UnwindingBody(Unwinds callee_unwinds) {
    void_type = unit.types.Intern(Type{VoidType{}});
    Function empty;
    empty.result_type = void_type;
    empty.blocks.Add(
        BasicBlock{
            .instrs = {}, .terminator = Terminator{.data = ReturnTerm{}}});
    callee = unit.functions.Add(
        Declared("callee", callee_unwinds), std::move(empty));
  }

  [[nodiscard]] auto Call() const -> CallInstr {
    return CallInstr{.target = FunctionTarget{.function = callee}, .args = {}};
  }

  // A value answering nothing the body defines once.
  auto Transient() -> Destination {
    return lir::Transient{
        .value = body.locals.Add(
            LocalDecl{
                .name = "t", .type = void_type, .kind = LocalKind::kValue})};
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

  void Verify(Unwinds caller, std::vector<BasicBlock> blocks) {
    body.span = kDeclared;
    body.result_type = void_type;
    for (std::uint32_t at = 0; at < blocks.size(); ++at) {
      BasicBlock& block = blocks[at];
      for (Instr& instr : block.instrs) {
        instr.span = InstructionsOf(BlockId{at});
      }
      block.terminator.span = TerminatorOf(BlockId{at});
      body.blocks.Add(std::move(block));
    }
    unit.functions.Add(Declared("f", caller), std::move(body));
    lir::Verify(unit);
    lir::VerifyStorage(unit);
  }
};

void ExpectRefusedUnwinding(
    UnwindingBody& unwinding, Unwinds caller, std::vector<BasicBlock> blocks,
    std::string_view because, source::SpanId where) {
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
    UnwindingBody unwinding(Unwinds::kMayUnwind);
    EXPECT_NO_THROW(unwinding.Verify(
        Unwinds::kMayUnwind, {Returning({unwinding.CallInstruction()})}));
  }
  {
    UnwindingBody unwinding(Unwinds::kMayUnwind);
    std::vector<BasicBlock> blocks{Returning({unwinding.CallInstruction()})};
    ExpectRefusedUnwinding(
        unwinding, Unwinds::kNever, std::move(blocks), "declared not to unwind",
        InstructionsOf(BlockId{0}));
  }
  {
    UnwindingBody unwinding(Unwinds::kMayUnwind);
    std::vector<BasicBlock> blocks{
        unwinding.Invoking(BlockId{1}, BlockId{2}), Returning({}), Resuming()};
    ExpectRefusedUnwinding(
        unwinding, Unwinds::kNever, std::move(blocks), "declared not to unwind",
        TerminatorOf(BlockId{2}));
  }
}

// A cleanup leaves only by running to its end: a block reached only by
// unwinding calls nothing that can be unwound out of, and control reaches one
// only by unwinding. A call names a block to unwind to only where its callee
// can be unwound out of.
TEST(LirVerifyTest, ACleanupLeavesOnlyByRunningToItsEnd) {
  {
    UnwindingBody unwinding(Unwinds::kMayUnwind);
    Instr call = unwinding.CallInstruction();
    std::vector<BasicBlock> blocks{BasicBlock{
        .instrs = {std::move(call)},
        .terminator = Terminator{.data = UnwindResumeTerm{}},
        .is_cleanup = true}};
    ExpectRefusedUnwinding(
        unwinding, Unwinds::kMayUnwind, std::move(blocks),
        "reached only by unwinding calls", InstructionsOf(BlockId{0}));
  }
  {
    UnwindingBody unwinding(Unwinds::kMayUnwind);
    std::vector<BasicBlock> blocks{
        BasicBlock{
            .instrs = {},
            .terminator = Terminator{.data = BranchTerm{.target = BlockId{1}}},
            .is_cleanup = false},
        Resuming()};
    ExpectRefusedUnwinding(
        unwinding, Unwinds::kMayUnwind, std::move(blocks),
        "control passes between", TerminatorOf(BlockId{0}));
  }
  {
    UnwindingBody unwinding(Unwinds::kNever);
    std::vector<BasicBlock> blocks{
        unwinding.Invoking(BlockId{1}, BlockId{2}), Returning({}), Resuming()};
    ExpectRefusedUnwinding(
        unwinding, Unwinds::kMayUnwind, std::move(blocks), "its callee cannot",
        TerminatorOf(BlockId{0}));
  }
}

// Unwinding is taken only on a way out by unwinding, and goes on from there in
// an ordinary block, while what is not taken goes on in a block reached only by
// unwinding.
TEST(LirVerifyTest, UnwindingIsTakenOnlyOnAWayOutByUnwinding) {
  // Block 0 calls, returning to 1 and unwinding to `unwind`; block 2 is the
  // taking point, marked as `taken_in_cleanup` says; block 3 goes on
  // unwinding out of the body.
  const auto verifying = [&](bool taken_in_cleanup, BlockId unwind,
                             BlockId then, BlockId otherwise,
                             std::string_view because) {
    UnwindingBody unwinding(Unwinds::kMayUnwind);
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
      EXPECT_NO_THROW(unwinding.Verify(Unwinds::kMayUnwind, std::move(blocks)));
    } else {
      ExpectRefusedUnwinding(
          unwinding, Unwinds::kMayUnwind, std::move(blocks), because,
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

auto GoingTo(BlockId target, std::vector<Instr> instrs) -> BasicBlock {
  return BasicBlock{
      .instrs = std::move(instrs),
      .terminator = Terminator{.data = BranchTerm{.target = target}},
      .is_cleanup = false};
}

auto InUse(LocalId local) -> Instr {
  return Instr{
      .data = StorageInstr{.op = StorageInstr::Op::kLive, .of = local}};
}

auto OutOfUse(LocalId local) -> Instr {
  return Instr{
      .data = StorageInstr{.op = StorageInstr::Op::kDead, .of = local}};
}

auto Begun(LocalId local) -> Instr {
  return Instr{.data = BeginStorageInstr{.place = PlaceOf(local)}};
}

auto Ended(LocalId local) -> Instr {
  return Instr{.data = EndStorageInstr{.place = PlaceOf(local)}};
}

// What follows runs on each way control can take, so each case is a graph: the
// blocks a body with one variable has, in order, given that variable.
using BlocksOver =
    std::function<std::vector<BasicBlock>(UnwindingBody&, LocalId)>;

auto OneVariable(UnwindingBody& body) -> LocalId {
  return body.body.locals.Add(
      LocalDecl{
          .name = "v", .type = body.void_type, .kind = LocalKind::kPlace});
}

// A block testing a constant and going to one of two others.
auto Choosing(
    const UnwindingBody& body, BlockId if_true, BlockId if_false,
    std::vector<Instr> instrs) -> BasicBlock {
  return BasicBlock{
      .instrs = std::move(instrs),
      .terminator =
          Terminator{
              .data =
                  CondBranchTerm{
                      .condition =
                          ConstOperand{
                              .value = {ConstantInt{.value = 1}},
                              .type = body.unit.types.Intern(
                                  Type{MachineBoolType{}})},
                      .if_true = if_true,
                      .if_false = if_false}},
      .is_cleanup = false};
}

// A variable begun where its declaration is reached and ended on every way out
// of its block (LRM 6.21) passes, whichever way control goes: round a loop
// declaring it, over one arm of a branch declaring it, or out by unwinding,
// where its bytes end with the frame and nothing says so.
TEST(LirVerifyTest, AVariableEndedOnEveryWayOutPasses) {
  const std::vector<std::pair<std::string_view, BlocksOver>> bodies{
      {"a loop",
       [](UnwindingBody& body, LocalId v) {
         return std::vector<BasicBlock>{
             GoingTo(BlockId{1}, {}),
             Choosing(
                 body, BlockId{1}, BlockId{2},
                 {InUse(v), Begun(v), Ended(v), OutOfUse(v)}),
             Returning({})};
       }},
      {"one arm",
       [](UnwindingBody& body, LocalId v) {
         return std::vector<BasicBlock>{
             Choosing(body, BlockId{1}, BlockId{2}, {}),
             GoingTo(BlockId{2}, {InUse(v), Begun(v), Ended(v), OutOfUse(v)}),
             Returning({})};
       }},
      {"unwinding", [](UnwindingBody& body, LocalId v) {
         BasicBlock calling = body.Invoking(BlockId{1}, BlockId{2});
         calling.instrs = {InUse(v), Begun(v)};
         BasicBlock cleanup = Resuming();
         cleanup.instrs = {Ended(v)};
         return std::vector<BasicBlock>{
             std::move(calling), Returning({Ended(v), OutOfUse(v)}),
             std::move(cleanup)};
       }}};
  for (const auto& [what, blocks] : bodies) {
    UnwindingBody body(Unwinds::kMayUnwind);
    const LocalId v = OneVariable(body);
    std::vector<BasicBlock> built = blocks(body, v);
    EXPECT_NO_THROW(body.Verify(Unwinds::kMayUnwind, std::move(built))) << what;
  }
}

// One way through a body that breaks the pairing is refused, whatever the
// others do, and is reported where it breaks.
TEST(LirVerifyTest, AWayThatBreaksAVariablesPairingIsRefused) {
  struct Refused {
    BlocksOver blocks;
    std::string_view because;
    source::SpanId where;
  };
  const std::vector<Refused> bodies{
      // Left by a return with the variable still there.
      {.blocks =
           [](UnwindingBody&, LocalId v) {
             return std::vector<BasicBlock>{Returning({InUse(v), Begun(v)})};
           },
       .because = "leaves the body",
       .where = TerminatorOf(BlockId{0})},
      // Left by unwinding with the variable still there.
      {.blocks =
           [](UnwindingBody& body, LocalId v) {
             BasicBlock calling = body.Invoking(BlockId{1}, BlockId{2});
             calling.instrs = {InUse(v), Begun(v)};
             return std::vector<BasicBlock>{
                 std::move(calling), Returning({Ended(v)}), Resuming()};
           },
       .because = "leaves the body",
       .where = TerminatorOf(BlockId{2})},
      // Left by a call with nothing on the way out to end the variable.
      {.blocks =
           [](UnwindingBody& body, LocalId v) {
             return std::vector<BasicBlock>{Returning(
                 {InUse(v), Begun(v), body.CallInstruction(), Ended(v)})};
           },
       .because = "leaves the body",
       .where = InstructionsOf(BlockId{0})},
      // Ended on one arm of a branch and not on the other.
      {.blocks =
           [](UnwindingBody& body, LocalId v) {
             return std::vector<BasicBlock>{
                 Choosing(body, BlockId{1}, BlockId{2}, {InUse(v), Begun(v)}),
                 GoingTo(BlockId{2}, {Ended(v)}), Returning({})};
           },
       .because = "one way to a block and not on another",
       .where = TerminatorOf(BlockId{1})},
      {.blocks =
           [](UnwindingBody&, LocalId v) {
             return std::vector<BasicBlock>{
                 Returning({InUse(v), Begun(v), Ended(v), Ended(v)})};
           },
       .because = "that has not begun",
       .where = InstructionsOf(BlockId{0})},
      {.blocks =
           [](UnwindingBody&, LocalId v) {
             return std::vector<BasicBlock>{
                 Returning({InUse(v), Begun(v), Begun(v), Ended(v)})};
           },
       .because = "begun while it is there",
       .where = InstructionsOf(BlockId{0})},
      // Named after its end, and after its bytes went out of use on one of two
      // ways to where it is named.
      {.blocks =
           [](UnwindingBody& body, LocalId v) {
             return std::vector<BasicBlock>{Returning(
                 {InUse(v), Begun(v), Ended(v),
                  Instr{
                      .data = AssignInstr{
                          .destination = body.Transient(),
                          .value = LoadInstr{.place = PlaceOf(v)}}}})};
           },
       .because = "that has not begun",
       .where = InstructionsOf(BlockId{0})},
      {.blocks =
           [](UnwindingBody& body, LocalId v) {
             return std::vector<BasicBlock>{
                 Choosing(body, BlockId{1}, BlockId{2}, {InUse(v)}),
                 GoingTo(BlockId{2}, {OutOfUse(v)}),
                 Returning({Instr{
                     .data = AssignInstr{
                         .destination = body.Transient(),
                         .value = LoadInstr{.place = PlaceOf(v)}}}})};
           },
       .because = "no storage in use",
       .where = InstructionsOf(BlockId{2})}};
  for (const Refused& refused : bodies) {
    UnwindingBody body(Unwinds::kMayUnwind);
    const LocalId v = OneVariable(body);
    std::vector<BasicBlock> built = refused.blocks(body, v);
    ExpectRefusedUnwinding(
        body, Unwinds::kMayUnwind, std::move(built), refused.because,
        refused.where);
  }
}

// A vector wider than any register, which lies in storage, that a body defines
// once.
auto WideValue(UnwindingBody& body) -> LocalId {
  return body.body.locals.Add(
      LocalDecl{
          .name = "r",
          .type = body.unit.types.Intern(
              Type{IntegralType{
                  .bit_width = 200,
                  .signedness = Signedness::kUnsigned,
                  .state_kind = IntegralStateKind::kTwoState}}),
          .kind = LocalKind::kValue});
}

// `value` made of a constant, so in bytes of its own.
auto Made(const UnwindingBody& body, LocalId value) -> Instr {
  return Instr{
      .data = AssignInstr{
          .destination = Transient{.value = value},
          .value = UseInstr{
              .operand = ConstOperand{
                  .value = {ConstantIntegral{
                      .value =
                          {.value_words = {1, 0, 0, 0}, .state_words = {}}}},
                  .type = body.body.locals.Get(value).type}}}};
}

// `value` defined by `computed`, which reads a value lying somewhere already.
auto Defined(LocalId value, Rvalue computed) -> Instr {
  return Instr{
      .data = AssignInstr{
          .destination = Transient{.value = value},
          .value = std::move(computed)}};
}

// A block ending in a call that makes `value`, which returns to `returned` and
// unwinds to `unwind`.
auto InvokingFor(
    UnwindingBody& body, LocalId value, BlockId returned, BlockId unwind)
    -> BasicBlock {
  const TypeId type = body.body.locals.Get(value).type;
  Function makes;
  makes.result_type = type;
  makes.return_place = makes.locals.Add(
      LocalDecl{.name = "made", .type = type, .kind = LocalKind::kPlace});
  makes.blocks.Add(Returning({}));
  const FunctionId callee = body.unit.functions.Add(
      Declared("makes", Unwinds::kMayUnwind), std::move(makes));
  BasicBlock calling = body.Invoking(returned, unwind);
  calling.terminator.data = InvokeTerm{
      .destination = Transient{.value = value},
      .call =
          CallInstr{.target = FunctionTarget{.function = callee}, .args = {}},
      .returned = returned,
      .unwind = unwind};
  return calling;
}

// The end of `value`, apart from its bytes going out of use.
auto EndOf(UnwindingBody& body, LocalId value) -> Instr {
  return Instr{
      .data = AssignInstr{
          .destination = body.Transient(),
          .value = CallInstr{
              .target = EndValueTarget{}, .args = {Use{.value = value}}}}};
}

// The bytes of a value made go out of use once on every way out of the extent
// that made it: round a loop making it each time, over one arm making it, while
// another value names it, or never where unwinding ends the frame. A call that
// makes it brings them into use whichever way it is left, and only where it
// returned is there a value to end.
TEST(LirVerifyTest, AMadeValueWhoseBytesEndOnceOnEveryWayPasses) {
  const std::vector<std::pair<std::string_view, BlocksOver>> bodies{
      {"a loop",
       [](UnwindingBody& body, LocalId r) {
         return std::vector<BasicBlock>{
             GoingTo(BlockId{1}, {}),
             Choosing(
                 body, BlockId{1}, BlockId{2}, {Made(body, r), OutOfUse(r)}),
             Returning({})};
       }},
      {"one arm",
       [](UnwindingBody& body, LocalId r) {
         return std::vector<BasicBlock>{
             Choosing(body, BlockId{1}, BlockId{2}, {}),
             GoingTo(BlockId{2}, {Made(body, r), OutOfUse(r)}), Returning({})};
       }},
      {"named by another value",
       [](UnwindingBody& body, LocalId r) {
         const LocalId moved = WideValue(body);
         return std::vector<BasicBlock>{Returning(
             {Made(body, r),
              Defined(moved, UseInstr{.operand = Use{.value = r}}),
              Defined(
                  WideValue(body), UseInstr{.operand = Use{.value = moved}}),
              OutOfUse(r)})};
       }},
      {"made by a call",
       [](UnwindingBody& body, LocalId r) {
         BasicBlock unwound = Resuming();
         unwound.instrs = {OutOfUse(r)};
         return std::vector<BasicBlock>{
             InvokingFor(body, r, BlockId{1}, BlockId{2}),
             Returning({EndOf(body, r), OutOfUse(r)}), std::move(unwound)};
       }},
      {"unwinding", [](UnwindingBody& body, LocalId r) {
         BasicBlock calling = body.Invoking(BlockId{1}, BlockId{2});
         calling.instrs = {Made(body, r)};
         return std::vector<BasicBlock>{
             std::move(calling), Returning({OutOfUse(r)}), Resuming()};
       }}};
  for (const auto& [what, blocks] : bodies) {
    UnwindingBody body(Unwinds::kMayUnwind);
    const LocalId r = WideValue(body);
    std::vector<BasicBlock> built = blocks(body, r);
    EXPECT_NO_THROW(body.Verify(Unwinds::kMayUnwind, std::move(built))) << what;
  }
}

// A made value's bytes left in use on one way, ended twice or before they come
// into use, or named after they ended, through whatever names them, are refused
// where that happens.
TEST(LirVerifyTest, AWayThatBreaksAMadeValuesBytesIsRefused) {
  struct Refused {
    BlocksOver blocks;
    std::string_view because;
    source::SpanId where;
  };
  const std::vector<Refused> bodies{
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             return std::vector<BasicBlock>{
                 Choosing(body, BlockId{1}, BlockId{2}, {Made(body, r)}),
                 GoingTo(BlockId{2}, {OutOfUse(r)}), Returning({})};
           },
       .because = "bytes left in use",
       .where = TerminatorOf(BlockId{2})},
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             return std::vector<BasicBlock>{
                 GoingTo(BlockId{1}, {}),
                 Choosing(body, BlockId{1}, BlockId{2}, {Made(body, r)}),
                 Returning({OutOfUse(r)})};
           },
       .because = "made again while its bytes are in use",
       .where = InstructionsOf(BlockId{1})},
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             return std::vector<BasicBlock>{
                 Returning({Made(body, r), OutOfUse(r), OutOfUse(r)})};
           },
       .because = "where they are not in use",
       .where = InstructionsOf(BlockId{0})},
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             return std::vector<BasicBlock>{
                 Choosing(body, BlockId{1}, BlockId{2}, {}),
                 GoingTo(BlockId{2}, {Made(body, r)}),
                 Returning({OutOfUse(r)})};
           },
       .because = "where they are not in use",
       .where = InstructionsOf(BlockId{2})},
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             return std::vector<BasicBlock>{Returning(
                 {Made(body, r), OutOfUse(r),
                  Defined(
                      WideValue(body), UseInstr{.operand = Use{.value = r}})})};
           },
       .because = "no storage in use",
       .where = InstructionsOf(BlockId{0})},
      // The call that would have made it was unwound out of, here and on one of
      // two ways to where it is named.
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             BasicBlock unwound = Resuming();
             unwound.instrs = {EndOf(body, r), OutOfUse(r)};
             return std::vector<BasicBlock>{
                 InvokingFor(body, r, BlockId{1}, BlockId{2}),
                 Returning({EndOf(body, r), OutOfUse(r)}), std::move(unwound)};
           },
       .because = "that was not made",
       .where = InstructionsOf(BlockId{2})},
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             BasicBlock unwound = Resuming();
             unwound.instrs = {EndOf(body, r), OutOfUse(r)};
             BasicBlock calling = body.Invoking(BlockId{3}, BlockId{2});
             return std::vector<BasicBlock>{
                 InvokingFor(body, r, BlockId{1}, BlockId{2}),
                 std::move(calling), std::move(unwound),
                 Returning({EndOf(body, r), OutOfUse(r)})};
           },
       .because = "that was not made",
       .where = InstructionsOf(BlockId{2})},
      // Through a value moved out of it, and through one read out of a slot.
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             const LocalId moved = WideValue(body);
             return std::vector<BasicBlock>{Returning(
                 {Made(body, r),
                  Defined(moved, UseInstr{.operand = Use{.value = r}}),
                  OutOfUse(r),
                  Defined(
                      WideValue(body),
                      UseInstr{.operand = Use{.value = moved}})})};
           },
       .because = "no storage in use",
       .where = InstructionsOf(BlockId{0})},
      {.blocks =
           [](UnwindingBody& body, LocalId r) {
             const LocalId slot = body.body.locals.Add(
                 LocalDecl{
                     .name = "s",
                     .type = body.body.locals.Get(r).type,
                     .kind = LocalKind::kPlace});
             return std::vector<BasicBlock>{Returning(
                 {InUse(slot), Defined(r, LoadInstr{.place = PlaceOf(slot)}),
                  OutOfUse(slot),
                  Defined(
                      WideValue(body), UseInstr{.operand = Use{.value = r}})})};
           },
       .because = "no storage in use",
       .where = InstructionsOf(BlockId{0})}};
  for (const Refused& refused : bodies) {
    UnwindingBody body(Unwinds::kMayUnwind);
    const LocalId r = WideValue(body);
    std::vector<BasicBlock> built = refused.blocks(body, r);
    ExpectRefusedUnwinding(
        body, Unwinds::kMayUnwind, std::move(built), refused.because,
        refused.where);
  }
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
  fn.result_type = other;
  fn.blocks.Add(
      BasicBlock{.instrs = {}, .terminator = Terminator{.data = ReturnTerm{}}});
  const FunctionId function =
      unit.functions.Add(FunctionDecl{.name = "default"}, std::move(fn));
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

// An argument is known by where it stands among a body's locals, so none comes
// after a local of the body's own, and a position past the last names none.
TEST(LirFunctionTest, ArgumentsLeadTheLocals) {
  Function fn;
  const LocalId first = fn.AddArg("a", TypeId{0});
  const LocalId second = fn.AddArg("b", TypeId{1});
  const LocalId own = fn.locals.Add(
      LocalDecl{.name = "t", .type = TypeId{0}, .kind = LocalKind::kValue});
  EXPECT_EQ(fn.Arg(0), first);
  EXPECT_EQ(fn.Arg(1), second);
  EXPECT_TRUE(fn.IsArg(second));
  EXPECT_FALSE(fn.IsArg(own));
  EXPECT_THROW(std::ignore = fn.Arg(2), InternalError);
  EXPECT_THROW(fn.AddArg("late", TypeId{0}), InternalError);
}

// A unit leaves here complete, so a call naming a function reaches a body.
TEST(LirVerifyTest, EveryFunctionDeclaredIsDefined) {
  CompilationUnit unit;
  unit.functions.Declare(FunctionDecl{.name = "f"});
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
