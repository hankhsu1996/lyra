#include "lyra/source/span_table.hpp"

#include <gtest/gtest.h>
#include <memory>
#include <vector>

#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::source {
namespace {

// One text is lowered several times, each lowering building its own structure
// around it -- one block of a loop converting a value another does not -- so a
// piece is known by where it lies, and meeting it again names it again. Each
// owner numbers its pieces apart, so what one owner meets renumbers nothing in
// another, and every piece still says where it lies.
TEST(SpanTable, APieceIsNumberedByWhereItLiesWithinItsOwner) {
  constexpr Span kProcedure{.start = 1, .end = 2};
  constexpr Span kStatement{.start = 3, .end = 9};
  constexpr Span kOperand{.start = 5, .end = 6};
  constexpr Span kFunction{.start = 20, .end = 21};
  SpanTableBuilder numbering;
  const OwnerId procedure = numbering.Enter(kProcedure).owner;
  const SpanId first = numbering.Intern(procedure, kStatement);
  const SpanId operand = numbering.Intern(procedure, kOperand);
  const SpanId again = numbering.Intern(procedure, kStatement);
  const OwnerId function = numbering.Enter(kFunction).owner;
  const SpanId elsewhere = numbering.Intern(function, kOperand);

  EXPECT_EQ(again, first);
  EXPECT_NE(operand, first);
  EXPECT_NE(elsewhere.owner, procedure);
  EXPECT_EQ(elsewhere.local_id, first.local_id);

  const SpanTable& spans = *numbering.Table();
  EXPECT_EQ(spans.SpanOf(first), kStatement);
  EXPECT_EQ(spans.SpanOf(operand), kOperand);
  EXPECT_EQ(spans.SpanOf(elsewhere), kOperand);
}

// A declaration replicated from one text is declared where that text is, so
// every replication is one owner, its declaration the owner's first piece. One
// declared at no span still owns what is numbered inside it, while its own id
// is none.
TEST(SpanTable, AnOwnerIsKnownByWhereItIsDeclared) {
  constexpr Span kBlock{.start = 4, .end = 5};
  constexpr Span kStatement{.start = 6, .end = 8};
  SpanTableBuilder numbering;
  const EnteredOwner first = numbering.Enter(kBlock);
  const EnteredOwner again = numbering.Enter(kBlock);
  EXPECT_EQ(again.owner, first.owner);
  EXPECT_EQ(again.declared_at, first.declared_at);

  const EnteredOwner nowhere = numbering.Enter(Span{});
  EXPECT_NE(nowhere.owner, first.owner);
  EXPECT_FALSE(nowhere.declared_at.IsValid());
  const SpanId inside = numbering.Intern(nowhere.owner, kStatement);

  const SpanTable& spans = *numbering.Table();
  EXPECT_EQ(spans.SpanOf(first.declared_at), kBlock);
  EXPECT_EQ(spans.SpanOf(inside), kStatement);
}

// A lowering of no text names no piece, and no piece lies nowhere.
TEST(SpanTable, NoTextIsNoPiece) {
  constexpr Span kProcedure{.start = 1, .end = 2};
  SpanTableBuilder numbering;
  const SpanId none =
      numbering.Intern(numbering.Enter(kProcedure).owner, Span{});
  EXPECT_FALSE(none.IsValid());
  EXPECT_EQ(numbering.Table()->SpanOf(none), Span{});
}

// Two lowerings of one definition lie alike where the definition's own text
// lies alike, wherever each one's supplied text lies, so long as each supplies
// as much; the pieces supplied are listed in the order they were numbered.
TEST(SpanTable, SuppliedTextLiesWhereverEachLoweringPutsIt) {
  constexpr Span kModule{.start = 1, .end = 2};
  constexpr Span kStatement{.start = 3, .end = 9};
  const auto lowered = [&](Span bound, Span operand, Span statement) {
    SpanTableBuilder numbering;
    numbering.Intern(numbering.Enter(kModule).owner, statement);
    const OwnerId supplied = numbering.EnterSupplied(bound).owner;
    numbering.Intern(supplied, operand);
    return numbering.Table();
  };
  const auto first =
      lowered({.start = 40, .end = 41}, {.start = 45, .end = 46}, kStatement);
  const auto moved =
      lowered({.start = 70, .end = 71}, {.start = 75, .end = 76}, kStatement);
  const auto edited = lowered(
      {.start = 40, .end = 41}, {.start = 45, .end = 46},
      {.start = 4, .end = 9});
  EXPECT_EQ(*first, *moved);
  EXPECT_NE(*first, *edited);

  const std::vector<SpanId> pieces = moved->SuppliedPieces();
  ASSERT_EQ(pieces.size(), 2U);
  EXPECT_EQ(moved->SpanOf(pieces[0]), (Span{.start = 70, .end = 71}));
  EXPECT_EQ(moved->SpanOf(pieces[1]), (Span{.start = 75, .end = 76}));
}

// A message raised while a lowering runs holds the table before the lowering
// has numbered everything, and still reads every piece numbered after it.
TEST(SpanTable, ATableHeldEarlyReadsWhatIsNumberedLater) {
  constexpr Span kProcedure{.start = 1, .end = 2};
  constexpr Span kStatement{.start = 3, .end = 9};
  SpanTableBuilder numbering;
  const std::shared_ptr<const SpanTable> held = numbering.Table();
  const SpanId later =
      numbering.Intern(numbering.Enter(kProcedure).owner, kStatement);
  EXPECT_EQ(held->SpanOf(later), kStatement);
}

}  // namespace
}  // namespace lyra::source
