#include <array>
#include <gtest/gtest.h>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <tuple>
#include <utility>

#include "lyra/backend/cpp/api.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/phase.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/float_width.hpp"

namespace lyra::backend::cpp {
namespace {

constexpr source::Span kDeclaredAt{.start = 1, .end = 2};
constexpr std::array<source::Span, 2> kWrittenAt = {
    source::Span{.start = 3, .end = 4}, source::Span{.start = 5, .end = 6}};

// The pieces of source of one body: where it is declared, and where each
// statement of it is written.
struct BodyPieces {
  std::shared_ptr<const source::SpanTable> spans;
  source::SpanId declared;
  std::array<source::SpanId, 2> written_at;
};

auto NumberedBody() -> BodyPieces {
  source::SpanTableBuilder numbering;
  const source::EnteredOwner body = numbering.Enter(kDeclaredAt);
  const std::array<source::SpanId, 2> written_at = {
      numbering.Intern(body.owner, kWrittenAt[0]),
      numbering.Intern(body.owner, kWrittenAt[1])};
  return BodyPieces{
      .spans = numbering.Table(),
      .declared = body.declared_at,
      .written_at = written_at};
}

// A namespace unit whose one body, declared at `declared`, evaluates a null of
// `type` once for each piece of source in `written_at`, lowered from it.
auto UnitWithNullOf(
    mir::TypeId (*type_of)(mir::CompilationUnit&), source::SpanId declared,
    std::span<const source::SpanId> written_at) -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kLegalized;
  unit.body_name = "U";
  mir::CallableCode empty = mir::CallableCode::Defined(source::SpanId{});
  empty.result_type = unit.builtins.void_type;
  const mir::CallableId install = unit.AddNamespaceCallable(empty);
  const mir::CallableId initialize = unit.AddNamespaceCallable(empty);
  const mir::CallableId activate = unit.AddNamespaceCallable(std::move(empty));
  unit.content = mir::BroughtUpNamespace{
      .install_storage = install,
      .initialize_storage = initialize,
      .activate = activate,
      .scope_declarations = std::nullopt};

  const mir::TypeId type = type_of(unit);
  mir::CallableCode code = mir::CallableCode::Defined(declared);
  code.result_type = unit.builtins.void_type;
  for (const source::SpanId span : written_at) {
    mir::Builder code_body(code.Body(), span);
    const mir::ExprId null =
        code_body.Add(mir::Expr{.data = mir::NullLiteral{}, .type = type});
    code_body.AppendStmt(mir::ExprStmt{.expr = null});
  }
  const mir::CallableId id = unit.AddNamespaceCallable(std::move(code));
  unit.named_callables.push_back(mir::NamedCallable{.name = "f", .body = id});
  return unit;
}

// A type a null of which this target has no form for.
auto RealOf(mir::CompilationUnit& unit) -> mir::TypeId {
  return unit.types.Intern(
      mir::Type{mir::RealType{.width = support::FloatWidth::k64}});
}

// A node this target has no form for is reported as unsupported, at the piece
// of source it was lowered from, every one of them in one emission, rather than
// written as text a host compiler rejects; a node it does have a form for
// reports nothing.
TEST(CppBackendRefusal, ANodeWithNoFormIsReportedAsUnsupported) {
  const BodyPieces pieces = NumberedBody();
  const mir::CompilationUnit refused =
      UnitWithNullOf(RealOf, source::SpanId{}, pieces.written_at);
  diag::DiagnosticSink refusals(pieces.spans);
  std::ignore = EmitCppUnit(refused, {}, std::nullopt, refusals);
  ASSERT_EQ(refusals.Entries().size(), kWrittenAt.size());
  for (const auto& [refusal, written_at] :
       std::views::zip(refusals.Entries(), kWrittenAt)) {
    const diag::Diagnostic& said = refusal.diagnostic;
    EXPECT_EQ(said.Kind(), diag::DiagKind::kUnsupported) << said.message;
    EXPECT_EQ(
        said.message,
        "a null value of type 'lyra::value::Real' is not yet supported with "
        "'--backend cpp'");
    EXPECT_EQ(refusal.SpanOf(said.span), written_at) << said.message;
  }

  const mir::CompilationUnit written = UnitWithNullOf(
      [](mir::CompilationUnit& unit) {
        return unit.types.Intern(
            mir::Type{
                mir::UnmanagedRefType{.pointee = unit.builtins.void_type}});
      },
      source::SpanId{}, pieces.written_at);
  diag::DiagnosticSink none(pieces.spans);
  std::ignore = EmitCppUnit(written, {}, std::nullopt, none);
  EXPECT_FALSE(none.HasErrors());
}

// A node lowered from no piece of source of its own is refused where the body
// holding it was declared.
TEST(CppBackendRefusal, ANodeOfNoPlaceIsRefusedWhereItsBodyWasDeclared) {
  const BodyPieces pieces = NumberedBody();
  constexpr std::array<source::SpanId, 1> kNowhere{};
  diag::DiagnosticSink refusals(pieces.spans);
  std::ignore = EmitCppUnit(
      UnitWithNullOf(RealOf, pieces.declared, kNowhere), {}, std::nullopt,
      refusals);
  ASSERT_EQ(refusals.Entries().size(), 1U);
  const diag::DiagnosticSink::Entry& refusal = refusals.Entries().front();
  EXPECT_EQ(refusal.SpanOf(refusal.diagnostic.span), kDeclaredAt);
}

}  // namespace
}  // namespace lyra::backend::cpp
