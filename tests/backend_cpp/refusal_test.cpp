#include <array>
#include <gtest/gtest.h>
#include <optional>
#include <ranges>
#include <span>
#include <tuple>
#include <utility>

#include "lyra/backend/cpp/api.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/kind.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/phase.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/float_width.hpp"

namespace lyra::backend::cpp {
namespace {

constexpr std::array<diag::SourceSpan, 2> kWrittenAt = {
    diag::SourceSpan{.start = 1, .end = 2},
    diag::SourceSpan{.start = 3, .end = 4}};

// A namespace unit whose one body, declared at `declared`, evaluates a null of
// `type` once for each piece of source in `written_at`, lowered from it.
auto UnitWithNullOf(
    mir::TypeId (*type_of)(mir::CompilationUnit&), diag::SourceSpan declared,
    std::span<const diag::SourceSpan> written_at) -> mir::CompilationUnit {
  mir::CompilationUnit unit;
  unit.name = "U";
  unit.phase = mir::Phase::kLegalized;
  unit.body_name = "U";
  mir::CallableCode empty = mir::CallableCode::Defined(diag::SourceSpan{});
  empty.result_type = unit.builtins.void_type;
  const mir::CallableId install = unit.AddNamespaceCallable(empty);
  const mir::CallableId initialize =
      unit.AddNamespaceCallable(std::move(empty));
  unit.content = mir::BroughtUpNamespace{
      .install_storage = install,
      .initialize_storage = initialize,
      .scope_declarations = std::nullopt};

  const mir::TypeId type = type_of(unit);
  mir::CallableCode code = mir::CallableCode::Defined(declared);
  code.result_type = unit.builtins.void_type;
  for (const diag::SourceSpan at : written_at) {
    mir::Builder code_body(code.Body(), at);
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
  const mir::CompilationUnit refused =
      UnitWithNullOf(RealOf, diag::SourceSpan{}, kWrittenAt);
  diag::DiagnosticSink refusals;
  std::ignore = EmitCppUnit(refused, {}, refusals);
  ASSERT_EQ(refusals.Diagnostics().size(), kWrittenAt.size());
  for (const auto& [refusal, written_at] :
       std::views::zip(refusals.Diagnostics(), kWrittenAt)) {
    EXPECT_EQ(refusal.primary.kind, diag::DiagKind::kUnsupported)
        << refusal.primary.message;
    EXPECT_EQ(refusal.primary.span, diag::DiagSpan{written_at})
        << refusal.primary.message;
  }

  const mir::CompilationUnit written = UnitWithNullOf(
      [](mir::CompilationUnit& unit) {
        return unit.types.Intern(
            mir::Type{
                mir::UnmanagedRefType{.pointee = unit.builtins.void_type}});
      },
      diag::SourceSpan{}, kWrittenAt);
  diag::DiagnosticSink none;
  std::ignore = EmitCppUnit(written, {}, none);
  EXPECT_FALSE(none.HasErrors());
}

// A node lowered from no piece of source of its own is refused where the body
// holding it was declared.
TEST(CppBackendRefusal, ANodeOfNoPlaceIsRefusedWhereItsBodyWasDeclared) {
  constexpr diag::SourceSpan kDeclared{.start = 10, .end = 90};
  constexpr std::array<diag::SourceSpan, 1> kNowhere{};
  diag::DiagnosticSink refusals;
  std::ignore =
      EmitCppUnit(UnitWithNullOf(RealOf, kDeclared, kNowhere), {}, refusals);
  ASSERT_EQ(refusals.Diagnostics().size(), 1U);
  EXPECT_EQ(
      refusals.Diagnostics().front().primary.span, diag::DiagSpan{kDeclared});
}

}  // namespace
}  // namespace lyra::backend::cpp
