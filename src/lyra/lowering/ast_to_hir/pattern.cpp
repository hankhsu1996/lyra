#include "lyra/lowering/ast_to_hir/pattern.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include <slang/ast/Patterns.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/pattern_id.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// A pattern one level in is matched against a member, whose type is the one
// its declaration states.
template <ExprLowerer Lowerer>
auto AddMemberPattern(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Pattern& pattern,
    const slang::ast::Type& member_type) -> diag::Result<hir::PatternId> {
  auto subject = lowerer.Owner().InternType(
      member_type, frontend::SpanOf(pattern.sourceRange));
  if (!subject) return std::unexpected(std::move(subject.error()));
  return AddPattern(lowerer, frame, pattern, *subject);
}

template <ExprLowerer Lowerer>
auto LowerPatternData(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Pattern& pattern)
    -> diag::Result<hir::PatternData> {
  switch (pattern.kind) {
    case slang::ast::PatternKind::Invalid:
      return diag::Fail(
          frame.InternSpan(frontend::SpanOf(pattern.sourceRange)),
          diag::DiagCode::kErrorInvalidFrontendSemantics,
          "this pattern has no behaviour to simulate");

    case slang::ast::PatternKind::Wildcard:
      return hir::WildcardPattern{};

    case slang::ast::PatternKind::Constant: {
      const auto& c = pattern.as<slang::ast::ConstantPattern>();
      auto value_or = lowerer.LowerExpr(c.expr, frame);
      if (!value_or) return std::unexpected(std::move(value_or.error()));
      return hir::ConstantPattern{
          .value = frame.Exprs().Add(*std::move(value_or))};
    }

    case slang::ast::PatternKind::Variable: {
      const auto& v = pattern.as<slang::ast::VariablePattern>();
      return hir::VariablePattern{.name = std::string{v.variable.name}};
    }

    case slang::ast::PatternKind::Tagged: {
      const auto& t = pattern.as<slang::ast::TaggedPattern>();
      const auto& field = t.member;
      std::optional<hir::PatternId> payload;
      if (t.valuePattern != nullptr) {
        auto inner_or =
            AddMemberPattern(lowerer, frame, *t.valuePattern, field.getType());
        if (!inner_or) return std::unexpected(std::move(inner_or.error()));
        payload = *inner_or;
      }
      return hir::TaggedPattern{
          .member_index = base::ComponentIndex{static_cast<std::uint32_t>(
              field.fieldIndex)},
          .value_pattern = payload};
    }

    case slang::ast::PatternKind::Structure: {
      const auto& s = pattern.as<slang::ast::StructurePattern>();
      std::vector<std::pair<std::size_t, hir::PatternId>> fields;
      fields.reserve(s.patterns.size());
      for (const auto& fp : s.patterns) {
        auto sub_or =
            AddMemberPattern(lowerer, frame, *fp.pattern, fp.field->getType());
        if (!sub_or) return std::unexpected(std::move(sub_or.error()));
        fields.emplace_back(fp.field->fieldIndex, *sub_or);
      }
      return hir::StructurePattern{.field_patterns = std::move(fields)};
    }
  }
  throw InternalError("LowerPatternData: unknown slang PatternKind");
}

}  // namespace

template <ExprLowerer Lowerer>
auto AddPattern(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Pattern& pattern,
    hir::TypeId subject) -> diag::Result<hir::PatternId> {
  const source::SpanId span =
      frame.InternSpan(frontend::SpanOf(pattern.sourceRange));
  const diag::FailureContext at(span);
  auto data = LowerPatternData(lowerer, frame, pattern);
  if (!data) return std::unexpected(std::move(data.error()));
  const hir::PatternId id = frame.Patterns().Add(
      hir::Pattern{
          .data = *std::move(data), .subject_type = subject, .span = span});
  if (pattern.kind == slang::ast::PatternKind::Variable) {
    lowerer.Owner().MapPatternVar(
        pattern.as<slang::ast::VariablePattern>().variable, id);
  }
  return id;
}

template auto AddPattern(
    ProcessLowerer&, WalkFrame, const slang::ast::Pattern&, hir::TypeId)
    -> diag::Result<hir::PatternId>;
template auto AddPattern(
    StructuralScopeLowerer&, WalkFrame, const slang::ast::Pattern&, hir::TypeId)
    -> diag::Result<hir::PatternId>;

}  // namespace lyra::lowering::ast_to_hir
