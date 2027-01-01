#pragma once

#include <expected>
#include <optional>
#include <set>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/demanded_reads.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;

// Lowers the body of a process as the function saying which of its reads what
// the body leaves behind rests on: the body again, with every store to a
// variable of the design a question instead. Where each such variable holds
// what the body would store in it, running the body again changes nothing until
// something one of those stores rests on moves. A variable the body declares
// starts afresh each time it runs, so it is written here as it is there, with
// the set of what its value rests on kept beside it.
//
//   if (en) q = d;      q != d in here -> every read
//                       en holds       -> d
//                       otherwise      -> en
class DemandedBody {
 public:
  // The statement `from` of the body `process` lowers, a process waiting on
  // `listed`, or why the process waits on every one of them throughout.
  static auto Of(
      ProcessLowerer& process, std::vector<ListedRead> listed,
      const hir::AccessSummary& summary, hir::StmtId from)
      -> std::expected<DemandedBody, support::WaitsOnEveryInput>;

  // Appends the statement to `frame`'s block, its answer added to the set
  // `answer` holds.
  [[nodiscard]] auto Append(const WalkFrame& frame, mir::LocalId answer)
      -> diag::Result<void>;

  // One statement of it.
  [[nodiscard]] auto LowerStmt(const hir::Stmt& stmt, const WalkFrame& frame)
      -> diag::Result<mir::Stmt>;

 private:
  DemandedBody(
      ProcessLowerer& process, std::vector<ListedRead> listed,
      const hir::AccessSummary& summary, hir::StmtId from);

  // Why some statement of `stmt` has no reading here, none where each has one,
  // noting on the way what `leaves_any_out_` and `sets_a_variable_` say.
  using Unread = std::optional<support::WaitsOnEveryInput>;
  auto WhyUnread(hir::StmtId stmt) -> Unread;
  auto WhyAssignmentUnread(hir::ExprId expr) -> Unread;
  auto WhyConditionsUnread(const std::vector<hir::ConditionClause>& conditions)
      -> Unread;
  auto WhyValueUnread(hir::ExprId expr) -> Unread;

  [[nodiscard]] auto LowerAssignment(
      const hir::ExprStmt& stmt, const WalkFrame& frame)
      -> diag::Result<mir::Stmt>;
  [[nodiscard]] auto LowerIf(const hir::IfStmt& stmt, const WalkFrame& frame)
      -> diag::Result<mir::Stmt>;
  [[nodiscard]] auto LowerCase(
      const hir::CaseStmt& stmt, const WalkFrame& frame)
      -> diag::Result<mir::Stmt>;
  [[nodiscard]] auto LowerDeclaration(
      const hir::VarDeclStmt& stmt, const WalkFrame& frame)
      -> diag::Result<mir::Stmt>;

  [[nodiscard]] auto AddConditions(
      const std::vector<hir::ConditionClause>& conditions,
      const WalkFrame& frame) -> diag::Result<void>;

  ProcessLowerer* process_;
  DemandedReads reads_;
  hir::StmtId from_;
  // Whether some operator or branch of the body may leave a read out.
  bool leaves_any_out_ = false;
  // The branches that write a variable the body declares, and so leave a
  // different value in it from the one it starts at.
  std::set<hir::StmtId> sets_a_variable_;
  std::optional<mir::LocalId> answer_;
};

}  // namespace lyra::lowering::hir_to_mir
