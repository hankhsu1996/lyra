#pragma once

#include <cstdint>
#include <map>
#include <memory>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/hir/param_direction.hpp"
#include "lyra/support/access_summary.hpp"

namespace slang::analysis {
class AnalysisContext;
class AnalysisManager;
}  // namespace slang::analysis

namespace slang::ast {
class CallExpression;
class Expression;
class ProceduralBlockSymbol;
class Statement;
class SubroutineSymbol;
class Symbol;
class TimingControl;
class Type;
class ValueSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// How a part of a value of some type can be stated to a wait or taken out of
// one: as bits of an integral value, an enumeration's among them (LRM 6.19), in
// the numbering every layer shares; as the select the source wrote, where the
// value is an unpacked array of any kind, an unpacked structure or a string,
// each of whose elements, members and characters a constant select names (LRM
// 11.5.3); or not at all, the value being read and written whole -- a real,
// which has no parts, and an unpacked union, whose members are one storage
// (LRM 7.3).
enum class PartAddressing : std::uint8_t { kBits, kSelects, kWholeOnly };

[[nodiscard]] auto PartAddressingOf(const slang::ast::Type& type)
    -> PartAddressing;

// All of the symbol: what an access to a value with no statable parts is, and
// what an access is taken for where the part it reached cannot be stated.
struct WholePart {};

// The parts the source's own selects name: the longest static prefixes (LRM
// 11.5.3) of the symbol in the analyzed node, as the source wrote them. Where
// an index in one is a value each construction of the body is given, the
// prefix says which part each construction reaches, and where it lands is
// answered where the prefix is evaluated.
struct SelectedParts {
  std::vector<const slang::ast::Expression*> prefixes;
};

using StatedPart = std::variant<WholePart, SelectedParts>;

// One part of a declaration a text reads or writes: which symbol, which part
// of it, and the names the analyzed text reaches it by.
//
// The symbol says where the access landed in the instance that was analyzed,
// which is not always where the same text lands in another instance: a name
// through an interface port reaches whatever that port is bound to (LRM 25.3),
// and a name leaving the instance reaches whatever stands where it lands (LRM
// 23.8). So the names are kept beside it, as the expression each one starts
// at, for whoever states the access for every instance at once. Empty where
// the access was put together without a text to take them from.
struct AccessedPart {
  const slang::ast::ValueSymbol* symbol = nullptr;
  StatedPart part;
  std::vector<const slang::ast::Expression*> reached_by;
};

// The parts a node writes whose writes land alike and reach alike.
struct WriteGroup {
  support::WriteLands lands{};
  support::WriteReach reach{};
  std::vector<AccessedPart> parts;
};

// A call of a subroutine a node makes, and whether it stands in an immediate
// assertion's action, which adds nothing to an `always_comb`'s list (LRM
// 9.2.2.2.1).
struct CallMade {
  const slang::ast::CallExpression* call = nullptr;
  bool in_action = false;
};

// What a node reads and what it writes, from outside itself, each stated the
// same way because what consumes a write is a comparison against a read. The
// writes come in one group for each way a write can land and reach. `calls` are
// the subroutines whose own accesses come beside these, each call once.
struct NodeAccesses {
  std::vector<AccessedPart> reads;
  std::vector<WriteGroup> writes;
  std::vector<CallMade> calls;
};

// Every variable `function` declares that a call of it does not bring into
// being -- a static one, in its own scope or a block inside it, a static
// formal among them -- each whole, whether or not its text names it. An
// implicit list excludes each (LRM 9.2.2.2.1 a); a wait on what a call of the
// function answers is told none of them, and watches what its text reads.
[[nodiscard]] auto StaticsDeclaredIn(
    const slang::ast::SubroutineSymbol& function) -> std::vector<AccessedPart>;

// The same for an `always_comb` / `always_latch` procedure: every static
// variable a block of its body declares, which its implicit list excludes
// however a name reaches it, a function the procedure calls included.
[[nodiscard]] auto StaticsDeclaredIn(
    const slang::ast::ProceduralBlockSymbol& procedure)
    -> std::vector<AccessedPart>;

// Reports the state an `slang::ast::Expression`, a `slang::ast::Statement`, a
// subroutine's body, or a procedure's own text reads -- and, for the last two,
// writes -- from outside itself: what exists before the node runs, which is
// everything declared outside it and every static variable declared inside
// (LRM 6.21). What the node brings into being itself -- an automatic it
// declares, a subroutine's formals and result, an array method's iterator, a
// pattern's binding -- holds, while the node runs, only what the node or the
// call entering it put there, so an access to one is no access to state. Every
// caller asks this one question; none of them wants the node's own variables.
//
// A read counts wherever the text has it (LRM 9.2.2.2.1, 9.4.2.2). A condition
// a parameter or a generate index happens to settle rules none out, so every
// construction of one body reads alike and wakes on what the standard lists.
//
// `containing_symbol` gives the scope a selector is evaluated in to tell
// whether it is a constant expression, so any symbol whose parent scope covers
// the analyzed node serves. The choice does not change the returned read set;
// pass whatever symbol the caller already has on hand to wrap the node (a
// `ProceduralBlock` for waits inside a procedure, a `ContinuousAssignSymbol`
// for an `assign` rhs, and so on).
//
// What is found of a node is kept, so asking of it again is free, for as long
// as the analyzer lives. Each lowering owns one, as rustc keeps the results of
// type checking per body, so what is found goes with the lowering that asked
// for it.
class SensitivityAnalyzer {
 public:
  SensitivityAnalyzer();
  ~SensitivityAnalyzer();

  SensitivityAnalyzer(const SensitivityAnalyzer&) = delete;
  auto operator=(const SensitivityAnalyzer&) -> SensitivityAnalyzer& = delete;
  SensitivityAnalyzer(SensitivityAnalyzer&&) noexcept;
  auto operator=(SensitivityAnalyzer&&) noexcept -> SensitivityAnalyzer&;

  [[nodiscard]] auto AnalyzeReads(
      const slang::ast::Expression& expr,
      const slang::ast::Symbol& containing_symbol)
      -> const std::vector<AccessedPart>&;

  // What `expr` reads and writes, a method or a call it makes passing a place
  // to be written included.
  [[nodiscard]] auto AnalyzeAccesses(
      const slang::ast::Expression& expr,
      const slang::ast::Symbol& containing_symbol) -> const NodeAccesses&;

  // What a call does to `actual` where it binds it to a formal of `direction`
  // (LRM 13.5): reads what an input or a `const ref` is handed, writes the
  // place an `output` names, and reads and writes the one an `inout` or a `ref`
  // names.
  [[nodiscard]] auto AnalyzeActualAccesses(
      const slang::ast::Expression& actual,
      const slang::ast::Symbol& containing_symbol,
      hir::ParamDirection direction) -> const NodeAccesses&;

  // What resumes the statement an `@*` governs: what it reads, and what it
  // hands an `output` formal, since the clause leaves out only what appears as
  // the target of an assignment and names what appears in a subroutine call
  // among what it includes (LRM 9.4.2.2), an immediate assertion's action
  // block with the rest; less the variables it uses only to control its `for`
  // loops.
  //
  // The clause lists every identifier the statement reads, and such a variable
  // is read by its loop's condition. Two procedures under `@*` that each run a
  // loop over one variable declared outside both then resume each other on
  // every write of it and never stop, which RTL written before a loop could
  // declare its own variable commonly holds. Its value on entry reaches nothing
  // the statement computes, because the loop assigns it first, so leaving it
  // out changes no value a design that settles computes; it changes how often
  // the statement runs, and whether such a pair settles at all.
  [[nodiscard]] auto AnalyzeImplicitEventList(
      const slang::ast::Statement& stmt,
      const slang::ast::Symbol& containing_symbol)
      -> const std::vector<AccessedPart>&;

  // The state `subroutine`'s body reads and writes from outside a call of it.
  [[nodiscard]] auto AnalyzeAccesses(
      const slang::ast::SubroutineSymbol& subroutine) -> const NodeAccesses&;

  // What an `always_comb` / `always_latch` procedure's own text reads and
  // writes (LRM 9.2.2.2.1, 9.2.2.3), entering no function it calls. A static
  // variable it declares is read like any other here and excluded beside what
  // every function it calls reads (9.2.2.2.1 a).
  [[nodiscard]] auto AnalyzeProcedureText(
      const slang::ast::ProceduralBlockSymbol& proc) -> const NodeAccesses&;

  // The clocking event a sampled value function written in this procedure
  // counts ticks of when it names none itself: the clock the procedure settles
  // (LRM 16.14.6), and otherwise the enclosing scope's default clocking (LRM
  // 14.12). Those are the two of LRM 16.9.3's five ordered rules that reach a
  // call outside an assertion, and the front end applies both -- so this
  // reports the answer rather than the inputs to it, and nothing below repeats
  // the rule. Absent where neither yields a clock, which is what makes a call
  // naming no event of its own the error the standard requires.
  //
  // The result points into the AST, so it outlives the analysis that found it.
  [[nodiscard]] auto AnalyzeProcedureClock(
      const slang::ast::ProceduralBlockSymbol& proc)
      -> const slang::ast::TimingControl*;

 private:
  std::unique_ptr<slang::analysis::AnalysisManager> manager_;
  std::unique_ptr<slang::analysis::AnalysisContext> context_;
  std::unordered_map<const slang::ast::Expression*, NodeAccesses>
      expression_cache_;
  std::map<
      std::pair<const slang::ast::Expression*, hir::ParamDirection>,
      NodeAccesses>
      actual_cache_;
  std::unordered_map<const slang::ast::Statement*, std::vector<AccessedPart>>
      statement_cache_;
  std::unordered_map<const slang::ast::SubroutineSymbol*, NodeAccesses>
      subroutine_cache_;
  std::unordered_map<const slang::ast::ProceduralBlockSymbol*, NodeAccesses>
      procedure_text_cache_;
  std::unordered_map<
      const slang::ast::ProceduralBlockSymbol*,
      const slang::ast::TimingControl*>
      procedure_clock_cache_;
};

}  // namespace lyra::lowering::ast_to_hir
