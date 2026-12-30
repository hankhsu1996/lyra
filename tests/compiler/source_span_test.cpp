// What the compiler lowers a design to says, at every layer, which piece of the
// source each part of it was lowered from, including what a rewrite between
// the layers rebuilt. The reports a later layer makes stand on it, and nothing
// in a design shows it otherwise, so it is read off the lowered form here.

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <fstream>
#include <gtest/gtest.h>
#include <iterator>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include <slang/diagnostics/Diagnostics.h>
#include <slang/diagnostics/TextDiagnosticClient.h>
#include <slang/driver/Driver.h>

#include "lyra/backend/llvm/type_operation_collector.hpp"
#include "lyra/compiler/compile.hpp"
#include "lyra/compiler/lower_design.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/lowering_policy.hpp"

namespace {

// Two statements on lines 5 and 6, the first one whose operands a rewrite
// takes into temporaries before the call that reads them.
constexpr std::string_view kTwoStatements = R"(
module Top;
  int a, b;
  function automatic int f(int x); return x + 1; endfunction
  initial begin
    a = f(1) + f(2);
    b = a;
  end
endmodule
)";

// A design element declared on line 2, a class on line 3 with a constructor on
// line 5 and a method on line 6, a function on line 9 that line 10 exports to
// C, a procedure on line 11, and a class a property of the class on line 16
// names before line 17 declares it, with the constructor the language gives
// it.
constexpr std::string_view kDeclarations = R"(
module Top;
  class C;
    int v = 1;
    function new(); v = 2; endfunction
    function int m(); return v; endfunction
  endclass
  int a;
  function automatic int f(int x); return x + 1; endfunction
  export "DPI-C" function f;
  initial begin
    static C c = new;
    a = f(c.m());
  end
  typedef class D;
  class E; D d; endclass
  class D; endclass
endmodule
)";

// An interface on line 2 leaving a function to the module connected to it,
// which defines it on line 7 (LRM 25.7), and a procedure on line 13 calling it.
constexpr std::string_view kExternDefinition = R"(
interface Bus;
  extern function int Get();
  modport provider(export Get);
endinterface
module Provider(Bus.provider b);
  function int b.Get(); return 7; endfunction
endmodule
module Top;
  Bus bus ();
  Provider p (bus.provider);
  int got;
  initial got = bus.Get();
endmodule
)";

// What `function` was lowered from: the lines its instructions and
// terminators start on, and each one of them that names no line.
struct LoweredFrom {
  std::set<std::uint32_t> lines;
  std::vector<std::string> at_no_line;
};

// A function of the lowered design, with the line its body stands on, or none
// where it names no line in the text, and what it was lowered from.
struct LoweredFunction {
  std::string name;
  std::optional<std::uint32_t> line;
  LoweredFrom from;
};

// `text` lowered to LIR, every function of every unit of it, each read where
// its unit's pieces of source are, which only that unit's lowering can say.
class LoweredDesign {
 public:
  explicit LoweredDesign(std::string_view text, std::string_view file_name)
      : file_name_(file_name) {
    const std::filesystem::path path =
        std::filesystem::temp_directory_path() / file_name;
    {
      std::ofstream out(path);
      out << text;
    }
    driver_->addStandardArgs();
    const std::string path_text = path.string();
    const std::vector<const char*> args{"lyra", path_text.c_str()};
    if (!driver_->parseCommandLine(
            static_cast<int>(args.size()), args.data())) {
      ADD_FAILURE() << "the command line was refused";
      return;
    }
    auto elaborated =
        lyra::compiler::RunFrontEnd(*driver_, slang::Diagnostics{});
    if (!elaborated.has_value()) {
      ADD_FAILURE() << driver_->textDiagClient->getString();
      return;
    }
    lyra::diag::DiagnosticSink sink;
    auto design = lyra::compiler::DeclareUnits(
        std::move(elaborated->compilation), lyra::support::LoweringPolicy{},
        sink, elaborated->sources);
    if (!design.has_value()) {
      ADD_FAILURE() << "the design was refused";
      return;
    }
    const auto executable = lyra::compiler::LowerToExecutable(
        *design, lyra::mir_transform::PassOptions{},
        lyra::backend::llvm_backend::TypeOperationCollectionOf, sink, 1,
        [&](const lyra::lir::CompilationUnit& unit,
            const lyra::source::PresumedLocs& positions,
            lyra::diag::DiagnosticSink&)
            -> std::optional<std::vector<LoweredFunction>> {
          std::vector<LoweredFunction> functions;
          for (const lyra::lir::FunctionId id : unit.functions.Ids()) {
            const lyra::lir::Function& function = unit.functions.Get(id);
            functions.push_back(
                LoweredFunction{
                    .name = unit.functions.Declaration(id).name,
                    .line = LineOf(positions, function.span),
                    .from = LoweredFromOf(function, positions)});
          }
          return functions;
        },
        [&](std::vector<LoweredFunction> functions) {
          std::ranges::move(functions, std::back_inserter(functions_));
        });
    if (!executable.has_value()) {
      ADD_FAILURE() << "the design was not lowered";
    }
  }

  [[nodiscard]] auto Functions() const -> const std::vector<LoweredFunction>& {
    return functions_;
  }

 private:
  // The line of `text` that `span` starts on, or none where it names no line
  // in `text` -- no span at all, or one in the text the tool supplies itself.
  [[nodiscard]] auto LineOf(
      const lyra::source::PresumedLocs& positions,
      lyra::source::SpanId span) const -> std::optional<std::uint32_t> {
    const std::optional<lyra::source::PresumedLoc> position =
        positions.PresumedLocOf(span);
    if (!position.has_value() ||
        std::filesystem::path(position->file).filename() != file_name_) {
      return std::nullopt;
    }
    return position->line;
  }

  [[nodiscard]] auto LoweredFromOf(
      const lyra::lir::Function& function,
      const lyra::source::PresumedLocs& positions) const -> LoweredFrom {
    LoweredFrom from;
    const auto record = [&](lyra::source::SpanId span, std::string what) {
      if (const std::optional<std::uint32_t> line = LineOf(positions, span)) {
        from.lines.insert(*line);
      } else {
        from.at_no_line.push_back(std::move(what));
      }
    };
    for (const lyra::lir::BlockId id : function.blocks.Ids()) {
      const lyra::lir::BasicBlock& block = function.blocks.Get(id);
      for (std::size_t i = 0; i < block.instrs.size(); ++i) {
        record(
            block.instrs[i].span,
            std::format(
                "block {} instruction {} (kind {})", id.value, i,
                block.instrs[i].data.index()));
      }
      record(
          block.terminator.span, std::format(
                                     "block {} terminator (kind {})", id.value,
                                     block.terminator.data.index()));
    }
    return from;
  }

  std::string file_name_;
  std::unique_ptr<slang::driver::Driver> driver_ =
      std::make_unique<slang::driver::Driver>();
  std::vector<LoweredFunction> functions_;
};

TEST(
    CompilerSourceSpanTest, AProcedureIsLoweredFromTheLinesItsStatementsAreOn) {
  const LoweredDesign design(kTwoStatements, "source_span_test.sv");
  ASSERT_FALSE(design.Functions().empty());

  // The procedure is the one function some of whose code was lowered from the
  // first statement's line.
  std::optional<LoweredFrom> procedure;
  for (const LoweredFunction& function : design.Functions()) {
    if (function.from.lines.contains(5)) {
      procedure = function.from;
    }
  }
  ASSERT_TRUE(procedure.has_value()) << "nothing was lowered from line 5";
  std::string at_no_line;
  for (const std::string& what : procedure->at_no_line) {
    at_no_line += "\n  " + what;
  }
  EXPECT_TRUE(procedure->at_no_line.empty()) << "named no line:" << at_no_line;
  EXPECT_TRUE(procedure->lines.contains(6));
  EXPECT_TRUE(std::ranges::all_of(procedure->lines, [](std::uint32_t line) {
    return line >= 4 && line <= 7;
  }));
}

// How many of the design's functions stand on each line of its text, with
// every function and where it stands, for a failure to show.
struct StandingOn {
  std::map<std::uint32_t, std::size_t> counts;
  std::string names;
};

auto StandingOf(const LoweredDesign& design) -> StandingOn {
  StandingOn standing;
  for (const LoweredFunction& function : design.Functions()) {
    if (function.line.has_value()) {
      ++standing.counts[*function.line];
    }
    standing.names += std::format(
        "\n  {} at {}", function.name,
        function.line.has_value() ? std::format("line {}", *function.line)
                                  : "no line");
  }
  return standing;
}

// Every function lowered for something the source declares stands where it is
// declared -- the design element's own bodies at the design element, the
// class's at the class, a constructor, a subroutine, the C entry an export
// adds to it, and a procedure at its own -- so a failure in it that no
// narrower piece locates is reported there. Each line is
// held to how many functions stand on it, so one standing nowhere, or at the
// wrong declaration, moves a count.
TEST(
    CompilerSourceSpanTest, AFunctionStandsWhereWhatItWasLoweredForIsDeclared) {
  const LoweredDesign design(kDeclarations, "declared_at_test.sv");
  ASSERT_FALSE(design.Functions().empty());
  const StandingOn standing = StandingOf(design);
  EXPECT_EQ(
      standing.counts,
      (std::map<std::uint32_t, std::size_t>{
          {2, 5}, {3, 8}, {5, 1}, {6, 2}, {9, 4}, {11, 1}, {16, 9}, {17, 9}}))
      << standing.names;
}

// What a module hands an interface for a function it defines through its port
// -- the object made on the defining instance and the call into the definition
// -- stands where that definition is.
TEST(
    CompilerSourceSpanTest,
    WhatAModuleHandsAnInterfaceStandsWhereItsDefinitionIs) {
  const LoweredDesign design(kExternDefinition, "extern_definition_test.sv");
  ASSERT_FALSE(design.Functions().empty());
  const StandingOn standing = StandingOf(design);
  EXPECT_EQ(standing.counts.contains(7) ? standing.counts.at(7) : 0, 5)
      << standing.names;
}

}  // namespace
