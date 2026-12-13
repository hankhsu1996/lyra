// What the compiler lowers a design to says, at every layer, which piece of the
// source each part of it was lowered from, including what a rewrite between
// the layers rebuilt. The reports a later layer makes stand on it, and nothing
// in a design shows it otherwise, so it is read off the lowered form here.

#include "lyra/diag/source_span.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <filesystem>
#include <format>
#include <fstream>
#include <gtest/gtest.h>
#include <map>
#include <memory>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include <slang/driver/Driver.h>

#include "lyra/backend/llvm/type_operation_collector.hpp"
#include "lyra/compiler/compile.hpp"
#include "lyra/compiler/lower_design.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/diag/source_manager.hpp"
#include "lyra/frontend/slang_source_manager.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/mir_transform/pass.hpp"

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

// `text` lowered to LIR, every unit of it, with what reads its pieces of
// source.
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
    lyra::compiler::FrontEndResult front =
        lyra::compiler::RunFrontEnd(*driver_);
    if (!front.elaborated.has_value()) {
      ADD_FAILURE() << front.diagnostics;
      return;
    }
    sources_.emplace(driver_->sourceManager);
    lyra::diag::DiagnosticSink sink;
    auto design = lyra::compiler::DeclareUnits(
        std::move(front.elaborated->compilation),
        lyra::support::LoweringPolicy{}, sink, front.elaborated->diag_sources);
    if (!design.has_value()) {
      ADD_FAILURE() << "the design was refused";
      return;
    }
    const auto executable = lyra::compiler::LowerToExecutable(
        *design, lyra::mir_transform::PassOptions{},
        lyra::backend::llvm_backend::TypeOperationCollectionOf, sink, 1,
        [](lyra::lir::CompilationUnit unit, lyra::diag::DiagnosticSink&)
            -> std::optional<lyra::lir::CompilationUnit> { return unit; },
        [&](lyra::lir::CompilationUnit unit) {
          units_.push_back(std::move(unit));
        });
    if (!executable.has_value()) {
      ADD_FAILURE() << "the design was not lowered";
    }
  }

  [[nodiscard]] auto Units() const
      -> const std::vector<lyra::lir::CompilationUnit>& {
    return units_;
  }

  // The line of `text` that `span` starts on, or none where it names no place
  // in `text` -- no place at all, or one in the text the tool supplies itself.
  [[nodiscard]] auto LineOf(lyra::diag::SourceSpan span) const
      -> std::optional<std::uint32_t> {
    const std::optional<lyra::diag::SourcePosition> position =
        sources_->PositionOf(span);
    if (!position.has_value() ||
        std::filesystem::path(position->file).filename() != file_name_) {
      return std::nullopt;
    }
    return position->line;
  }

 private:
  std::string file_name_;
  std::unique_ptr<slang::driver::Driver> driver_ =
      std::make_unique<slang::driver::Driver>();
  std::optional<lyra::frontend::SlangSourceManager> sources_;
  std::vector<lyra::lir::CompilationUnit> units_;
};

// What `function` was lowered from: the lines its instructions and
// terminators start on, and each one of them that names no place.
struct LoweredFrom {
  std::set<std::uint32_t> lines;
  std::vector<std::string> unplaced;
};

auto LoweredFromOf(
    const lyra::lir::Function& function, const LoweredDesign& design)
    -> LoweredFrom {
  LoweredFrom from;
  const auto place = [&](lyra::diag::SourceSpan span, std::string what) {
    if (const std::optional<std::uint32_t> line = design.LineOf(span)) {
      from.lines.insert(*line);
    } else {
      from.unplaced.push_back(std::move(what));
    }
  };
  for (std::size_t b = 0; b < function.blocks.size(); ++b) {
    const lyra::lir::BasicBlock& block = function.blocks[b];
    for (std::size_t i = 0; i < block.instrs.size(); ++i) {
      place(
          block.instrs[i].span, std::format(
                                    "block {} instruction {} (kind {})", b, i,
                                    block.instrs[i].data.index()));
    }
    place(
        block.terminator.span,
        std::format(
            "block {} terminator (kind {})", b, block.terminator.data.index()));
  }
  return from;
}

TEST(
    CompilerSourceSpanTest, AProcedureIsLoweredFromTheLinesItsStatementsAreOn) {
  const LoweredDesign design(kTwoStatements, "source_span_test.sv");
  ASSERT_FALSE(design.Units().empty());

  // The procedure is the one function some of whose code was lowered from the
  // first statement's line.
  std::optional<LoweredFrom> procedure;
  for (const lyra::lir::CompilationUnit& unit : design.Units()) {
    for (const lyra::lir::Function& function : unit.functions) {
      LoweredFrom from = LoweredFromOf(function, design);
      if (from.lines.contains(5)) {
        procedure = std::move(from);
      }
    }
  }
  ASSERT_TRUE(procedure.has_value()) << "nothing was lowered from line 5";
  std::string unplaced;
  for (const std::string& what : procedure->unplaced) {
    unplaced += "\n  " + what;
  }
  EXPECT_TRUE(procedure->unplaced.empty()) << "named no place:" << unplaced;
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
  for (const lyra::lir::CompilationUnit& unit : design.Units()) {
    for (const lyra::lir::Function& function : unit.functions) {
      const std::optional<std::uint32_t> line = design.LineOf(function.span);
      if (line.has_value()) {
        ++standing.counts[*line];
      }
      standing.names += std::format(
          "\n  {} at {}", function.name,
          line.has_value() ? std::format("line {}", *line) : "no place");
    }
  }
  return standing;
}

// Every function lowered for something the source declares stands where it is
// declared -- the design element's own bodies at the design element, the
// class's at the class, a constructor, a subroutine, the C entry an export
// adds to it, and a procedure and what it states it writes at theirs -- so a
// failure in it that no narrower piece places is reported there. Each line is
// held to how many functions stand on it, so one standing nowhere, or at the
// wrong declaration, moves a count.
TEST(
    CompilerSourceSpanTest, AFunctionStandsWhereWhatItWasLoweredForIsDeclared) {
  const LoweredDesign design(kDeclarations, "declared_at_test.sv");
  ASSERT_FALSE(design.Units().empty());
  const StandingOn standing = StandingOf(design);
  EXPECT_EQ(
      standing.counts,
      (std::map<std::uint32_t, std::size_t>{
          {2, 5}, {3, 7}, {5, 1}, {6, 2}, {9, 4}, {11, 2}, {16, 8}, {17, 8}}))
      << standing.names;
}

// What a module hands an interface for a function it defines through its port
// -- the object made on the defining instance and the call into the definition
// -- stands where that definition is.
TEST(
    CompilerSourceSpanTest,
    WhatAModuleHandsAnInterfaceStandsWhereItsDefinitionIs) {
  const LoweredDesign design(kExternDefinition, "extern_definition_test.sv");
  ASSERT_FALSE(design.Units().empty());
  const StandingOn standing = StandingOf(design);
  EXPECT_EQ(standing.counts.contains(7) ? standing.counts.at(7) : 0, 5)
      << standing.names;
}

}  // namespace
