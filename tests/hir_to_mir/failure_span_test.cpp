// A failure of the compiler's own at one declaration of a design is reported
// where that declaration is written, by the check of HIR and by the lowering to
// MIR alike. No design makes the compiler break an invariant on request, so
// each case lowers a design to HIR, leaves one of its declarations, or a tree
// one holds, naming something the unit does not hold, and hands that to both.
// Neither can place what HIR does not, so where HIR places each is asked here
// too.

#include <array>
#include <cstddef>
#include <cstdint>
#include <exception>
#include <functional>
#include <gtest/gtest.h>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/registry.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/compiler/compile.hpp"
#include "lyra/compiler/lower_design.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/class_decl.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/continuous_assign.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/gate_instance.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/hir/verify.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/lowering_policy.hpp"
#include "lyra/support/process_hints.hpp"
#include "tests/elaborated_text.hpp"

namespace lyra::lowering::hir_to_mir {
namespace {

// An id no arena here reaches.
constexpr std::uint32_t kMissing = 99999;

// The unit the module or package `name` of `source` is compiled to.
auto UnitOf(std::string_view source, std::string_view name)
    -> std::optional<hir::Lowering> {
  diag::DiagnosticSink sink;
  test::ElaboratedText text = test::ElaborateText(source);
  if (!text.elaborated.has_value()) return std::nullopt;
  auto design = compiler::DeclareUnits(
      std::move(text.elaborated->compilation), support::LoweringPolicy{}, sink,
      text.elaborated->sources);
  if (!design.has_value()) return std::nullopt;
  std::optional<hir::Lowering> found;
  compiler::LowerToHir(
      *design, sink, 1,
      [](const hir::Lowering& lowered, const source::PresumedLocs&,
         diag::DiagnosticSink&) { return std::optional(lowered); },
      [&](hir::Lowering lowered) {
        if (lowered.body.source_name == name) found = std::move(lowered);
      });
  EXPECT_FALSE(sink.HasErrors());
  return found;
}

// Each element of `arena` as `edit` leaves it.
template <typename Arena>
void EditEach(Arena& arena, const auto& edit) {
  Arena edited;
  for (auto element : arena) {
    edit(element);
    edited.Add(std::move(element));
  }
  arena = std::move(edited);
}

template <typename T, typename Id>
void EditEach(base::Registry<T, Id>& registry, const auto& edit) {
  registry = std::move(registry).TransformValues([&](Id, T element) {
    edit(element);
    return element;
  });
}

template <typename Id, typename T>
void EditEach(base::Translation<Id, T>& answers, const auto& edit) {
  base::Translation<Id, T> edited(answers.size());
  for (T answer : answers) {
    edit(answer);
    edited.Append(std::move(answer));
  }
  answers = std::move(edited);
}

// Breaks one declaration of a unit and answers where it is written.
using Break = std::function<source::SpanId(hir::CompilationUnit&)>;

struct DeclarationKind {
  std::string_view name;
  std::string_view source;
  Break breaks;
};

// What `work` reports of `lowered` where it breaks on it.
auto ReportOf(const hir::Lowering& lowered, const auto& work)
    -> std::optional<diag::Diagnostic> {
  try {
    work(lowered);
  } catch (const std::exception& failure) {
    return diag::InternalFailure(failure);
  }
  return std::nullopt;
}

void Check(const hir::Lowering& lowered) {
  hir::Verify(lowered.body, lowered.construction);
}

void LowerToMir(const hir::Lowering& lowered) {
  diag::DiagnosticSink sink;
  UnitLowerer lowerer(
      lowered.body, support::CombinationalUpdates::kPerChange,
      support::ProcessHints::Every(), sink);
  if (hir::RootsAnObject(lowered.body.definition)) {
    std::ignore = lowerer.RunObjectRoot();
  } else {
    std::ignore = lowerer.RunNamespace();
  }
}

auto EveryDeclarationKind() -> std::vector<DeclarationKind> {
  std::vector<DeclarationKind> kinds;
  kinds.push_back(
      {.name = "continuous assignment",
       .source = "module U; int a; int y; assign y = a; endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.continuous_assigns,
             [&](hir::ContinuousAssign& assign) {
               assign.rhs = hir::ExprId{kMissing};
               written = assign.span;
             });
         return written;
       }});
  kinds.push_back(
      {.name = "gate",
       .source = "module U; wire a; wire y; bufif1 g (y, a, 1'b1); endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(unit.root_scope.gate_instances, [&](hir::GateInstance& gate) {
           std::get<hir::EnableGate>(gate.kind).data = hir::ExprId{kMissing};
           written = gate.span;
         });
         return written;
       }});
  kinds.push_back(
      {.name = "net alias",
       .source = "module U; wire a; wire y; alias a = y; endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         hir::NetJoin& join = unit.root_scope.net_joins.at(0);
         join.sides.at(0).at(0) = hir::ExprId{kMissing};
         return join.span;
       }});
  kinds.push_back(
      {.name = "port connection",
       .source = "module Leaf(input int i); endmodule\n"
                 "module U; int a; Leaf leaf (.i(a)); endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.port_connections,
             [&](hir::PortConnection& connection) {
               std::get<hir::DataPortConnection>(connection.kind).peer =
                   hir::ExprId{kMissing};
               written = connection.span;
             });
         return written;
       }});
  kinds.push_back(
      {.name = "clocking block",
       .source = "module U; logic clk; logic a;\n"
                 "clocking cb @(posedge clk); input a; endclocking\n"
                 "endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.clocking_blocks,
             [&](hir::ClockingBlockDecl& clocking) {
               std::get<hir::ValueChange>(
                   clocking.event.entries.at(0).occurrence)
                   .signal = hir::ExprId{kMissing};
               written = clocking.span;
             });
         return written;
       }});
  kinds.push_back(
      {.name = "clocking variable",
       .source = "module U; logic clk; logic a;\n"
                 "clocking cb @(posedge clk); input a; endclocking\n"
                 "endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.clocking_blocks,
             [&](hir::ClockingBlockDecl& clocking) {
               EditEach(clocking.clockvars, [&](hir::Clockvar& clockvar) {
                 clockvar.signal = hir::ExprId{kMissing};
                 written = clockvar.span;
               });
             });
         return written;
       }});
  constexpr std::string_view kAsserts =
      "module U; logic clk; logic a; logic b;\n"
      "assert property (@(posedge clk) a ##1 b |-> a);\n"
      "endmodule\n";
  kinds.push_back(
      {.name = "concurrent assertion",
       .source = kAsserts,
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.concurrent_assertions,
             [&](hir::ConcurrentAssertionDecl& declared) {
               std::get<hir::ConcurrentAssertStmt>(declared.assertion)
                   .spec.body = hir::PropertyExprId{kMissing};
               written = declared.span;
             });
         return written;
       }});
  kinds.push_back(
      {.name = "property",
       .source = kAsserts,
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.concurrent_assertions,
             [&](hir::ConcurrentAssertionDecl& declared) {
               EditEach(
                   declared.action.property_exprs,
                   [&](hir::PropertyExpr& property) {
                     if (auto* implication =
                             std::get_if<hir::PropertyImplication>(
                                 &property.data)) {
                       implication->antecedent = hir::SequenceExprId{kMissing};
                       written = property.span;
                     }
                   });
             });
         return written;
       }});
  kinds.push_back(
      {.name = "sequence",
       .source = kAsserts,
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.concurrent_assertions,
             [&](hir::ConcurrentAssertionDecl& declared) {
               EditEach(
                   declared.action.sequence_exprs,
                   [&](hir::SequenceExpr& sequence) {
                     if (auto* delay =
                             std::get_if<hir::SequenceDelay>(&sequence.data)) {
                       delay->tail = hir::SequenceExprId{kMissing};
                       written = sequence.span;
                     }
                   });
             });
         return written;
       }});
  const Break subroutine = [](hir::CompilationUnit& unit) {
    source::SpanId written;
    EditEach(
        unit.root_scope.structural_subroutines,
        [&](hir::SubroutineDecl& declared) {
          declared.root_stmt = hir::StmtId{kMissing};
          written = declared.span;
        });
    return written;
  };
  kinds.push_back(
      {.name = "function of a module",
       .source = "module U; int y;\n"
                 "function void f(); y = 1; endfunction\n"
                 "initial f(); endmodule\n",
       .breaks = subroutine});
  kinds.push_back(
      {.name = "function of a package",
       .source = "package U; int y;\n"
                 "function void f(); y = 1; endfunction\n"
                 "endpackage\n"
                 "module Top; initial U::f(); endmodule\n",
       .breaks = subroutine});
  constexpr std::string_view kExtends =
      "module U;\n"
      "class B; function new(int i); endfunction endclass\n"
      "class C extends B(1); int x = 2;\n"
      "  function void f(); x = 1; endfunction\n"
      "endclass\n"
      "C c; endmodule\n";
  // Breaks what `edit` breaks of the class written last, and answers what it
  // answers.
  const auto of_the_class = [](const auto& edit) -> Break {
    return [edit](hir::CompilationUnit& unit) {
      source::SpanId written;
      EditEach(
          unit.root_scope.replicated_classes,
          [&](hir::ReplicatedClass& replicated) {
            if (const std::optional<source::SpanId> broken =
                    edit(replicated.code)) {
              written = *broken;
            }
          });
      return written;
    };
  };
  // A property's initializer is written in the class and runs as part of the
  // constructor, which is written apart from it.
  constexpr std::string_view kConstructs =
      "module U;\n"
      "class C; int x = 2;\n"
      "  function new(); x = 1; endfunction\n"
      "endclass\n"
      "C c; endmodule\n";
  kinds.push_back(
      {.name = "class",
       .source = kConstructs,
       .breaks = of_the_class(
           [](hir::ClassDecl& code) -> std::optional<source::SpanId> {
             code.field_inits.at(0).value = hir::ExprId{kMissing};
             return code.span;
           })});
  kinds.push_back(
      {.name = "call of a base's constructor",
       .source = kExtends,
       .breaks = of_the_class(
           [](hir::ClassDecl& code) -> std::optional<source::SpanId> {
             if (code.base_call.arguments.empty()) return std::nullopt;
             code.base_call.arguments.at(0) = hir::ExprId{kMissing};
             return code.base_call.span;
           })});
  kinds.push_back(
      {.name = "constructor",
       .source = kConstructs,
       .breaks = of_the_class(
           [](hir::ClassDecl& code) -> std::optional<source::SpanId> {
             code.constructor.root_stmt = hir::StmtId{kMissing};
             return code.constructor.span;
           })});
  kinds.push_back(
      {.name = "method",
       .source = kExtends,
       .breaks = of_the_class(
           [](hir::ClassDecl& code) -> std::optional<source::SpanId> {
             if (code.field_inits.empty()) return std::nullopt;
             source::SpanId written;
             EditEach(code.methods, [&](hir::SubroutineDecl& method) {
               method.root_stmt = hir::StmtId{kMissing};
               written = method.span;
             });
             return written;
           })});
  kinds.push_back(
      {.name = "constraint",
       .source = "module U;\n"
                 "class C; rand int x; constraint c { x > 1; } endclass\n"
                 "C c; endmodule\n",
       .breaks = of_the_class(
           [](hir::ClassDecl& code) -> std::optional<source::SpanId> {
             source::SpanId written;
             EditEach(code.methods, [&](hir::SubroutineDecl& block) {
               EditEach(
                   block.body.code.constraints,
                   [&](hir::Constraint& constraint) {
                     if (auto* relation =
                             std::get_if<hir::ExpressionConstraint>(
                                 &constraint.data)) {
                       relation->condition = hir::ExprId{kMissing};
                       written = constraint.span;
                     }
                   });
             });
             return written;
           })});
  kinds.push_back(
      {.name = "covergroup",
       .source = "module U; int x;\n"
                 "covergroup g; coverpoint x; endgroup\n"
                 "g c = new; endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(
             unit.root_scope.replicated_covergroups,
             [&](hir::ReplicatedCovergroup& replicated) {
               EditEach(
                   replicated.code.coverpoints, [&](hir::Coverpoint& point) {
                     point.expression = hir::ExprId{kMissing};
                   });
               written = replicated.code.span;
             });
         return written;
       }});
  kinds.push_back(
      {.name = "pattern",
       .source = "module U;\n"
                 "typedef union tagged { int A; int B; } T;\n"
                 "T t; int y;\n"
                 "initial if (t matches tagged A 7) y = 1;\n"
                 "endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(unit.root_scope.processes, [&](hir::Process& process) {
           EditEach(process.body.code.patterns, [&](hir::Pattern& pattern) {
             if (auto* constant =
                     std::get_if<hir::ConstantPattern>(&pattern.data)) {
               constant->value = hir::ExprId{kMissing};
               written = pattern.span;
             }
           });
         });
         return written;
       }});
  kinds.push_back(
      {.name = "generate block",
       .source = "module Leaf #(parameter int P = 1); endmodule\n"
                 "module U; genvar i;\n"
                 "for (i = 0; i < 2; i++) begin : g\n"
                 "  Leaf #(.P(i)) leaf ();\n"
                 "end\n"
                 "endmodule\n",
       .breaks = [](hir::CompilationUnit& unit) {
         source::SpanId written;
         EditEach(unit.block_bodies, [&](hir::BlockBody& block) {
           EditEach(
               block.scope.instance_members,
               [&](hir::InstanceMemberDecl& member) {
                 member.alternatives.at(0).assignments.at(0).value =
                     hir::ExprId{kMissing};
               });
           written = block.scope.span;
         });
         return written;
       }});
  return kinds;
}

void ExpectReportedAtTheDeclaration(
    const DeclarationKind& kind, const auto& work) {
  std::optional<hir::Lowering> lowered = UnitOf(kind.source, "U");
  ASSERT_TRUE(lowered.has_value());
  ASSERT_FALSE(ReportOf(*lowered, work).has_value())
      << "the unit is refused as written";
  const source::SpanId written = kind.breaks(lowered->body);
  ASSERT_TRUE(written.IsValid());
  const std::optional<diag::Diagnostic> report = ReportOf(*lowered, work);
  ASSERT_TRUE(report.has_value()) << "the broken unit is taken";
  EXPECT_EQ(report->span, written) << report->message;
}

TEST(HirToMirFailureSpan, AFailureStandsAtTheDeclarationBeingLowered) {
  for (const DeclarationKind& kind : EveryDeclarationKind()) {
    SCOPED_TRACE(std::string(kind.name));
    ExpectReportedAtTheDeclaration(kind, LowerToMir);
  }
}

TEST(HirToMirFailureSpan, AFailureStandsAtTheDeclarationBeingChecked) {
  for (const DeclarationKind& kind : EveryDeclarationKind()) {
    SCOPED_TRACE(std::string(kind.name));
    ExpectReportedAtTheDeclaration(kind, Check);
  }
}

// A failure in one constraint block is told apart from one in the block beside
// it, or in the class around both, only by the place each was given.
TEST(HirToMirFailureSpan, EachConstraintBlockIsPlacedWhereItIsWritten) {
  const std::optional<hir::Lowering> lowered = UnitOf(
      "module U;\n"
      "class C; rand int x;\n"
      "  constraint low { x > 1; }\n"
      "  constraint high { x < 9; }\n"
      "endclass\n"
      "C c; endmodule\n",
      "U");
  ASSERT_TRUE(lowered.has_value());
  std::set<source::Span> places;
  std::size_t placed = 0;
  for (const hir::ReplicatedClass& replicated :
       lowered->body.root_scope.replicated_classes) {
    places.insert(lowered->spans->SpanOf(replicated.code.span));
    ++placed;
    for (const hir::SubroutineDecl& method : replicated.code.methods) {
      places.insert(lowered->spans->SpanOf(method.span));
      ++placed;
    }
  }
  EXPECT_EQ(placed, 3U);
  EXPECT_EQ(places.size(), placed);
}

constexpr std::string_view kMatches =
    "module U;\n"
    "typedef union tagged { int A; int B; } T;\n"
    "T t; int y;\n"
    "initial case (t) matches\n"
    "  tagged A 7: y = 1;\n"
    "  tagged B .n: y = n;\n"
    "endcase\n"
    "endmodule\n";

// A pattern written inside another, or in the item beside it, is a piece of
// source of its own, and so is the statement matching them.
TEST(HirToMirFailureSpan, EachPatternIsPlacedWhereItIsWritten) {
  const std::optional<hir::Lowering> lowered = UnitOf(kMatches, "U");
  ASSERT_TRUE(lowered.has_value());
  std::set<source::Span> places;
  std::size_t placed = 0;
  for (const hir::Process& process : lowered->body.root_scope.processes) {
    const hir::ProceduralBody& body = process.body;
    for (const hir::Stmt& stmt : body.stmts) {
      if (!std::holds_alternative<hir::PatternCaseStmt>(stmt.data)) continue;
      places.insert(lowered->spans->SpanOf(stmt.span));
      ++placed;
    }
    for (const hir::Pattern& pattern : body.code.patterns) {
      places.insert(lowered->spans->SpanOf(pattern.span));
      ++placed;
    }
  }
  EXPECT_EQ(placed, 5U);
  EXPECT_EQ(places.size(), placed);
}

// The parts of a pattern that name no expression, which only the lowering
// reads: the tag it tests, and the name it binds.
TEST(HirToMirFailureSpan, AFailureStandsAtThePatternBeingMatched) {
  const auto broken = [](std::string_view name, const auto& breaks) {
    return DeclarationKind{
        .name = name,
        .source = kMatches,
        .breaks = [breaks](hir::CompilationUnit& unit) {
          source::SpanId written;
          EditEach(unit.root_scope.processes, [&](hir::Process& process) {
            EditEach(process.body.code.patterns, [&](hir::Pattern& pattern) {
              if (!written.IsValid() && breaks(pattern)) {
                written = pattern.span;
              }
            });
          });
          return written;
        }};
  };
  const std::array kinds = {
      broken(
          "a tag tested",
          [](hir::Pattern& pattern) {
            auto* tagged = std::get_if<hir::TaggedPattern>(&pattern.data);
            if (tagged == nullptr) return false;
            tagged->value_pattern = std::nullopt;
            pattern.subject_type = hir::TypeId{kMissing};
            return true;
          }),
      broken("a name bound", [](hir::Pattern& pattern) {
        if (!std::holds_alternative<hir::VariablePattern>(pattern.data)) {
          return false;
        }
        pattern.subject_type = hir::TypeId{kMissing};
        return true;
      })};
  for (const DeclarationKind& kind : kinds) {
    SCOPED_TRACE(std::string(kind.name));
    ExpectReportedAtTheDeclaration(kind, LowerToMir);
  }
}

}  // namespace
}  // namespace lyra::lowering::hir_to_mir
