#include "lyra/mir/counts.hpp"

#include <algorithm>
#include <cstdint>
#include <span>
#include <utility>
#include <vector>

#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/callable_table.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/referenced_declarations.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/statistics/statistics.hpp"

namespace lyra::mir {

namespace {

// What the classes of a unit hold between them.
struct HeldByClasses {
  std::uint64_t declared = 0;
  std::uint64_t fields = 0;
  std::uint64_t constructors = 0;
  std::uint64_t callables = 0;
  std::uint64_t coroutines = 0;
  std::uint64_t static_properties = 0;
};

auto IsCoroutine(const CompilationUnit& unit, const CallableCode& code)
    -> bool {
  return unit.types.Get(code.result_type).Is<CoroutineType>();
}

// Every member of a class is taken apart by name, so a member added to one
// does not compile here until it is said what kind of thing it is, or that it
// is none.
void Add(const CompilationUnit& unit, ClassId id, HeldByClasses& held) {
  const auto& [defining_unit, identity, base, implements, conforming, entries, dispatch, interface_tables, is_final, is_interface, self_pointer_type, scope_declarations, fields, named_fields, contained, static_properties, named_static_properties, named_callables, library_callbacks, run_time_class, declaring_instance_recorder, copy_assignment, link, initialize] =
      unit.GetClass(id);
  // What another unit defines is declared here, and held there.
  if (defining_unit.has_value()) {
    ++held.declared;
    return;
  }
  const DeclaredCallables& declared = unit.CallablesOf(id);
  held.fields += fields.size();
  held.constructors += declared.constructor.has_value() ? 1 : 0;
  held.callables += declared.callables.size();
  for (const CallableId callable : declared.callables) {
    held.coroutines +=
        IsCoroutine(unit, unit.callables.Get(callable).code) ? 1 : 0;
  }
  held.static_properties += static_properties.size();
}

// How many levels the tallest expression of `block` stands on, an expression
// one level above the tallest of its operands. Walked without recursion, as the
// blocks are.
auto TallestExpression(const Block& block) -> std::uint64_t {
  std::vector<std::uint64_t> height(block.exprs.size(), 0);
  const auto height_of = [&](ExprId id) -> std::uint64_t& {
    return height.at(id.value);
  };
  std::uint64_t tallest = 0;
  VisitExprs(block, [&](ExprId root, const Expr&) {
    // An expression is visited twice: once to reach its operands, and once
    // they are measured, to measure it.
    std::vector<std::pair<ExprId, bool>> unvisited{{root, false}};
    while (!unvisited.empty()) {
      const auto [id, operands_measured] = unvisited.back();
      unvisited.pop_back();
      if (height_of(id) != 0) {
        continue;
      }
      const ExprData& data = block.exprs.Get(id).data;
      if (!operands_measured) {
        unvisited.emplace_back(id, true);
        ForEachOperand(data, [&](const ExprId& operand, OperandUse) {
          if (height_of(operand) == 0) {
            unvisited.emplace_back(operand, false);
          }
        });
        continue;
      }
      std::uint64_t measured = 1;
      ForEachOperand(data, [&](const ExprId& operand, OperandUse) {
        measured = std::max(measured, height_of(operand) + 1);
      });
      height_of(id) = measured;
      tallest = std::max(tallest, measured);
    }
  });
  return tallest;
}

// How deep `body` nests, the body itself one level: each block one level
// inside the block holding it, and an expression as many levels inside its
// block as it stands on. Walked without recursion, so a body nested deeper
// than a stack allows is still measured.
auto NestingDepth(const Block& body) -> std::uint64_t {
  std::uint64_t deepest = 0;
  std::vector<std::pair<const Block*, std::uint64_t>> unvisited{{&body, 1}};
  while (!unvisited.empty()) {
    const auto [block, depth] = unvisited.back();
    unvisited.pop_back();
    deepest = std::max(deepest, depth + TallestExpression(*block));
    for (const Block& child : block->child_scopes) {
      unvisited.emplace_back(&child, depth + 1);
    }
  }
  return deepest;
}

// How many statements `body` holds, its nested blocks' included. Walked
// without recursion, as the blocks are.
auto StatementsOf(const Block& body) -> std::uint64_t {
  std::uint64_t statements = 0;
  std::vector<const Block*> unvisited{&body};
  while (!unvisited.empty()) {
    const Block* block = unvisited.back();
    unvisited.pop_back();
    statements += block->stmts.size();
    for (const Block& child : block->child_scopes) {
      unvisited.push_back(&child);
    }
  }
  return statements;
}

}  // namespace

auto CountsOf(const CompilationUnit& unit) -> std::vector<statistics::Count> {
  // As for a class: every member of the unit is named here. The layouts and
  // position layouts kept on it are answers to questions asked of it, which no
  // unit states, its phase says where it stands, and its builtin types and the
  // library's structures are the same in every unit, so none of these is
  // counted. The table of callables is counted through what declares each, and
  // the static data the unit defines are counted among the static data it
  // holds.
  const auto& [name, body_name, source_name, types, constants, builtins, library_records, classes, content, callables, named_callables, static_variables, named_static_variables, static_data, static_data_definitions, supplied_positions, foreign_scope_entries, records, closures, layouts, position_layouts, phase] = unit;

  HeldByClasses in_classes;
  for (const ClassId id : classes.Ids()) {
    Add(unit, id, in_classes);
  }

  std::uint64_t coroutines = in_classes.coroutines;
  std::uint64_t declared_callables = 0;
  const std::span<const CallableId> namespace_callables =
      unit.NamespaceCallables();
  for (const CallableId id : namespace_callables) {
    const CallableDecl& callable = callables.Get(id);
    if (IsDefinedElsewhere(unit, id)) {
      ++declared_callables;
      continue;
    }
    coroutines += IsCoroutine(unit, callable.code) ? 1 : 0;
  }
  std::uint64_t declared_static_variables = 0;
  for (const StaticVariableDecl& variable : static_variables) {
    declared_static_variables += variable.defining_unit.has_value() ? 1 : 0;
  }
  std::uint64_t declared_records = 0;
  for (const RecordDecl& record : records) {
    declared_records += record.defining_unit.has_value() ? 1 : 0;
  }
  // A method of a record another unit declares is that unit's.
  std::uint64_t methods_of_records = 0;
  for (const RecordId id : records.Ids()) {
    if (!records.Get(id).defining_unit.has_value()) {
      methods_of_records += unit.RecordMethodsOf(id).size();
    }
  }
  std::uint64_t captures = 0;
  for (const ClosureId id : closures.Ids()) {
    captures += closures.Get(id).fields.size();
    coroutines +=
        IsCoroutine(unit, callables.Get(unit.BodyOf(id)).code) ? 1 : 0;
  }
  std::uint64_t statements = 0;
  ForEachCode(unit, [&](const CodeSource&, const CallableCode& code) {
    if (code.body.has_value()) {
      statements += StatementsOf(*code.body);
    }
  });

  return {
      {.kind = "classes", .held = classes.size() - in_classes.declared},
      {.kind = "declared classes", .held = in_classes.declared},
      {.kind = "fields", .held = in_classes.fields},
      {.kind = "constructors", .held = in_classes.constructors},
      {.kind = "callables",
       .held = namespace_callables.size() - declared_callables +
               in_classes.callables},
      {.kind = "declared callables", .held = declared_callables},
      {.kind = "coroutines", .held = coroutines},
      {.kind = "closures", .held = closures.size()},
      {.kind = "captures", .held = captures},
      {.kind = "records", .held = records.size() - declared_records},
      {.kind = "declared records", .held = declared_records},
      {.kind = "record methods", .held = methods_of_records},
      {.kind = "static variables",
       .held = static_variables.size() - declared_static_variables},
      {.kind = "declared static variables", .held = declared_static_variables},
      {.kind = "static properties", .held = in_classes.static_properties},
      {.kind = "constants", .held = constants.size()},
      {.kind = "static data", .held = static_data.size()},
      {.kind = "supplied positions",
       .held = supplied_positions.has_value()
                   ? supplied_positions->pieces.size()
                   : 0},
      {.kind = "types", .held = types.size()},
      {.kind = "foreign scope entries", .held = foreign_scope_entries.size()},
      {.kind = "referenced declarations",
       .held = ReferencedDeclarationsOf(unit).size()},
      {.kind = "statements", .held = statements},
  };
}

auto NestingDepthOf(const CompilationUnit& unit) -> std::uint64_t {
  std::uint64_t deepest = 0;
  ForEachCode(unit, [&](const CodeSource&, const CallableCode& code) {
    if (code.body.has_value()) {
      deepest = std::max(deepest, NestingDepth(*code.body));
    }
  });
  return deepest;
}

}  // namespace lyra::mir
