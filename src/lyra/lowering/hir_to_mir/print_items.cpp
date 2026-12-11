#include "lyra/lowering/hir_to_mir/print_items.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <iterator>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/pattern_rendering.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/integral_constant_folding.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/format_parse.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What an empty argument contributes to the text (LRM 21.2.1).
auto EmptyArgumentItem() -> RuntimePrintItem {
  return RuntimePrintLiteral{.text = " "};
}

// The text the unpacked array of bytes `array` prints as under %s, which is
// what a packed value holding its characters prints as (LRM 21.2.1.7).
auto BuildStringConversionText(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId array)
    -> mir::Expr {
  return mir::MakeBuiltinCall(
      unit, block.Body(), support::BuiltinFn::kStringConversionText,
      std::nullopt, {CharactersOf(unit, block, array)}, unit.builtins.string);
}

// A format specification as the machine integers it is built from, in the
// order its constructor takes them (LRM 21.2.1.2). Every field is stated: a
// directive that writes no modifiers states each at its default. A constant's
// text and a run's text are the same text because both specifications are
// built from this one list.
auto FormatSpecFields(const FormatSpec& spec, std::int64_t time_unit_power)
    -> std::array<std::int64_t, 6> {
  return {
      static_cast<std::int64_t>(spec.kind),
      spec.modifiers.width,
      spec.modifiers.precision,
      spec.modifiers.zero_pad ? 1 : 0,
      spec.modifiers.left_align ? 1 : 0,
      time_unit_power};
}

// LRM 21.2.1.6 asks for the entries of a container, and an associative array
// with a wildcard index is one no traversal reaches: LRM 7.9.4 through 7.9.7
// each refuse it `first`, `last`, `next` and `prev`, and LRM 7.8.1 refuses it a
// `foreach`. So the text the clause describes has nothing to be built out of.
template <ExprLowerer Lowerer>
auto RefuseAssignmentPatternText(Lowerer& lowerer, hir::ExprId hir_arg)
    -> std::unexpected<diag::Diagnostic> {
  return diag::Fail(
      lowerer.HirExprs().Get(hir_arg).span,
      diag::DiagCode::kUnsupportedAssignmentPatternText,
      "the assignment pattern conversion is not yet supported for an operand "
      "holding an associative array with a wildcard index type, whose entries "
      "the standard gives no way to enumerate");
}

// Whether the text a conversion gives an integral operand follows from the
// operand alone. A time conversion also reads what `$timeformat` set (LRM
// 20.4.3), and the assignment pattern reads the operand's declared type (LRM
// 21.2.1.6).
auto ReadsOnlyItsOperand(value::FormatKind kind) -> bool {
  switch (kind) {
    case value::FormatKind::kDecimal:
    case value::FormatKind::kHex:
    case value::FormatKind::kBinary:
    case value::FormatKind::kOctal:
    case value::FormatKind::kString:
    case value::FormatKind::kChar:
    case value::FormatKind::kRealDecimal:
    case value::FormatKind::kRealExponential:
    case value::FormatKind::kRealGeneral:
      return true;
    case value::FormatKind::kAssignmentPattern:
    case value::FormatKind::kTime:
      return false;
  }
  std::unreachable();
}

// The conversion an argument no format specification took is written in (LRM
// 21.2.1.1). The task's radix names the digits of an integral value, and a
// string is written as a character string. A real is written in decimal
// notation in every task, as %f writes it, which is how the front end writes
// one it evaluates; converting it to an integer would write another text for
// the same call.
auto DefaultFormatKind(const hir::Type& type, support::PrintRadix radix)
    -> value::FormatKind {
  if (type.IsFloating()) return value::FormatKind::kRealDecimal;
  if (type.Is<hir::StringType>()) return value::FormatKind::kString;
  switch (radix) {
    case support::PrintRadix::kDecimal:
      return value::FormatKind::kDecimal;
    case support::PrintRadix::kBinary:
      return value::FormatKind::kBinary;
    case support::PrintRadix::kOctal:
      return value::FormatKind::kOctal;
    case support::PrintRadix::kHex:
      return value::FormatKind::kHex;
  }
  std::unreachable();
}

// The returned expression is detached for the caller to intern.
template <ExprLowerer Lowerer>
auto LowerFormatOperand(Lowerer& lowerer, WalkFrame frame, hir::ExprId hir_arg)
    -> diag::Result<mir::Expr> {
  const hir::Expr& hir_expr = lowerer.HirExprs().Get(hir_arg);
  auto lowered_or = lowerer.LowerExpr(hir_expr, frame);
  if (!lowered_or) return std::unexpected(std::move(lowered_or.error()));
  return *std::move(lowered_or);
}

template <ExprLowerer Lowerer>
auto BuildPrintValueItem(
    Lowerer& lowerer, WalkFrame frame, hir::ExprId hir_arg, FormatSpec spec)
    -> diag::Result<RuntimePrintItem> {
  mir::Builder block = frame.Builder();
  auto lowered_or = LowerFormatOperand(lowerer, frame, hir_arg);
  if (!lowered_or) return std::unexpected(std::move(lowered_or.error()));
  mir::Expr lowered = *std::move(lowered_or);

  const mir::Type& value_type = lowerer.Owner().Unit().types.Get(lowered.type);
  const bool is_integral = value_type.IsIntegral();
  const bool is_handle = value_type.Is<mir::UnmanagedRefType>() ||
                         value_type.Is<mir::ManagedRefType>();
  const hir::TypeId source_type = lowerer.HirExprs().Get(hir_arg).type;

  // LRM 21.2.1.6 gives a handle a text under the assignment pattern, which is
  // what a handle given with no format prints. The front end also accepts one
  // under an integer conversion, where the standard gives a handle no reading,
  // and the handle prints its one text there too. A format
  // string the program computes reaches no directive here, so the runtime
  // formatter answers that one on its own.
  if (is_handle) {
    spec = FormatSpec(value::FormatKind::kAssignmentPattern, spec.modifiers);
  }

  // %s formats by operand type (LRM 21.2.1.7): a String and a packed value
  // each format directly, without building a string value. An unpacked array
  // of bytes reads as the text its characters print as, as a packed value
  // holding them does, under %s and with no format specification alike (LRM
  // 21.2.1.1); its assignment pattern is its type's.
  if (IsArrayOfBytes(lowerer.Owner().Unit(), lowered.type) &&
      spec.kind != value::FormatKind::kAssignmentPattern) {
    lowered = BuildStringConversionText(
        lowerer.Owner().Unit(), block, block.Add(std::move(lowered)));
    spec = FormatSpec(value::FormatKind::kString, spec.modifiers);
  }

  // A constant has one text under a conversion that reads nothing but its
  // operand, so it is stated here, by the formatter the run would have asked.
  // An item made from text holds it as a string value does, which keeps no NUL
  // (LRM 6.16), so a text with one stays the operand's to print.
  if (is_integral && ReadsOnlyItsOperand(spec.kind)) {
    std::optional<std::string> text = mir::FoldFormattedText(
        lowerer.Owner().Unit(), lowered,
        std::make_from_tuple<value::FormatSpec>(FormatSpecFields(spec, 0)));
    if (text.has_value() && !text->contains('\0')) {
      return RuntimePrintLiteral{.text = *std::move(text)};
    }
  }

  const mir::ExprId value = block.Add(std::move(lowered));

  // A type that names how a value of it reads (LRM 21.2.1.6) is rendered where
  // that type is still in hand, and what reaches the runtime is the text --
  // occupying whatever field the directive asked of the operand as a whole.
  if (spec.kind == value::FormatKind::kAssignmentPattern) {
    switch (PatternReadingOf(lowerer.Owner().Hir(), source_type)) {
      case PatternReading::kNothingCanAnswer:
        return RefuseAssignmentPatternText(lowerer, hir_arg);
      case PatternReading::kTheTypeNamesTheValue:
      case PatternReading::kTheTypeNamesItsMembers:
        return RuntimePrintValue(
            BuildAssignmentPatternText(
                lowerer.Owner(), frame, value, source_type),
            FormatSpec(value::FormatKind::kString, spec.modifiers));
      case PatternReading::kTheValueAnswers:
        break;
    }
  }

  return RuntimePrintValue(value, spec);
}

// One operand of a format string the program computes (LRM 21.3.3). Such a
// string reaches no directive until it is parsed, so each operand carries the
// readings its type has: an enumeration carries its value beside its declared
// name, a radix conversion of it printing the one and `%p` the other, an
// unpacked array of bytes its characters beside its text, and any other
// aggregate only the text, the clause defining no other conversion for it.
//
// Each operand is named once and every use of it refers to that name, so an
// operand used twice is evaluated once -- which is what an operand whose
// evaluation the design can observe requires.
template <ExprLowerer Lowerer>
auto BuildRuntimeFormatOperand(
    Lowerer& lowerer, WalkFrame frame, hir::ExprId hir_arg)
    -> diag::Result<mir::ExprId> {
  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const hir::Expr& source = lowerer.HirExprs().Get(hir_arg);

  auto lowered_or = LowerFormatOperand(lowerer, frame, hir_arg);
  if (!lowered_or) return std::unexpected(std::move(lowered_or.error()));
  const mir::TypeId value_type = lowered_or->type;
  const mir::LocalId value = frame.bindings->DeclareAnonymous(value_type);
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = value, .init = block.Add(*std::move(lowered_or))});
  const auto read_value = [&] { return block.ReadLocal(value, value_type); };

  const auto make_arg = [&](mir::Callee callee,
                            std::vector<mir::ExprId> parts) {
    return block.Add(
        mir::Expr{
            .data =
                mir::CallExpr{
                    .callee = std::move(callee), .arguments = std::move(parts)},
            .type = unit.builtins.format_arg});
  };

  // The text is named too, so the two halves of an operand that reads only as
  // its pattern are one object rather than two renderings of one value.
  const auto bind_text = [&] {
    const mir::LocalId text =
        frame.bindings->DeclareAnonymous(unit.builtins.string);
    block.AppendStmt(
        mir::LocalDeclStmt{
            .target = text,
            .init = BuildAssignmentPatternText(
                lowerer.Owner(), frame, read_value(), source.type)});
    return block.ReadLocal(text, unit.builtins.string);
  };

  // An unpacked array of bytes reads as the text its characters print as under
  // %s, and as its pattern under %p (LRM 21.2.1.6, 21.2.1.7).
  if (IsArrayOfBytes(unit, value_type)) {
    const mir::LocalId characters =
        frame.bindings->DeclareAnonymous(unit.builtins.string);
    block.AppendStmt(
        mir::LocalDeclStmt{
            .target = characters,
            .init = block.Add(
                BuildStringConversionText(unit, block, read_value()))});
    return make_arg(
        mir::Direct{.target = support::BuiltinFn::kCharactersFormatArgMake},
        {mir::Borrow(
             unit, block, block.ReadLocal(characters, unit.builtins.string)),
         mir::Borrow(unit, block, bind_text())});
  }

  switch (PatternReadingOf(lowerer.Owner().Hir(), source.type)) {
    case PatternReading::kTheValueAnswers:
      return make_arg(
          mir::Construct{}, {mir::Borrow(unit, block, read_value())});
    case PatternReading::kTheTypeNamesTheValue:
      return make_arg(
          mir::Direct{.target = support::BuiltinFn::kPatternedFormatArgMake},
          {mir::Borrow(unit, block, read_value()),
           mir::Borrow(unit, block, bind_text())});
    case PatternReading::kTheTypeNamesItsMembers:
      return make_arg(
          mir::Direct{.target = support::BuiltinFn::kRenderedFormatArgMake},
          {mir::Borrow(unit, block, bind_text())});
    case PatternReading::kNothingCanAnswer:
      return RefuseAssignmentPatternText(lowerer, hir_arg);
  }
  std::unreachable();
}

// The string LRM 33.7 `%l` names: the library and cell of the text the
// directive was written in. Every instance of that text has the same one, so
// it is a constant of the unit and nothing is asked of the run.
template <ExprLowerer Lowerer>
auto BuildLibraryBindingExpr(Lowerer& lowerer, const WalkFrame& frame)
    -> mir::ExprId {
  const hir::CompilationUnit& unit = lowerer.Owner().Hir();
  return BuildStringValueExpr(
      lowerer.Owner().Unit(), frame.Builder(),
      std::format("{}.{}", unit.definition.library, unit.definition.cell));
}

// What one directive of a format string contributes. A directive that formats
// a value takes the argument at `next_argument` and moves past it.
template <ExprLowerer Lowerer>
auto LowerPrintItemForDirective(
    Lowerer& lowerer, WalkFrame frame, const value::FormatDirective& directive,
    std::span<const std::optional<hir::ExprId>> arguments,
    std::size_t& next_argument) -> diag::Result<RuntimePrintItem> {
  switch (directive.role) {
    case value::FormatDirective::Role::kLiteral:
      return RuntimePrintLiteral{.text = directive.literal};

    case value::FormatDirective::Role::kModulePath:
      // The directive takes no operand, so it leaves the operand cursor where
      // it found it, and it takes no modifier either.
      return RuntimePrintValue(
          BuildHierarchicalNameExpr(lowerer.Owner().Unit(), frame),
          FormatSpec(value::FormatKind::kString, value::FormatModifiers{}));

    case value::FormatDirective::Role::kLibraryBinding:
      return RuntimePrintValue(
          BuildLibraryBindingExpr(lowerer, frame),
          FormatSpec(value::FormatKind::kString, value::FormatModifiers{}));

    case value::FormatDirective::Role::kValue: {
      if (next_argument >= arguments.size()) {
        throw InternalError(
            "a format string the front end checked takes more arguments than "
            "the call gives");
      }
      const std::optional<hir::ExprId> argument = arguments[next_argument++];
      if (!argument.has_value()) return EmptyArgumentItem();
      return BuildPrintValueItem(
          lowerer, frame, *argument,
          FormatSpec(directive.kind, directive.modifiers));
    }
  }
  std::unreachable();
}

// The format grammar is span-free so the runtime can share it (LRM 21.3.3
// allows a format string known only at simulation time). Only a format string
// written in the call is parsed here, and the front end has checked that one
// and refuses what this grammar refuses, so a parse that fails names a
// conversion not yet carried out.
auto FailFormatParse(
    const value::FormatParseResult& parsed, diag::SourceSpan span)
    -> std::unexpected<diag::Diagnostic> {
  switch (parsed.error) {
    case value::FormatParseError::kUnsupportedSpecifier:
      return diag::Fail(
          span, diag::DiagCode::kUnsupportedSubroutineArgument,
          "the '%{}' conversion is not yet supported", parsed.spec_char);
    case value::FormatParseError::kUnknownSpecifier:
    case value::FormatParseError::kWidthOverflow:
    case value::FormatParseError::kPrecisionOverflow:
    case value::FormatParseError::kModifierNotPermitted:
      throw InternalError(
          "a format string the front end checked fails to parse");
    case value::FormatParseError::kNone:
      throw InternalError(
          "FailFormatParse: format string parsed without error");
  }
  std::unreachable();
}

struct LiteralFormatStringRef {
  std::string_view text;
  diag::SourceSpan span;
};

// A string literal the source wrote, which in a display list is a format
// string (LRM 21.2.1). A string constant the front end settled is a value, and
// is not one.
auto TryGetHirStringLiteral(
    const base::Arena<hir::Expr, hir::ExprId>& exprs, hir::ExprId expr_id)
    -> std::optional<LiteralFormatStringRef> {
  const auto& expr = exprs.Get(expr_id);
  const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data);
  if (primary == nullptr) return std::nullopt;
  const auto* sl = std::get_if<hir::StringLiteral>(&primary->data);
  if (sl == nullptr) return std::nullopt;
  return LiteralFormatStringRef{.text = sl->value, .span = expr.span};
}

// LRM 21.2.1.3: a %t directive scales by the enclosing scope's time unit, known
// only at lowering -- so its power is materialized here as the spec's sixth
// field rather than read from the directive like the others.
auto BuildFormatSpecExpr(
    mir::CompilationUnit& unit, mir::Builder block, const FormatSpec& spec,
    std::int64_t time_unit_power) -> mir::Expr {
  const bool is_time = spec.kind == value::FormatKind::kTime;
  std::vector<mir::ExprId> args;
  for (const std::int64_t field :
       FormatSpecFields(spec, is_time ? time_unit_power : 0)) {
    args.push_back(mir::BuildMachineIntLiteral(unit, block, field));
  }
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee = mir::Construct{}, .arguments = std::move(args)},
      .type = unit.builtins.format_spec};
}

auto BuildPrintItemExpr(
    mir::CompilationUnit& unit, mir::Builder block,
    const RuntimePrintItem& item, std::int64_t time_unit_power) -> mir::Expr {
  return std::visit(
      Overloaded{
          [&](const RuntimePrintLiteral& lit) -> mir::Expr {
            const mir::ExprId text_lit = block.Add(
                mir::Expr{
                    .data = mir::StringLiteral{.value = lit.text},
                    .type = unit.builtins.string});
            const mir::ExprId text = block.Add(
                mir::Expr{
                    .data =
                        mir::CallExpr{
                            .callee = mir::Construct{},
                            .arguments = {text_lit}},
                    .type = unit.builtins.string});
            return mir::Expr{
                .data =
                    mir::CallExpr{
                        .callee =
                            mir::Direct{
                                .target =
                                    support::BuiltinFn::kTextPrintItemMake},
                        .arguments = {mir::Borrow(unit, block, text)}},
                .type = unit.builtins.print_item};
          },
          [&](const RuntimePrintValue& v) -> mir::Expr {
            const mir::ExprId spec = block.Add(
                BuildFormatSpecExpr(unit, block, v.spec, time_unit_power));
            return mir::Expr{
                .data =
                    mir::CallExpr{
                        .callee = mir::Construct{},
                        .arguments = {mir::Borrow(unit, block, v.value), spec}},
                .type = unit.builtins.print_item};
          }},
      item);
}

}  // namespace

// What a format string contributes: its text, and each argument one of its
// directives formats, taken from `next_argument` on.
template <ExprLowerer Lowerer>
auto LowerFormatStringItems(
    Lowerer& lowerer, WalkFrame frame, const value::FormatParseResult& parsed,
    std::span<const std::optional<hir::ExprId>> arguments,
    std::size_t& next_argument) -> diag::Result<std::vector<RuntimePrintItem>> {
  std::vector<RuntimePrintItem> items;
  items.reserve(parsed.directives.size());
  for (const auto& directive : parsed.directives) {
    auto item_or = LowerPrintItemForDirective(
        lowerer, frame, directive, arguments, next_argument);
    if (!item_or) return std::unexpected(std::move(item_or.error()));
    items.push_back(*std::move(item_or));
  }
  return items;
}

template <ExprLowerer Lowerer>
auto BuildDisplayListPrintItems(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    support::PrintRadix default_radix, std::size_t arg_offset)
    -> diag::Result<std::vector<RuntimePrintItem>> {
  const std::span<const std::optional<hir::ExprId>> arguments{call.arguments};
  std::vector<RuntimePrintItem> items;
  std::size_t next_argument = arg_offset;
  while (next_argument < arguments.size()) {
    const std::optional<hir::ExprId> argument = arguments[next_argument++];
    if (!argument.has_value()) {
      items.push_back(EmptyArgumentItem());
      continue;
    }
    const auto literal = TryGetHirStringLiteral(lowerer.HirExprs(), *argument);
    if (!literal.has_value()) {
      const hir::Type& type = lowerer.Owner().Hir().types.Get(
          lowerer.HirExprs().Get(*argument).type);
      auto item_or = BuildPrintValueItem(
          lowerer, frame, *argument,
          FormatSpec(
              DefaultFormatKind(type, default_radix),
              value::FormatModifiers{}));
      if (!item_or) return std::unexpected(std::move(item_or.error()));
      items.push_back(*std::move(item_or));
      continue;
    }
    const value::FormatParseResult parsed =
        value::ParseFormatString(literal->text);
    if (parsed.error != value::FormatParseError::kNone) {
      return FailFormatParse(parsed, literal->span);
    }
    auto formatted = LowerFormatStringItems(
        lowerer, frame, parsed, arguments, next_argument);
    if (!formatted) return std::unexpected(std::move(formatted.error()));
    std::ranges::move(*formatted, std::back_inserter(items));
  }
  return items;
}

namespace {

// The call yielding the formatted text where the parse of the format string
// and the binding of its directives happen at simulation time (LRM 21.3.3).
// The format string lowers to an SV `string`, and each argument after it
// becomes a bare type-erased operand, since no directive is known yet to bind
// it to a conversion.
template <ExprLowerer Lowerer>
auto BuildRuntimeFormatCallExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    std::size_t arg_offset) -> diag::Result<mir::Expr> {
  auto& unit = lowerer.Owner().Unit();
  std::vector<hir::ExprId> args;
  args.reserve(call.arguments.size());
  for (const std::optional<hir::ExprId>& argument : call.arguments) {
    if (!argument.has_value()) {
      throw InternalError(
          "BuildRuntimeFormatCallExpr: an empty argument reached a call the "
          "front end admits none to");
    }
    args.push_back(*argument);
  }

  // Naming each operand and formatting through those names are the steps of one
  // block expression, so a name lives exactly as long as the call that borrows
  // it and an operand evaluated once stays evaluated once wherever the call is
  // written -- including inside an arm the design may not take.
  BlockBuilder steps(frame);
  const WalkFrame& step_frame = steps.Frame();
  mir::Builder body = steps.Body();

  // An integral format string, or one an unpacked array of bytes holds,
  // carries its text as bytes (LRM 21.3.3), and reaches the parse as the string
  // value those bytes convert to, which holds no zero byte (LRM 6.16).
  auto format_or = LowerFormatOperand(lowerer, step_frame, args[arg_offset]);
  if (!format_or) return std::unexpected(std::move(format_or.error()));
  const mir::ExprId lowered_format = body.Add(*std::move(format_or));
  const mir::ExprId format_id =
      ConvertToType(unit, body, lowered_format, unit.builtins.string);

  std::vector<mir::ExprId> operands;
  operands.reserve(args.size() - arg_offset - 1);
  for (std::size_t i = arg_offset + 1; i < args.size(); ++i) {
    auto operand_or = BuildRuntimeFormatOperand(lowerer, step_frame, args[i]);
    if (!operand_or) return std::unexpected(std::move(operand_or.error()));
    operands.push_back(*operand_or);
  }
  const mir::TypeId operands_type = mir::MachineArrayOf(
      unit.types, unit.builtins.format_arg, operands.size());
  const mir::ExprId operands_array = body.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(operands)},
          .type = operands_type});

  // The hierarchical name a `%m` renders, the library and cell a `%l` renders
  // and the scope's time unit a `%t` scales against are facts of the call site,
  // not of the format text, so they reach the parse as operands.
  const mir::ExprId path_id =
      BuildHierarchicalNameExpr(lowerer.Owner().Unit(), step_frame);
  const mir::ExprId binding_id = BuildLibraryBindingExpr(lowerer, step_frame);

  const mir::ExprId runtime_id =
      body.Add(BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()));
  const mir::ExprId time_format_id = body.Add(
      mir::Expr{
          .data =
              mir::CallExpr{
                  .callee =
                      mir::Direct{
                          .target = support::BuiltinFn::kTimeFormat,
                          .receiver = runtime_id},
                  .arguments = {}},
          .type = unit.builtins.time_format});
  const mir::ExprId time_unit_power = mir::BuildMachineIntLiteral(
      unit, body, static_cast<std::int64_t>(lowerer.Resolution().unit_power));

  const mir::ExprId formatted = body.Add(
      mir::Expr{
          .data =
              mir::CallExpr{
                  .callee =
                      mir::Direct{.target = support::BuiltinFn::kFormatRuntime},
                  .arguments =
                      {format_id, operands_array, path_id, binding_id,
                       time_format_id, time_unit_power}},
          .type = unit.builtins.string});
  return steps.Build(formatted);
}

}  // namespace

auto BuildPrintItemsArray(
    mir::CompilationUnit& unit, mir::Builder block,
    const std::vector<RuntimePrintItem>& items, std::int64_t time_unit_power)
    -> mir::Expr {
  std::vector<mir::ExprId> elements;
  elements.reserve(items.size());
  for (const RuntimePrintItem& item : items) {
    elements.push_back(
        block.Add(BuildPrintItemExpr(unit, block, item, time_unit_power)));
  }
  const mir::TypeId array_type =
      mir::MachineArrayOf(unit.types, unit.builtins.print_item, items.size());
  return mir::Expr{
      .data = mir::CompositeExpr{.parts = std::move(elements)},
      .type = array_type};
}

template <ExprLowerer Lowerer>
auto BuildFormatStringTextExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    std::size_t arg_offset) -> diag::Result<mir::Expr> {
  const std::span<const std::optional<hir::ExprId>> arguments{call.arguments};
  if (arg_offset >= arguments.size() || !arguments[arg_offset].has_value()) {
    throw InternalError(
        "BuildFormatStringTextExpr: the format-string slot is absent; the "
        "subroutine's argument-count policy should have rejected the call");
  }
  const auto literal =
      TryGetHirStringLiteral(lowerer.HirExprs(), *arguments[arg_offset]);
  if (literal.has_value()) {
    const value::FormatParseResult parsed =
        value::ParseFormatString(literal->text);
    if (parsed.error != value::FormatParseError::kNone) {
      return FailFormatParse(parsed, literal->span);
    }
    const auto taken = static_cast<std::size_t>(std::ranges::count(
        parsed.directives, value::FormatDirective::Role::kValue,
        &value::FormatDirective::role));
    std::size_t next_argument = arg_offset + 1;
    // Operands past the last directive are evaluated and contribute nothing,
    // with the front end's warning (LRM 21.3.3), as at run time; any other
    // format string is known only when the call runs.
    if (taken == arguments.size() - next_argument) {
      auto items = LowerFormatStringItems(
          lowerer, frame, parsed, arguments, next_argument);
      if (!items) return std::unexpected(std::move(items.error()));
      auto& unit = lowerer.Owner().Unit();
      mir::Builder block = frame.Builder();
      const mir::ExprId items_array = block.Add(BuildPrintItemsArray(
          unit, block, *items,
          static_cast<std::int64_t>(lowerer.Resolution().unit_power)));
      return BuildFormatCallExpr(unit, block, items_array);
    }
  }
  return BuildRuntimeFormatCallExpr(lowerer, frame, call, arg_offset);
}

template auto BuildDisplayListPrintItems(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&, support::PrintRadix,
    std::size_t) -> diag::Result<std::vector<RuntimePrintItem>>;
template auto BuildDisplayListPrintItems(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    support::PrintRadix, std::size_t)
    -> diag::Result<std::vector<RuntimePrintItem>>;
template auto BuildFormatStringTextExpr(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&, std::size_t)
    -> diag::Result<mir::Expr>;
template auto BuildFormatStringTextExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&, std::size_t)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
