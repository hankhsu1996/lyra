#include "lyra/lowering/hir_to_mir/expression/system/file_io.hpp"

#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <limits>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/mem_file.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/operand.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/language_trait.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A file-IO call acts on the runtime's file broker, which is its receiver; the
// operands follow in the entry's own order.
template <ExprLowerer Lowerer>
auto BuildFileIoCall(
    const Lowerer& lowerer, const WalkFrame& frame,
    support::BuiltinFn builtin_fn, std::vector<mir::ExprId> operands,
    mir::TypeId result_type) -> mir::Expr {
  mir::Builder block = frame.Builder();
  const mir::ExprId files =
      block.Add(BuildFilesCallExpr(lowerer.Owner(), block));
  return mir::MakeCallExpr(
      mir::Direct{.target = builtin_fn, .receiver = files}, std::move(operands),
      result_type);
}

// Every operand of the calls built here is a machine integer (LRM 21.3).
template <ExprLowerer Lowerer>
auto LowerFixedOperandCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    support::BuiltinFn builtin_fn, std::size_t operand_count,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  std::vector<mir::ExprId> operands;
  operands.reserve(operand_count);
  for (const hir::ExprId operand : RequiredOperands(call, operand_count)) {
    auto number = BuildMachineIntOperand(lowerer, frame, operand);
    if (!number) return std::unexpected(std::move(number.error()));
    operands.push_back(*number);
  }
  return BuildFileIoCall(
      lowerer, frame, builtin_fn, std::move(operands), result_type);
}

// Opening with a mode yields a file descriptor and opening without one yields a
// multichannel descriptor (LRM 21.3.1). Which was written is known here, so the
// call names the form it means and nothing downstream recovers it by counting
// operands.
template <ExprLowerer Lowerer>
auto LowerFileOpenCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  const std::vector<hir::ExprId> head = RequiredLeadingOperands(call, 1);
  auto name_or = BuildStringOperand(lowerer, frame, head[0]);
  if (!name_or) return std::unexpected(std::move(name_or.error()));
  std::vector<mir::ExprId> operands{*name_or};
  const std::optional<hir::ExprId> mode = OptionalOperand(call, 1);
  if (mode) {
    auto mode_or = BuildStringOperand(lowerer, frame, *mode);
    if (!mode_or) return std::unexpected(std::move(mode_or.error()));
    operands.push_back(*mode_or);
  }
  return BuildFileIoCall(
      lowerer, frame,
      mode ? support::BuiltinFn::kFileOpenMode : support::BuiltinFn::kFileOpen,
      std::move(operands), lowerer.Owner().Unit().builtins.int_type);
}

// Flushing an addressed channel and flushing every open one (LRM 21.3.6) are
// two requests, told apart here by which the source wrote.
template <ExprLowerer Lowerer>
auto LowerFileFlushCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  std::vector<mir::ExprId> operands;
  const std::optional<hir::ExprId> fd = OptionalOperand(call, 0);
  if (fd) {
    auto fd_or = BuildMachineIntOperand(lowerer, frame, *fd);
    if (!fd_or) return std::unexpected(std::move(fd_or.error()));
    operands.push_back(*fd_or);
  }
  return BuildFileIoCall(
      lowerer, frame,
      fd ? support::BuiltinFn::kFileFlush : support::BuiltinFn::kFileFlushAll,
      std::move(operands), lowerer.Owner().Unit().builtins.void_type);
}

// `answer`, the `int` an entry answers `$fgets`, `$ferror` or `$fread` with, as
// the `integer` the front end types the call, which is what LRM 21.3.4 reads
// its code into.
auto AsCallResult(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId answer)
    -> mir::ExprId {
  return ConvertToType(unit, block, answer, unit.builtins.integer);
}

// How many characters fill a variable declared at `type` (LRM 21.3.4.2): the
// whole bytes a packed one has, or one for each element an array of bytes may
// hold, which its declaration states for a fixed-size array and a bounded
// queue. Any other variable takes the size of what is assigned to it and is
// never filled.
auto CharacterCapacityOf(UnitLowerer& unit_lowerer, hir::TypeId type)
    -> std::uint64_t {
  constexpr std::uint64_t kBitsPerCharacter = 8;
  const hir::Type& declared = unit_lowerer.Hir().types.Get(type);
  if (declared.IsIntegral()) {
    return unit_lowerer.Unit()
               .types.Get(unit_lowerer.TranslateType(type))
               .Integral()
               .bit_width /
           kBitsPerCharacter;
  }
  if (const auto* fixed = declared.As<hir::UnpackedArrayType>()) {
    return fixed->dim.ElementCount();
  }
  const auto* queue = declared.As<hir::QueueType>();
  if (queue != nullptr && queue->max_bound.has_value()) {
    return *queue->max_bound + 1;
  }
  return std::numeric_limits<std::int64_t>::max();
}

// $fgets(str, fd) -- LRM 21.3.4.2.
template <ExprLowerer Lowerer>
auto LowerFileGetsCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  const std::vector<hir::ExprId> operands = RequiredOperands(call, 2);
  BlockBuilder steps(frame);

  const hir::Expr& line_hir = lowerer.HirExprs().Get(operands[0]);
  auto line_or = LowerLvalue(lowerer, line_hir, steps.Frame());
  if (!line_or) return std::unexpected(std::move(line_or.error()));

  auto fd_or = BuildMachineIntOperand(lowerer, steps.Frame(), operands[1]);
  if (!fd_or) return std::unexpected(std::move(fd_or.error()));

  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const mir::TypeId text_type = unit.builtins.byte_string;
  mir::Builder body = steps.Body();
  const mir::ExprId max_characters = mir::BuildMachineCount(
      unit, body, CharacterCapacityOf(lowerer.Owner(), line_hir.type));
  const mir::LocalId line = DeclareLocal(
      steps.Frame(), body.Add(BuildFileIoCall(
                         lowerer, steps.Frame(), support::BuiltinFn::kFileGets,
                         {*fd_or, max_characters}, text_type)));
  auto stored = AppendStores(
      lowerer.Owner(), steps.Frame(), *line_or,
      body.ReadLocal(line, text_type));
  if (!stored) return std::unexpected(std::move(stored.error()));
  // The count is of what was read, whatever of it the variable keeps.
  return steps.Build(AsCallResult(
      unit, body,
      body.Add(
          mir::MakeBuiltinCall(
              unit, body.Body(), support::BuiltinFn::kByteStringLen,
              body.LocalPlace(line, text_type), {}, unit.builtins.int_type))));
}

// $fread into a memory -- LRM 21.3.4.4: the words the file holds next, from
// the start the source named or the memory's own, as many as it named or the
// memory has, which the memory's own code then loads as a memory task's.
// The memory is read and then written: a word the file does not reach keeps
// what it held, and the memory takes the whole of what the load made through
// its own write. A slice is addressed by the indices it holds of the array it
// is taken from. The call answers how many bytes it read.
template <ExprLowerer Lowerer>
auto LowerFileReadMemory(
    Lowerer& lowerer, BlockBuilder& steps, const hir::CallExpr& call,
    const hir::Expr& dest_hir, mir::TypeId dest_type)
    -> diag::Result<mir::Expr> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const WalkFrame& step_frame = steps.Frame();
  mir::Builder body = steps.Body();
  auto named = NameMemory(lowerer, step_frame, dest_hir);
  if (!named) return std::unexpected(std::move(named.error()));
  auto memory = DescribeMemory(
      unit_lowerer, body, dest_hir.type, named->slice, "$fread", dest_hir.span);
  if (!memory) return std::unexpected(std::move(memory.error()));
  // LRM 21.3.4.4.
  if (memory->dimensions != 1 ||
      !unit_lowerer.Hir().types.Get(memory->element).IsIntegral()) {
    return diag::Fail(
        dest_hir.span, diag::DiagCode::kUnsupportedSubroutineArgument,
        "'$fread' into a memory of more than one dimension, or of words that "
        "are not integral, is not yet supported");
  }
  auto changed = ReadThenWrite(
      unit_lowerer, step_frame,
      MemoryWriteTarget(unit_lowerer, named->path, dest_hir));
  if (!changed) return std::unexpected(std::move(changed.error()));

  const std::vector<hir::ExprId> head = RequiredLeadingOperands(call, 2);
  auto fd = BuildMachineIntOperand(lowerer, step_frame, head[1]);
  if (!fd) return std::unexpected(std::move(fd.error()));
  std::vector<hir::ExprId> start;
  if (const std::optional<hir::ExprId> given = OptionalOperand(call, 2)) {
    start.push_back(*given);
  }
  auto addresses = BuildMemoryAddresses(lowerer, step_frame, *memory, start);
  if (!addresses) return std::unexpected(std::move(addresses.error()));
  // The most words a load takes, which one naming no count leaves to the memory
  // and the file.
  mir::ExprId count = mir::BuildMachineIntLiteral(
      unit, body, std::numeric_limits<std::int64_t>::max());
  if (const std::optional<hir::ExprId> given = OptionalOperand(call, 3)) {
    auto count_or = BuildMachineIntOperand(lowerer, step_frame, *given);
    if (!count_or) return std::unexpected(std::move(count_or.error()));
    count = *count_or;
  }
  // The memory, the call's first operand, is read first, as the packed form
  // reads its destination before the descriptor.
  const mir::LocalId loaded = DeclareLocal(step_frame, changed->incoming);
  const mir::TypeId word_type = unit_lowerer.TranslateType(memory->element);
  const mir::TypeId words_type =
      mir::LibraryTypeOf(unit.types, support::LibraryDecl::kMemoryWords);
  const mir::LocalId words = DeclareLocal(
      step_frame,
      body.Add(BuildFileIoCall(
          lowerer, step_frame, support::BuiltinFn::kFileReadWords,
          {*fd, memory->ranges, *addresses, count,
           mir::BuildMachineIntLiteral(
               unit, body,
               static_cast<std::int64_t>(
                   unit.types.Get(word_type).Integral().bit_width))},
          words_type)));

  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(BuildBuiltinMethodCall(
              unit, body, support::BuiltinFn::kLoadWords,
              body.LocalPlace(loaded, dest_type),
              {body.LocalPlace(words, words_type)}, unit.builtins.void_type))});
  auto stored = AppendStores(
      unit_lowerer, step_frame, changed->lvalue,
      body.ReadLocal(loaded, dest_type));
  if (!stored) return std::unexpected(std::move(stored.error()));
  const mir::ExprId bytes = body.Add(BuildBuiltinMethodCall(
      unit, body, support::BuiltinFn::kMemoryWordsBytesRead,
      body.LocalPlace(words, words_type), {}, unit.builtins.machine_int64));
  return steps.Build(body.Add(
      mir::MakeBuiltinCall(
          unit, body.Body(), support::BuiltinFn::kIntegralFromInt, std::nullopt,
          {bytes}, unit.builtins.integer)));
}

// $fread -- LRM 21.3.4.4. Which destination the source named says which of the
// two requests it is: a packed variable takes the bytes whole, a memory --
// whatever implements a memory's side of a memory task -- takes them word by
// word from an address it is told, and the clause gives the two different
// addressing. The destination crosses in as well as back, because its own
// shape decides how many bytes a word takes and what the file does not reach
// keeps what it held (LRM 13.5).
template <ExprLowerer Lowerer>
auto LowerFileReadCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  auto& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();
  const auto& hir_exprs = lowerer.HirExprs();
  const std::vector<hir::ExprId> head = RequiredLeadingOperands(call, 2);
  const hir::Expr& dest_hir = hir_exprs.Get(head[0]);
  const mir::TypeId dest_type = unit_lowerer.TranslateType(dest_hir.type);
  const bool is_memory =
      mir::ImplementsLanguageTrait(unit, dest_type, support::kMemoryWords);

  BlockBuilder steps(frame);
  const WalkFrame& step_frame = steps.Frame();
  mir::Builder body = steps.Body();

  if (is_memory) {
    return LowerFileReadMemory(lowerer, steps, call, dest_hir, dest_type);
  }

  auto dest_or = LowerLvalue(lowerer, dest_hir, step_frame);
  if (!dest_or) return std::unexpected(std::move(dest_or.error()));
  auto dest = ReadThenWrite(unit_lowerer, step_frame, *std::move(dest_or));
  if (!dest) return std::unexpected(std::move(dest.error()));
  // The arguments are evaluated in the order they are written, the destination
  // first.
  const mir::LocalId incoming = DeclareLocal(step_frame, dest->incoming);
  auto fd_or = BuildMachineIntOperand(lowerer, step_frame, head[1]);
  if (!fd_or) return std::unexpected(std::move(fd_or.error()));
  const mir::LocalId fd = DeclareLocal(step_frame, *fd_or);
  // LRM 21.3.4.4: a start and a count "are ignored if $fread is loading an
  // integral variable". Each is evaluated, as every argument is, and nothing
  // reads what it came to.
  for (const std::size_t ignored : {2U, 3U}) {
    const std::optional<hir::ExprId> given = OptionalOperand(call, ignored);
    if (!given) continue;
    auto evaluated =
        lowerer.LowerIgnoredExpr(hir_exprs.Get(*given), step_frame);
    if (!evaluated) return std::unexpected(std::move(evaluated.error()));
    body.AppendStmt(mir::ExprStmt{.expr = body.Add(*std::move(evaluated))});
  }
  const CompletionLayout layout = BuildCompletionLayout(
      {CalleeFormal{
          .direction = hir::ParamDirection::kInOut,
          .type = dest_type,
          .source_type = dest_hir.type}},
      unit.builtins.int_type);
  const mir::TypeId payload = CompletionPayloadType(unit, layout.components);
  const std::array writebacks{CompletionWriteback{
      .target = std::move(dest->lvalue),
      .component = *layout.formals.front().component,
      .type = dest_type}};
  auto completion = BindCompletion(
      unit_lowerer, step_frame,
      BuildFileIoCall(
          lowerer, step_frame, support::BuiltinFn::kFileRead,
          {body.ReadLocal(incoming, dest_type),
           body.ReadLocal(fd, unit.builtins.machine_int64)},
          payload),
      payload, writebacks);
  if (!completion) return std::unexpected(std::move(completion.error()));
  return steps.Build(AsCallResult(
      unit, body,
      ProjectCompletionComponent(
          body, *completion, payload, kCompletionResult,
          unit.builtins.int_type)));
}

// $ferror(fd, str) -- LRM 21.3.7.
template <ExprLowerer Lowerer>
auto LowerFileErrorCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  const std::vector<hir::ExprId> operands = RequiredOperands(call, 2);
  BlockBuilder steps(frame);

  auto fd_or = BuildMachineIntOperand(lowerer, steps.Frame(), operands[0]);
  if (!fd_or) return std::unexpected(std::move(fd_or.error()));
  const mir::ExprId fd_id = *fd_or;

  const hir::Expr& message_hir = lowerer.HirExprs().Get(operands[1]);
  auto message_or = LowerLvalue(lowerer, message_hir, steps.Frame());
  if (!message_or) return std::unexpected(std::move(message_or.error()));

  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const mir::TypeId code_type = unit.builtins.int_type;
  mir::Builder body = steps.Body();
  const mir::LocalId code = DeclareLocal(
      steps.Frame(), body.Add(BuildFileIoCall(
                         lowerer, steps.Frame(), support::BuiltinFn::kFileError,
                         {fd_id}, code_type)));
  auto stored = AppendStores(
      lowerer.Owner(), steps.Frame(), *message_or,
      body.Add(
          mir::MakeBuiltinCall(
              unit, body.Body(), support::BuiltinFn::kDescribeFileError,
              std::nullopt,
              {BuildToInt64Call(unit, body, body.ReadLocal(code, code_type))},
              unit.builtins.byte_string)));
  if (!stored) return std::unexpected(std::move(stored.error()));
  return steps.Build(AsCallResult(unit, body, body.ReadLocal(code, code_type)));
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerFileIOSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::FileIOSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr> {
  const auto& builtins = lowerer.Owner().Unit().builtins;
  switch (info.builtin_fn) {
    case support::BuiltinFn::kFileOpen:
      return LowerFileOpenCall(lowerer, frame, call);
    case support::BuiltinFn::kFileClose:
      return LowerFixedOperandCall(
          lowerer, frame, call, info.builtin_fn, 1, builtins.void_type);
    case support::BuiltinFn::kFileGetc:
      return LowerFixedOperandCall(
          lowerer, frame, call, info.builtin_fn, 1, builtins.int_type);
    case support::BuiltinFn::kFileUngetc:
      return LowerFixedOperandCall(
          lowerer, frame, call, info.builtin_fn, 2, builtins.int_type);
    case support::BuiltinFn::kFileSeek:
      return LowerFixedOperandCall(
          lowerer, frame, call, info.builtin_fn, 3, builtins.int_type);
    case support::BuiltinFn::kFileRewind:
      return LowerFixedOperandCall(
          lowerer, frame, call, info.builtin_fn, 1, builtins.int_type);
    case support::BuiltinFn::kFileTell:
      return LowerFixedOperandCall(
          lowerer, frame, call, info.builtin_fn, 1, builtins.int_type);
    case support::BuiltinFn::kFileEof:
      return LowerFixedOperandCall(
          lowerer, frame, call, info.builtin_fn, 1, builtins.int_type);
    case support::BuiltinFn::kFileFlush:
      return LowerFileFlushCall(lowerer, frame, call);
    case support::BuiltinFn::kFileGets:
      return LowerFileGetsCall(lowerer, frame, call);
    case support::BuiltinFn::kFileError:
      return LowerFileErrorCall(lowerer, frame, call);
    case support::BuiltinFn::kFileRead:
      return LowerFileReadCall(lowerer, frame, call);
    default:
      throw InternalError(
          "LowerFileIOSystemSubroutineCall: unexpected file-IO BuiltinFn");
  }
}

template auto LowerFileIOSystemSubroutineCall(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&,
    const support::FileIOSystemSubroutineInfo&) -> diag::Result<mir::Expr>;
template auto LowerFileIOSystemSubroutineCall(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    const support::FileIOSystemSubroutineInfo&) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
