#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <variant>

#include "lyra/base/id.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::support {

struct SystemSubroutineIdTag {
  static constexpr bool kStableWithinBody = true;
};
using SystemSubroutineId = base::Id<SystemSubroutineIdTag>;

enum class SystemSubroutineKind : std::uint8_t {
  kTask,
  kFunction,
};

// How many arguments a call may carry. A subroutine whose syntax is a list of
// arguments states no maximum, because the standard gives that list no length
// (LRM 21.2.1, Syntax 21-1).
struct ArgCountPolicy {
  std::uint16_t min_args;
  std::optional<std::uint16_t> max_args;

  [[nodiscard]] constexpr auto Accepts(std::size_t count) const -> bool {
    return count >= min_args && (!max_args.has_value() || count <= *max_args);
  }
};

enum class PrintRadix : std::uint8_t {
  kDecimal,
  kBinary,
  kOctal,
  kHex,
};

enum class PrintSinkKind : std::uint8_t {
  kStdout,
  kFile,
};

struct PrintSystemSubroutineInfo {
  PrintRadix radix;
  bool append_newline;
  bool is_strobe;
  PrintSinkKind sink_kind;
};

// LRM 20.2 simulation control tasks ($finish, $stop). Both end a run nothing
// can resume, and what the tool prints is the whole of what tells them apart,
// so each names the entry that prints for it.
struct TerminationSystemSubroutineInfo {
  BuiltinFn builtin_fn;
};

// LRM 24.7 program control task ($exit), which ends the program the calling
// thread originates in rather than the run, and from any other thread is
// ignored.
struct ProgramControlSystemSubroutineInfo {};

// LRM 20.10 severity-fixed diagnostic tasks that leave the run going. The
// descriptor names the entries its severity reports through, so the lowering
// routes the runtime call without a parallel severity enum.
struct DiagnosticSystemSubroutineInfo {
  ReportEntries report;
};

// LRM 20.10 `$fatal`, which takes a finish number before its message and ends
// the run with an implicit `$finish` after the report.
struct FatalSystemSubroutineInfo {};

// The MIR-side callee identity for the SV system task. The same closed
// namespace `BuiltinFn` carries every recognized runtime entry; descriptors
// store it directly so lowering reads `info.builtin_fn` and renders without
// a parallel SV-kind axis.
struct FileIOSystemSubroutineInfo {
  BuiltinFn builtin_fn;
};

// LRM 21.3.4.3 scan family ($sscanf / $fscanf). The kind axis tracks where
// the scanned characters come from; the scanner core is shared and only
// the source-adapter and runtime entry differ.
enum class ScanSourceKind : std::uint8_t {
  kString,
  kFile,
};

struct ScanSystemSubroutineInfo {
  ScanSourceKind source;
};

// LRM 21.3.3 string-format family. The conversion engine is shared with
// $display / $write; this descriptor only carries the axes the lowering
// pass needs to dispatch correctly: the default radix for the auto-format
// $swrite* variants, whether an explicit format string is expected
// (false for $swrite*, true for $sformat / $sformatf), and whether the
// call carries an output-var arg (true for $sformat / $swrite*, false
// for $sformatf which yields its result as the call's rvalue).
struct SFormatSystemSubroutineInfo {
  PrintRadix radix;
  bool expects_format_string;
  bool has_output_arg;
};

// LRM 20.3 simulation-time read functions. The kind selects $time (64-bit
// integer, rounded), $stime (low 32 bits) or $realtime (real, fraction kept);
// all three scale the current time from the design-global tick to the calling
// scope's time unit, so they share one runtime scaling core.
enum class TimeKind : std::uint8_t {
  kTime,
  kStime,
  kRealtime,
};

struct TimeSystemSubroutineInfo {
  TimeKind kind;
};

// LRM 20.4.3: `$timeformat` sets the design-wide `%t` display unit, precision,
// suffix, and minimum field width (or restores the defaults when called with no
// arguments).
struct TimeFormatSystemSubroutineInfo {};

// LRM 20.4.2: `$printtimescale` prints the time unit and precision of the
// design element it names, or of the one it is called in where it names none.
struct PrintTimescaleSystemSubroutineInfo {};

// LRM 21.6 command-line plusargs: `$test$plusargs` tests whether any plusarg
// starts with the user-supplied prefix; `$value$plusargs` also converts the
// matching plusarg's remainder per the format specifier and writes it to the
// output lvalue. The kind axis is what the HIR-to-MIR dispatcher branches on
// to pick the runtime helper.
enum class PlusargsKind : std::uint8_t { kTest, kValue };
struct PlusargsSystemSubroutineInfo {
  PlusargsKind kind;
};

// LRM 21.4 / 21.5 memory file transfer. `$readmem{h,b}` load a memory from a
// text file; `$writemem{h,b}` dump one to a file the load reads back. `base` is
// the digit radix (16 for the `h` forms, 2 for the `b` forms), emitted as a
// literal operand of the runtime call so each word is read / written at that
// radix. `direction` selects load vs dump: a load writes its memory argument
// (an output argument, copy-out desugared), a dump reads it (an input
// argument), which is the whole difference the statement-form lowering branches
// on.
enum class MemFileDirection : std::uint8_t { kLoad, kStore };
struct MemFileSystemSubroutineInfo {
  unsigned base;
  MemFileDirection direction;
};

// LRM 20.9 bit vector system functions: how many bits of the operand hold one
// of the values the call names, one control bit per trailing argument
// (`$countbits`), or how many hold 1 (`$countones`); and whether exactly one
// holds 1 (`$onehot`), at most one does (`$onehot0`), or any holds x or z
// (`$isunknown`).
enum class BitVectorFunction : std::uint8_t {
  kCountBits,
  kCountOnes,
  kOneHot,
  kOneHot0,
  kIsUnknown,
};

struct BitVectorSystemSubroutineInfo {
  BitVectorFunction function;
};

// LRM 20.17.1: `$system` executes its argument through the host's command
// processor as if it had been typed at the terminal and reports what the host
// answered, or, called with no argument, reaches the host with the null
// command, which runs nothing and reports whether a command processor exists.
// The standard admits it as either a task or a function, and the front end
// types it a task that still answers with a value, the one subroutine here of
// that kind; a call written as a statement discards that value like any other.
struct HostCommandSystemSubroutineInfo {};

// LRM 20.17.2: `$stacktrace` describes the calls the calling context is inside,
// out to its process. Called as a task it displays that description, and
// called as a function it answers with it as a string; what it says is the
// tool's.
struct StacktraceSystemSubroutineInfo {};

// LRM 18.13.1 -- 18.13.2 unconstrained random number functions. Both draw from
// the calling process's own generator, which is what makes the values a process
// observes independent of the order in which processes run (LRM 18.14.2). The
// kind axis is what the lowering branches on to pick the runtime entry, since
// the two differ in what they do with their arguments rather than in where the
// bits come from: `$urandom`'s optional argument re-seeds the generator before
// the draw, while `$urandom_range`'s two bound the result.
enum class RandomKind : std::uint8_t { kUrandom, kUrandomRange };
struct RandomSystemSubroutineInfo {
  RandomKind kind;
};

// LRM 20.14 probabilistic distribution functions. These carry their own
// generator state instead of drawing from a process: the seed is an `inout`
// argument, so a call both reads the design's seed variable and writes the
// advanced seed back, and the same seed always answers with the same value
// (LRM 20.14.2). That is what puts them outside the random stability model of
// LRM 18.14, whose list does not include them. The generation algorithm is
// itself part of the standard (LRM Annex N), so a seeded stream is the same one
// on every implementation. `$random` belongs here because Annex N's Table N.1
// defines it as a uniform draw over the whole signed range; its seed is
// optional, and a call that omits one has no stream of its own to advance.
enum class DistributionKind : std::uint8_t {
  kRandom,
  kUniform,
  kNormal,
  kExponential,
  kPoisson,
  kChiSquare,
  kT,
  kErlang,
};
struct DistributionSystemSubroutineInfo {
  DistributionKind kind;
};

// LRM 20.15 stochastic analysis tasks and functions, which manage the queues of
// jobs the run keeps by an integer each. Every one answers through output
// arguments, a status (Table 20-11) the last of them, and `$q_full` returns a
// value beside it.
enum class StochasticAnalysisKind : std::uint8_t {
  kInitialize,
  kAdd,
  kRemove,
  kFull,
  kExamine,
};
struct StochasticAnalysisSystemSubroutineInfo {
  StochasticAnalysisKind kind;
};

// A sampled value function whose whole answer is the sampled value itself (LRM
// 16.9.3). `$sampled` is the member that names no clocking event: it answers
// with the value its operand had in the Preponed region of the current time
// step, which is that operand read over its variables' sampled values (LRM
// 16.5.1) and nothing else. The members that compare or index across the ticks
// of a clocking event answer from more than that, and carry it.
struct SampledValueSystemSubroutineInfo {};

// What a value change function reports about the sampled value it compares
// against the most recent strictly prior tick's (LRM 16.9.3). `$rose` and
// `$fell` read only the least significant bit of each; `$stable` and `$changed`
// read the whole value, and are each other's negation.
enum class ValueChangeReading : std::uint8_t {
  kRoseToOne,
  kFellToZero,
  kUnchanged,
  kChanged,
};

// The reading decides which of the four functions a call is, so the name it
// prints under follows from it rather than being carried beside it.
[[nodiscard]] constexpr auto ValueChangeReadingName(ValueChangeReading reading)
    -> std::string_view {
  switch (reading) {
    case ValueChangeReading::kRoseToOne:
      return "$rose";
    case ValueChangeReading::kFellToZero:
      return "$fell";
    case ValueChangeReading::kUnchanged:
      return "$stable";
    case ValueChangeReading::kChanged:
      return "$changed";
  }
  return "";
}

// Whether the reading is of the least significant bit alone, which only an
// integral value has.
[[nodiscard]] constexpr auto ReadsLeastSignificantBit(
    ValueChangeReading reading) -> bool {
  switch (reading) {
    case ValueChangeReading::kRoseToOne:
    case ValueChangeReading::kFellToZero:
      return true;
    case ValueChangeReading::kUnchanged:
    case ValueChangeReading::kChanged:
      return false;
  }
  return false;
}

// A sampled value function whose answer is a comparison across two ticks of a
// clocking event (LRM 16.9.3): `$rose`, `$fell`, `$stable`, `$changed`. Both
// comparands are sampled values -- the one for the current time step, which is
// what `$sampled` answers with, and the one the clocking event's most recent
// strictly prior tick settled.
struct ValueChangeSystemSubroutineInfo {
  ValueChangeReading reading;
};

// `$past` (LRM 16.9.3): the sampled value of its first argument at the kth
// strictly prior tick of a clocking event, and that expression's default
// sampled value where that many prior ticks have not happened. It carries no
// axis of its own -- which tick it reaches is the call's own argument, and an
// absent one is the 1 the standard defaults it to.
struct PastValueSystemSubroutineInfo {};

// LRM 21.7.1 value change dump tasks, each acting on the run's one dump, and
// LRM 21.7.3 extended ones, each acting on the dump of ports one file holds or
// on every such dump: the task the call is, since what each does with its
// arguments is its own.
enum class ValueDumpTask : std::uint8_t {
  kDumpFile,
  kDumpVars,
  kDumpOff,
  kDumpOn,
  kDumpAll,
  kDumpLimit,
  kDumpFlush,
  kDumpPorts,
  kDumpPortsOff,
  kDumpPortsOn,
  kDumpPortsAll,
  kDumpPortsLimit,
  kDumpPortsFlush,
};

struct ValueDumpSystemSubroutineInfo {
  ValueDumpTask task;
};

// LRM 19.9 coverage database functions: the coverage of every covergroup type
// of the run, and naming or loading the database the run writes at its end.
// Each is a function of the coverage library, which a call reaches by name.
enum class CoverageDatabaseCall : std::uint8_t {
  kGetCoverage,
  kSetCoverageDbName,
  kLoadCoverageDb,
};

struct CoverageDatabaseSystemSubroutineInfo {
  CoverageDatabaseCall call;
};

// LRM 20.11 the assertion control tasks. `$assertcontrol` states what it does
// in its first argument and what it selects by in the three after it; every
// other one is `$assertcontrol` with those fixed and takes only the levels and
// the list, which is how the clause defines them. A selection the call leaves
// out is the clause's default, every type of Table 20-6 and every directive of
// Table 20-7, and the levels' default is 0, every level.
struct AssertionControlStatedByCall {};
struct AssertionControlFixed {
  AssertionControlType control;
  std::uint8_t types;
};

struct AssertionControlSystemSubroutineInfo {
  std::variant<AssertionControlStatedByCall, AssertionControlFixed> form;
};

using SystemSubroutineSemantic = std::variant<
    PrintSystemSubroutineInfo, TerminationSystemSubroutineInfo,
    ProgramControlSystemSubroutineInfo, DiagnosticSystemSubroutineInfo,
    FatalSystemSubroutineInfo, FileIOSystemSubroutineInfo,
    ScanSystemSubroutineInfo, SFormatSystemSubroutineInfo,
    TimeSystemSubroutineInfo, TimeFormatSystemSubroutineInfo,
    PrintTimescaleSystemSubroutineInfo, PlusargsSystemSubroutineInfo,
    MemFileSystemSubroutineInfo, BitVectorSystemSubroutineInfo,
    HostCommandSystemSubroutineInfo, StacktraceSystemSubroutineInfo,
    RandomSystemSubroutineInfo, DistributionSystemSubroutineInfo,
    StochasticAnalysisSystemSubroutineInfo, SampledValueSystemSubroutineInfo,
    ValueChangeSystemSubroutineInfo, PastValueSystemSubroutineInfo,
    ValueDumpSystemSubroutineInfo, CoverageDatabaseSystemSubroutineInfo,
    AssertionControlSystemSubroutineInfo>;

struct SystemSubroutineDesc {
  SystemSubroutineId id;
  std::string_view name;
  SystemSubroutineKind kind;
  ArgCountPolicy arg_policy;
  SystemSubroutineSemantic semantic;
  // Whether a call made for its answer also changes a state the simulator keeps
  // between calls, such as a random generator's or an open file's, or runs a
  // command outside it. What a call writes to its arguments is not part of
  // this, and a subroutine that answers nothing leaves it unstated.
  bool changes_simulator_state = false;
};

namespace detail {

inline constexpr std::array kSystemSubroutines = {
    SystemSubroutineDesc{
        .id = SystemSubroutineId{0},
        .name = "$display",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{1},
        .name = "$displayb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kBinary,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{2},
        .name = "$displayh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kHex,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{3},
        .name = "$displayo",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kOctal,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{4},
        .name = "$write",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{5},
        .name = "$writeb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kBinary,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{6},
        .name = "$writeh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kHex,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{7},
        .name = "$writeo",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kOctal,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{8},
        .name = "$fdisplay",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{9},
        .name = "$fdisplayb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kBinary,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{10},
        .name = "$fdisplayh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kHex,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{11},
        .name = "$fdisplayo",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kOctal,
                .append_newline = true,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{12},
        .name = "$fwrite",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{13},
        .name = "$fwriteb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kBinary,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{14},
        .name = "$fwriteh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kHex,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{15},
        .name = "$fwriteo",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kOctal,
                .append_newline = false,
                .is_strobe = false,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{16},
        .name = "$finish",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            TerminationSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFinish},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{17},
        .name = "$info",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic = DiagnosticSystemSubroutineInfo{.report = kInfoReport},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{18},
        .name = "$warning",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic = DiagnosticSystemSubroutineInfo{.report = kWarningReport},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{19},
        .name = "$error",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic = DiagnosticSystemSubroutineInfo{.report = kErrorReport},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{20},
        .name = "$fopen",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 2},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileOpen},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{21},
        .name = "$fclose",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileClose},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{22},
        .name = "$fgetc",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileGetc},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{23},
        .name = "$ungetc",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileUngetc},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{24},
        .name = "$fgets",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileGets},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{25},
        .name = "$fread",
        .kind = SystemSubroutineKind::kFunction,
        // LRM 21.3.4.4: integral form has 2 args; memory form supports
        // (mem, fd), (mem, fd, start), (mem, fd, start, count), and the
        // (mem, fd, , count) comma-elision shape -- all 2..4 positional.
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 4},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileRead},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{26},
        .name = "$fseek",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 3, .max_args = 3},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileSeek},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{27},
        .name = "$rewind",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileRewind},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{28},
        .name = "$ftell",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileTell},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{29},
        .name = "$feof",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileEof},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{30},
        .name = "$ferror",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileError},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{31},
        .name = "$fflush",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            FileIOSystemSubroutineInfo{.builtin_fn = BuiltinFn::kFileFlush},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{32},
        .name = "$sscanf",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = std::nullopt},
        .semantic = ScanSystemSubroutineInfo{.source = ScanSourceKind::kString},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{33},
        .name = "$fscanf",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = std::nullopt},
        .semantic = ScanSystemSubroutineInfo{.source = ScanSourceKind::kFile},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{34},
        .name = "$swrite",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            SFormatSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .expects_format_string = false,
                .has_output_arg = true},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{35},
        .name = "$swriteb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            SFormatSystemSubroutineInfo{
                .radix = PrintRadix::kBinary,
                .expects_format_string = false,
                .has_output_arg = true},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{36},
        .name = "$swriteh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            SFormatSystemSubroutineInfo{
                .radix = PrintRadix::kHex,
                .expects_format_string = false,
                .has_output_arg = true},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{37},
        .name = "$swriteo",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            SFormatSystemSubroutineInfo{
                .radix = PrintRadix::kOctal,
                .expects_format_string = false,
                .has_output_arg = true},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{38},
        .name = "$sformat",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = std::nullopt},
        .semantic =
            SFormatSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .expects_format_string = true,
                .has_output_arg = true},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{39},
        .name = "$sformatf",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            SFormatSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .expects_format_string = true,
                .has_output_arg = false},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{40},
        .name = "$strobe",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{41},
        .name = "$strobeb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kBinary,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{42},
        .name = "$strobeh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kHex,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{43},
        .name = "$strobeo",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kOctal,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kStdout},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{44},
        .name = "$time",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic = TimeSystemSubroutineInfo{.kind = TimeKind::kTime},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{45},
        .name = "$stime",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic = TimeSystemSubroutineInfo{.kind = TimeKind::kStime},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{46},
        .name = "$realtime",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic = TimeSystemSubroutineInfo{.kind = TimeKind::kRealtime},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{47},
        .name = "$fstrobe",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kDecimal,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{48},
        .name = "$fstrobeb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kBinary,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{49},
        .name = "$fstrobeh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kHex,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{50},
        .name = "$fstrobeo",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            PrintSystemSubroutineInfo{
                .radix = PrintRadix::kOctal,
                .append_newline = true,
                .is_strobe = true,
                .sink_kind = PrintSinkKind::kFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{51},
        .name = "$timeformat",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 4},
        .semantic = TimeFormatSystemSubroutineInfo{},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{52},
        .name = "$printtimescale",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic = PrintTimescaleSystemSubroutineInfo{},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{53},
        .name = "$fatal",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic = FatalSystemSubroutineInfo{},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{54},
        .name = "$test$plusargs",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic = PlusargsSystemSubroutineInfo{.kind = PlusargsKind::kTest},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{55},
        .name = "$value$plusargs",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic = PlusargsSystemSubroutineInfo{.kind = PlusargsKind::kValue},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{56},
        .name = "$readmemh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 4},
        .semantic =
            MemFileSystemSubroutineInfo{
                .base = 16, .direction = MemFileDirection::kLoad},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{57},
        .name = "$readmemb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 4},
        .semantic =
            MemFileSystemSubroutineInfo{
                .base = 2, .direction = MemFileDirection::kLoad},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{58},
        .name = "$writememh",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 4},
        .semantic =
            MemFileSystemSubroutineInfo{
                .base = 16, .direction = MemFileDirection::kStore},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{59},
        .name = "$writememb",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 4},
        .semantic =
            MemFileSystemSubroutineInfo{
                .base = 2, .direction = MemFileDirection::kStore},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{60},
        .name = "$countbits",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = std::nullopt},
        .semantic =
            BitVectorSystemSubroutineInfo{
                .function = BitVectorFunction::kCountBits},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{61},
        .name = "$countones",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            BitVectorSystemSubroutineInfo{
                .function = BitVectorFunction::kCountOnes},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{62},
        .name = "$onehot",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            BitVectorSystemSubroutineInfo{
                .function = BitVectorFunction::kOneHot},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{63},
        .name = "$onehot0",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            BitVectorSystemSubroutineInfo{
                .function = BitVectorFunction::kOneHot0},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{64},
        .name = "$isunknown",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            BitVectorSystemSubroutineInfo{
                .function = BitVectorFunction::kIsUnknown},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{65},
        .name = "$system",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic = HostCommandSystemSubroutineInfo{},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{66},
        .name = "$urandom",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic = RandomSystemSubroutineInfo{.kind = RandomKind::kUrandom},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{67},
        .name = "$urandom_range",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 2},
        .semantic =
            RandomSystemSubroutineInfo{.kind = RandomKind::kUrandomRange},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{68},
        .name = "$random",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            DistributionSystemSubroutineInfo{.kind = DistributionKind::kRandom},
        .changes_simulator_state = true,
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{69},
        .name = "$dist_uniform",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 3, .max_args = 3},
        .semantic =
            DistributionSystemSubroutineInfo{
                .kind = DistributionKind::kUniform},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{70},
        .name = "$dist_normal",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 3, .max_args = 3},
        .semantic =
            DistributionSystemSubroutineInfo{.kind = DistributionKind::kNormal},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{71},
        .name = "$dist_exponential",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            DistributionSystemSubroutineInfo{
                .kind = DistributionKind::kExponential},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{72},
        .name = "$dist_poisson",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            DistributionSystemSubroutineInfo{
                .kind = DistributionKind::kPoisson},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{73},
        .name = "$dist_chi_square",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            DistributionSystemSubroutineInfo{
                .kind = DistributionKind::kChiSquare},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{74},
        .name = "$dist_t",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            DistributionSystemSubroutineInfo{.kind = DistributionKind::kT},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{75},
        .name = "$dist_erlang",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 3, .max_args = 3},
        .semantic =
            DistributionSystemSubroutineInfo{.kind = DistributionKind::kErlang},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{76},
        .name = "$stop",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            TerminationSystemSubroutineInfo{.builtin_fn = BuiltinFn::kStop},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{77},
        .name = "$exit",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic = ProgramControlSystemSubroutineInfo{},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{78},
        .name = "$sampled",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic = SampledValueSystemSubroutineInfo{},
    },
    // The four value change functions take the expression and, where the source
    // wrote one, the clocking event to count ticks of (LRM 16.9.3). Each
    // answers with the 1'b1 / 1'b0 the standard states rather than with a value
    // of the expression's own type.
    SystemSubroutineDesc{
        .id = SystemSubroutineId{79},
        .name = "$rose",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 2},
        .semantic =
            ValueChangeSystemSubroutineInfo{
                .reading = ValueChangeReading::kRoseToOne},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{80},
        .name = "$fell",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 2},
        .semantic =
            ValueChangeSystemSubroutineInfo{
                .reading = ValueChangeReading::kFellToZero},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{81},
        .name = "$stable",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 2},
        .semantic =
            ValueChangeSystemSubroutineInfo{
                .reading = ValueChangeReading::kUnchanged},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{82},
        .name = "$changed",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 2},
        .semantic =
            ValueChangeSystemSubroutineInfo{
                .reading = ValueChangeReading::kChanged},
    },
    // `$past` takes the expression, the tick count, the expression gating the
    // clocking event, and that event -- the last three optional and elided
    // positionally, so an omitted one arrives as an absent argument rather than
    // shortening the list (LRM 16.9.3).
    SystemSubroutineDesc{
        .id = SystemSubroutineId{83},
        .name = "$past",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 4},
        .semantic = PastValueSystemSubroutineInfo{},
    },
    // LRM 21.7.1: `$dumpfile` names the file, optionally; `$dumpvars` takes
    // nothing, or the levels and then any number of instances and variables.
    SystemSubroutineDesc{
        .id = SystemSubroutineId{84},
        .name = "$dumpfile",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpFile},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{85},
        .name = "$dumpvars",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpVars},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{86},
        .name = "$dumpoff",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpOff},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{87},
        .name = "$dumpon",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpOn},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{88},
        .name = "$dumpall",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpAll},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{89},
        .name = "$dumplimit",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpLimit},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{90},
        .name = "$dumpflush",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpFlush},
    },
    // LRM 21.7.3: `$dumpports` takes instances and then a file, each
    // optional; every other task an optional file, `$dumpportslimit` a size
    // before it.
    SystemSubroutineDesc{
        .id = SystemSubroutineId{91},
        .name = "$dumpports",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpPorts},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{92},
        .name = "$dumpportsoff",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpPortsOff},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{93},
        .name = "$dumpportson",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpPortsOn},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{94},
        .name = "$dumpportsall",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            ValueDumpSystemSubroutineInfo{.task = ValueDumpTask::kDumpPortsAll},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{95},
        .name = "$dumpportslimit",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 2},
        .semantic =
            ValueDumpSystemSubroutineInfo{
                .task = ValueDumpTask::kDumpPortsLimit},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{96},
        .name = "$dumpportsflush",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 1},
        .semantic =
            ValueDumpSystemSubroutineInfo{
                .task = ValueDumpTask::kDumpPortsFlush},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{97},
        .name = "$get_coverage",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic =
            CoverageDatabaseSystemSubroutineInfo{
                .call = CoverageDatabaseCall::kGetCoverage},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{98},
        .name = "$set_coverage_db_name",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            CoverageDatabaseSystemSubroutineInfo{
                .call = CoverageDatabaseCall::kSetCoverageDbName},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{99},
        .name = "$load_coverage_db",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = 1},
        .semantic =
            CoverageDatabaseSystemSubroutineInfo{
                .call = CoverageDatabaseCall::kLoadCoverageDb},
    },
    // LRM 20.11: `$assertcontrol` takes the control type and then, each
    // optional, the types, the directives, the levels and the list; each other
    // assertion control task takes the levels and the list.
    SystemSubroutineDesc{
        .id = SystemSubroutineId{100},
        .name = "$assertcontrol",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 1, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlStatedByCall{}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{101},
        .name = "$asserton",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kOn, .types = kEveryAssertion}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{102},
        .name = "$assertoff",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kOff, .types = kEveryAssertion}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{103},
        .name = "$assertkill",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kKill, .types = kEveryAssertion}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{104},
        .name = "$assertpasson",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kPassOn, .types = kEveryAssertionAndExpect}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{105},
        .name = "$assertpassoff",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kPassOff, .types = kEveryAssertionAndExpect}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{106},
        .name = "$assertfailon",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kFailOn, .types = kEveryAssertionAndExpect}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{107},
        .name = "$assertfailoff",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kFailOff, .types = kEveryAssertionAndExpect}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{108},
        .name = "$assertnonvacuouson",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kNonvacuousOn, .types = kEveryAssertionAndExpect}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{109},
        .name = "$assertvacuousoff",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = std::nullopt},
        .semantic =
            AssertionControlSystemSubroutineInfo{
                .form = AssertionControlFixed{.control = AssertionControlType::kVacuousOff, .types = kEveryAssertionAndExpect}},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{110},
        .name = "$stacktrace",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 0, .max_args = 0},
        .semantic = StacktraceSystemSubroutineInfo{},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{111},
        .name = "$q_initialize",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 4, .max_args = 4},
        .semantic =
            StochasticAnalysisSystemSubroutineInfo{
                .kind = StochasticAnalysisKind::kInitialize},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{112},
        .name = "$q_add",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 4, .max_args = 4},
        .semantic =
            StochasticAnalysisSystemSubroutineInfo{
                .kind = StochasticAnalysisKind::kAdd},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{113},
        .name = "$q_remove",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 4, .max_args = 4},
        .semantic =
            StochasticAnalysisSystemSubroutineInfo{
                .kind = StochasticAnalysisKind::kRemove},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{114},
        .name = "$q_full",
        .kind = SystemSubroutineKind::kFunction,
        .arg_policy = ArgCountPolicy{.min_args = 2, .max_args = 2},
        .semantic =
            StochasticAnalysisSystemSubroutineInfo{
                .kind = StochasticAnalysisKind::kFull},
    },
    SystemSubroutineDesc{
        .id = SystemSubroutineId{115},
        .name = "$q_exam",
        .kind = SystemSubroutineKind::kTask,
        .arg_policy = ArgCountPolicy{.min_args = 4, .max_args = 4},
        .semantic =
            StochasticAnalysisSystemSubroutineInfo{
                .kind = StochasticAnalysisKind::kExamine},
    },
};

}  // namespace detail

[[nodiscard]] inline auto FindSystemSubroutine(std::string_view name)
    -> const SystemSubroutineDesc* {
  for (const auto& desc : detail::kSystemSubroutines) {
    if (desc.name == name) {
      return &desc;
    }
  }
  return nullptr;
}

[[nodiscard]] inline auto LookupSystemSubroutine(SystemSubroutineId id)
    -> const SystemSubroutineDesc& {
  const std::span<const SystemSubroutineDesc> view{detail::kSystemSubroutines};
  if (id.value >= view.size()) {
    throw InternalError(
        "LookupSystemSubroutine: SystemSubroutineId out of range");
  }
  return view[id.value];
}

[[nodiscard]] inline auto GetPrintInfo(const SystemSubroutineDesc& desc)
    -> const PrintSystemSubroutineInfo* {
  return std::get_if<PrintSystemSubroutineInfo>(&desc.semantic);
}

[[nodiscard]] inline auto GetDiagnosticInfo(const SystemSubroutineDesc& desc)
    -> const DiagnosticSystemSubroutineInfo* {
  return std::get_if<DiagnosticSystemSubroutineInfo>(&desc.semantic);
}

[[nodiscard]] inline auto GetFileIOInfo(const SystemSubroutineDesc& desc)
    -> const FileIOSystemSubroutineInfo* {
  return std::get_if<FileIOSystemSubroutineInfo>(&desc.semantic);
}

[[nodiscard]] inline auto GetScanInfo(const SystemSubroutineDesc& desc)
    -> const ScanSystemSubroutineInfo* {
  return std::get_if<ScanSystemSubroutineInfo>(&desc.semantic);
}

[[nodiscard]] inline auto GetSFormatInfo(const SystemSubroutineDesc& desc)
    -> const SFormatSystemSubroutineInfo* {
  return std::get_if<SFormatSystemSubroutineInfo>(&desc.semantic);
}

[[nodiscard]] inline auto GetTimeInfo(const SystemSubroutineDesc& desc)
    -> const TimeSystemSubroutineInfo* {
  return std::get_if<TimeSystemSubroutineInfo>(&desc.semantic);
}

[[nodiscard]] inline auto GetPlusargsInfo(const SystemSubroutineDesc& desc)
    -> const PlusargsSystemSubroutineInfo* {
  return std::get_if<PlusargsSystemSubroutineInfo>(&desc.semantic);
}

}  // namespace lyra::support
