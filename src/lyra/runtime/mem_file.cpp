#include "lyra/runtime/mem_file.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <fstream>
#include <limits>
#include <memory>
#include <optional>
#include <span>
#include <sstream>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/signal_watcher.hpp"
#include "lyra/value/enumeration.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/string.hpp"
#include "lyra/value/unpacked_range.hpp"

namespace lyra::runtime {

namespace {

enum class Direction : std::uint8_t { kLoad, kStore };

auto TaskName(unsigned base, Direction dir) -> std::string_view {
  const bool store = dir == Direction::kStore;
  if (base == 2U) {
    return store ? "$writememb" : "$readmemb";
  }
  return store ? "$writememh" : "$readmemh";
}

// A file the task could not read or write is the design's to answer for, and
// the run goes on (LRM 21.4), so the report is an error or a warning made at
// the call of the task, never a fatal one.
template <typename... Args>
void Warn(
    RuntimeEffects& runtime, base::DiagFormatFor<Args...> format,
    Args&&... args) {
  runtime.Diagnostic().Report(
      Severity::kWarning,
      base::DiagMessage(format, std::forward<Args>(args)...));
}

template <typename... Args>
void Error(
    RuntimeEffects& runtime, base::DiagFormatFor<Args...> format,
    Args&&... args) {
  runtime.Diagnostic().Report(
      Severity::kError, base::DiagMessage(format, std::forward<Args>(args)...));
}

// Reads the whole named file, or emits a "cannot open" error and returns
// nullopt. A missing input file is not fatal (LRM 21.4).
auto SlurpFile(
    RuntimeEffects& runtime, const value::String& filename, unsigned base)
    -> std::optional<std::string> {
  std::ifstream in{std::string{filename.View()}};
  if (!in.is_open()) {
    Error(
        runtime, "'{}' cannot open the file '{}'",
        TaskName(base, Direction::kLoad), filename.View());
    return std::nullopt;
  }
  std::ostringstream contents;
  contents << in.rdbuf();
  return contents.str();
}

// Opens the named file for writing (truncating any existing content, LRM 21.5),
// or emits a "cannot open" error and returns nullopt.
auto CreateFile(
    RuntimeEffects& runtime, const value::String& filename, unsigned base)
    -> std::optional<std::ofstream> {
  std::ofstream out{std::string{filename.View()}};
  if (!out.is_open()) {
    Error(
        runtime, "'{}' cannot open the file '{}'",
        TaskName(base, Direction::kStore), filename.View());
    return std::nullopt;
  }
  return out;
}

// Splits the file text into tokens, dropping `//`-to-end-of-line and `/* */`
// comments and any whitespace between tokens. A token is a maximal run of
// non-whitespace, non-comment characters -- either an `@address` directive or a
// data word.
auto Tokenize(std::string_view text) -> std::vector<std::string> {
  std::vector<std::string> tokens;
  std::string current;
  const auto flush = [&] {
    if (!current.empty()) {
      tokens.push_back(current);
      current.clear();
    }
  };
  std::size_t i = 0;
  while (i < text.size()) {
    const char c = text[i];
    if (c == '/' && i + 1 < text.size() && text[i + 1] == '/') {
      flush();
      i += 2;
      while (i < text.size() && text[i] != '\n') ++i;
      continue;
    }
    if (c == '/' && i + 1 < text.size() && text[i + 1] == '*') {
      flush();
      i += 2;
      while (i + 1 < text.size()) {
        if (text[i] == '*' && text[i + 1] == '/') break;
        ++i;
      }
      i += 2;
      continue;
    }
    if (c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' ||
        c == '\v') {
      flush();
      ++i;
      continue;
    }
    current.push_back(c);
    ++i;
  }
  flush();
  return tokens;
}

// Parses an `@hexaddr` directive (the leading `@` assumed) to its numeric
// value, or emits a malformed-address error and returns nullopt.
auto ParseAtAddress(
    RuntimeEffects& runtime, unsigned base, const std::string& token)
    -> std::optional<std::int64_t> {
  const std::string_view digits = std::string_view{token}.substr(1);
  if (!value::IsDigits(value::DigitRadix::kHex, digits)) {
    Error(
        runtime, "'{}' read a malformed address '{}'",
        TaskName(base, Direction::kLoad), token);
    return std::nullopt;
  }
  value::LongInt address;
  value::FromDigits(address, value::DigitRadix::kHex, digits);
  return address.ToInt64();
}

// LRM 21.4.2: whether the number a token writes is the value of a member. It
// is the number the file writes, read at the width its digits take, so a digit
// a word of the type would lose still counts; over a 2-state base an x or z
// digit is 0.
auto IsMemberNumber(
    const value::Enumeration& members, std::string_view token, unsigned base)
    -> bool {
  const value::DigitRadix radix = MemoryRadix(base);
  const auto digits = static_cast<std::uint64_t>(
      std::ranges::count_if(token, [](char c) { return c != '_'; }));
  const value::StateDomain domain = members.four_state
                                        ? value::StateDomain::kFourState
                                        : value::StateDomain::kTwoState;
  const value::IntegralShape written{
      .width = std::max(digits * value::BitsPerDigit(radix), members.width),
      .domain = domain};
  value::WrittenWords number(written);
  value::FromDigits(number.MutableView(), radix, token);
  value::WrittenWords word({.width = members.width, .domain = domain});
  value::Convert(word.MutableView(), number.View());
  value::WrittenWords kept(written);
  value::Convert(kept.MutableView(), word.View());
  return value::CaseEqual(kept.View(), number.View()) &&
         members.PositionOf(word.View()).has_value();
}

// Whether a token is a word of a memory whose words take `values`, reporting
// why not where it is not; a load reads nothing after such a token (LRM 21.4,
// 21.4.2).
auto AdmitWord(
    RuntimeEffects& runtime, const WordValues& values, unsigned base,
    const std::string& token) -> bool {
  if (!value::IsDigits(MemoryRadix(base), token)) {
    Error(
        runtime, "'{}' read a malformed data word '{}'",
        TaskName(base, Direction::kLoad), token);
    return false;
  }
  return std::visit(
      Overloaded{
          [](const AnyNumber&) { return true; },
          [&](const MemberValues& only) {
            if (IsMemberNumber(only.members, token, base)) {
              return true;
            }
            Error(
                runtime,
                "'{}' read the word '{}', which is no member of the memory's "
                "enumeration",
                TaskName(base, Direction::kLoad), token);
            return false;
          }},
      values);
}

// Whether a token of a memory file is an `@address` rather than a data word
// (LRM 21.4).
auto IsAddress(std::string_view token) -> bool {
  return token.front() == '@';
}

// The numbers an address of a memory can be, `lowest` to `highest` in the order
// the memory counts them. A number outside them is taken as the one its low
// bits make, as an associative array casts an index to its index type (LRM
// 7.8.4). An address is worked with as its rank, how far above the lowest it
// lies, so a signed and an unsigned order are compared alike, and stepping
// from the last 64-bit address is no overflow.
struct AddressSpace {
  std::int64_t lowest = std::numeric_limits<std::int64_t>::min();
  std::int64_t highest = std::numeric_limits<std::int64_t>::max();

  // The numbers are as many as a power of two, so the distance between the ends
  // is the mask that wraps a number into them.
  [[nodiscard]] auto Rank(std::int64_t address) const -> std::uint64_t {
    const auto from = static_cast<std::uint64_t>(lowest);
    return (static_cast<std::uint64_t>(address) - from) &
           (static_cast<std::uint64_t>(highest) - from);
  }
  [[nodiscard]] auto At(std::uint64_t rank) const -> std::int64_t {
    return static_cast<std::int64_t>(static_cast<std::uint64_t>(lowest) + rank);
  }
};

// The addresses a memory has, as ranks -- the highest a step below the lowest
// where it has none -- and the one a call naming no address starts at.
struct MemoryAddresses {
  AddressSpace space;
  std::uint64_t lowest = 0;
  std::uint64_t highest = 0;
  std::uint64_t start = 0;
};

// The addresses of a memory that has `low` to `high`. A call or a file may name
// a number the memory does not have.
auto AddressesFrom(std::int64_t low, std::int64_t high) -> MemoryAddresses {
  const AddressSpace space;
  return {
      .space = space,
      .lowest = space.Rank(low),
      .highest = space.Rank(high),
      .start = space.Rank(low)};
}

// The addresses of an associative array, one for each number of its index type.
// No clause says where a call naming none starts in one, and it starts at 0, as
// in every other memory of no declared range.
auto AddressesByKey(std::int64_t lowest, std::int64_t highest)
    -> MemoryAddresses {
  const AddressSpace space{.lowest = lowest, .highest = highest};
  return {
      .space = space,
      .lowest = space.Rank(lowest),
      .highest = space.Rank(highest),
      .start = space.Rank(0)};
}

// The addresses a call reaches, as ranks: from the first toward the last, and
// the bounds an address in the file has to lie in (LRM 21.4, 21.5).
struct AddressRun {
  std::uint64_t first;
  std::uint64_t last;
  std::uint64_t lowest;
  std::uint64_t highest;

  // The address after `rank` on the way to the last, none past the end.
  [[nodiscard]] auto After(std::uint64_t rank) const
      -> std::optional<std::uint64_t> {
    if (rank == last) return std::nullopt;
    return first <= last ? rank + 1 : rank - 1;
  }
  [[nodiscard]] auto Holds(std::uint64_t rank) const -> bool {
    return rank >= lowest && rank <= highest;
  }
};

// The addresses a call names -- none, a start, or a start and a finish -- or
// nothing where one of them holds x or z.
auto KnownAddresses(std::span<const value::Position> addresses)
    -> std::optional<std::vector<std::int64_t>> {
  std::vector<std::int64_t> numbers;
  numbers.reserve(addresses.size());
  for (const value::Position& address : addresses) {
    if (address.HasUnknown()) return std::nullopt;
    numbers.push_back(address.ToInt64());
  }
  return numbers;
}

}  // namespace

auto RenderedMemoryWord(const value::ConstIntegralView& word, unsigned base)
    -> std::string {
  value::FormatSpec spec;
  spec.kind = base == 2U ? value::FormatKind::kBinary : value::FormatKind::kHex;
  return value::FormatIntegralOperand(spec, word, nullptr);
}

// What one task asked for and the words it moves.
struct MemoryWords::State {
  // Where the words come from and go: the file of radix-`base` words a memory
  // task names (LRM 21.4, 21.5), or the next `count` words of `width` bits the
  // open file `fd` holds, as `$fread` reads them (LRM 21.3.4.4), which answers
  // how many bytes it read.
  struct TextFile {
    RuntimeEffects* runtime;
    value::String filename;
    unsigned base;
  };
  struct OpenFile {
    FileTable* files;
    std::int64_t fd;
    std::int64_t count;
    std::uint64_t width;
    std::int64_t bytes_read = 0;
  };

  WordValues values;
  std::variant<TextFile, OpenFile> source;
  std::vector<value::UnpackedRange> dims;
  // The addresses the call names, which may be none, or nothing where one holds
  // x or z.
  std::optional<std::vector<std::int64_t>> named;

  // The addresses of the memory a dump writes, where it is addressed by key.
  std::optional<MemoryAddresses> keyed;

  // One word of a task: the address it names, which leaf of that address it is
  // where an address expands to several, and its text -- the token a load
  // read, the bytes `$fread` read, or the word a dump writes.
  struct Text {
    std::int64_t address;
    std::size_t ordinal;
    std::string text;
  };
  std::vector<Text> words;

  // The file a dump writes.
  [[nodiscard]] auto Dumped() -> TextFile& {
    auto* text = std::get_if<TextFile>(&source);
    if (text == nullptr) {
      throw InternalError(
          "memory words: a dump is asked of the words $fread read -- please "
          "report this as a bug");
    }
    return *text;
  }

  // The run of `memory` the call reaches, none where an address it names holds
  // x or z.
  [[nodiscard]] auto RunOver(const MemoryAddresses& memory) const
      -> std::optional<AddressRun>;

  // The words of a memory whose every address expands to `inner_count` leaves.
  void Read(const MemoryAddresses& memory, std::size_t inner_count);
  void ReadText(
      TextFile& file, const MemoryAddresses& memory, std::size_t inner_count);
  void ReadBytes(OpenFile& file, const MemoryAddresses& memory);
  void Plan(const MemoryAddresses& memory, std::size_t inner_count);
};

// A start named alone runs upward toward the memory's highest address, and a
// call naming none leaves the file free to name any the memory has (LRM 21.4).
auto MemoryWords::State::RunOver(const MemoryAddresses& memory) const
    -> std::optional<AddressRun> {
  if (!named.has_value()) return std::nullopt;
  const std::vector<std::int64_t>& at = *named;
  const std::uint64_t first =
      at.empty() ? memory.start : memory.space.Rank(at[0]);
  const std::uint64_t last = at.size() > 1 ? memory.space.Rank(at[1])
                                           : std::max(first, memory.highest);
  return AddressRun{
      .first = first,
      .last = last,
      .lowest = at.empty() ? memory.lowest : std::min(first, last),
      .highest = std::max(first, last)};
}

MemoryWords::MemoryWords(
    RuntimeEffects& runtime, WordValues values, const value::String& filename,
    std::span<const std::int64_t> ranges,
    std::span<const value::Position> addresses, std::int64_t base)
    : state_(
          std::make_unique<State>(State{
              .values = std::move(values),
              .source =
                  State::TextFile{
                      .runtime = &runtime,
                      .filename = filename,
                      .base = static_cast<unsigned>(base)},
              .dims = value::UnpackedRangesOf(ranges),
              .named = KnownAddresses(addresses),
              .keyed = std::nullopt,
              .words = {}})) {
}

MemoryWords::MemoryWords(
    FileTable& files, std::int64_t fd, std::span<const std::int64_t> ranges,
    std::span<const value::Position> addresses, std::int64_t count,
    std::int64_t width)
    : state_(
          std::make_unique<State>(State{
              .values = AnyNumber{},
              .source =
                  State::OpenFile{
                      .files = &files,
                      .fd = fd,
                      .count = count,
                      .width = static_cast<std::uint64_t>(width)},
              .dims = value::UnpackedRangesOf(ranges),
              .named = KnownAddresses(addresses),
              .keyed = std::nullopt,
              .words = {}})) {
}
MemoryWords::MemoryWords(MemoryWords&&) noexcept = default;
auto MemoryWords::operator=(MemoryWords&&) noexcept -> MemoryWords& = default;
MemoryWords::~MemoryWords() = default;

void MemoryWords::ReadGrid(base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  const std::span<const value::UnpackedRange> dims = state_->dims;
  state_->Read(
      AddressesFrom(dims.front().Low(), dims.front().High()),
      value::ElementsSpanned(dims.subspan(1)));
}

void MemoryWords::ReadDense(std::int64_t count, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  state_->Read(AddressesFrom(0, count - 1), 1);
}

void MemoryWords::ReadKeyed(
    std::int64_t lowest, std::int64_t highest, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  state_->Read(AddressesByKey(lowest, highest), 1);
}

void MemoryWords::PlanGrid() {
  const std::span<const value::UnpackedRange> dims = state_->dims;
  state_->Plan(
      AddressesFrom(dims.front().Low(), dims.front().High()),
      value::ElementsSpanned(dims.subspan(1)));
}

void MemoryWords::PlanDense(std::int64_t count) {
  state_->Plan(AddressesFrom(0, count - 1), 1);
}

void MemoryWords::PlanKeyed(std::int64_t lowest, std::int64_t highest) {
  state_->keyed = AddressesByKey(lowest, highest);
}

auto MemoryWords::Count() const -> std::int64_t {
  return static_cast<std::int64_t>(state_->words.size());
}

auto MemoryWords::Ordinal(std::int64_t k, std::int64_t dimension) const
    -> std::int64_t {
  const State::Text& word = state_->words.at(static_cast<std::size_t>(k));
  const std::span<const value::UnpackedRange> dims = state_->dims;
  if (dims.empty()) {
    return word.address;
  }
  const auto d = static_cast<std::size_t>(dimension);
  const std::int64_t address =
      d == 0 ? word.address
             : dims[d].Low() +
                   static_cast<std::int64_t>(
                       value::AscendingPositionIn(dims, d, word.ordinal));
  return dims[d].ToOrdinal(address);
}

auto MemoryWords::Key(std::int64_t k) const -> std::int64_t {
  return state_->words.at(static_cast<std::size_t>(k)).address;
}

auto MemoryWords::BytesRead() const -> std::int64_t {
  const auto* file = std::get_if<State::OpenFile>(&state_->source);
  return file == nullptr ? 0 : file->bytes_read;
}

void MemoryWords::Word(std::int64_t k, const value::IntegralView& out) const {
  const std::string& text = state_->words.at(static_cast<std::size_t>(k)).text;
  std::visit(
      Overloaded{
          [&](const State::TextFile& file) {
            value::FromDigits(out, MemoryRadix(file.base), text);
          },
          // LRM 21.3.4.4: the bytes most significant first, a word the file
          // ended inside holding zeros in the bytes it lacked, truncated to
          // the word's width.
          [&](const State::OpenFile&) { value::FromBytes(out, text); }},
      state_->source);
}

void MemoryWords::Put(std::int64_t k, const value::ConstIntegralView& word) {
  state_->words.at(static_cast<std::size_t>(k)).text =
      RenderedMemoryWord(word, state_->Dumped().base);
}

void MemoryWords::PutKeyed(
    std::int64_t key, const value::ConstIntegralView& word) {
  const MemoryAddresses& memory = state_->keyed.value();
  const std::optional<AddressRun> run = state_->RunOver(memory);
  if (!run || !run->Holds(memory.space.Rank(key))) return;
  state_->words.push_back(
      State::Text{
          .address = key,
          .ordinal = 0,
          .text = RenderedMemoryWord(word, state_->Dumped().base)});
}

void MemoryWords::Commit(base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  const OutputOperation operation;
  if (operation.OutputCut()) return;
  State& state = *state_;
  const State::TextFile& file = state.Dumped();
  if (!state.named.has_value()) {
    Warn(
        *file.runtime,
        "'{}' was given an address holding x or z, and no file was written",
        TaskName(file.base, Direction::kStore));
    return;
  }
  auto out = CreateFile(*file.runtime, file.filename, file.base);
  if (!out) return;
  // An associative memory's entries are written each as an `@key` line before
  // its word, in key order, so a sparse array round-trips through a load (LRM
  // 21.5.3).
  for (const State::Text& word : state.words) {
    if (state.keyed.has_value()) {
      value::WrittenWords key(
          {.width = 64, .domain = value::StateDomain::kTwoState});
      value::FromInt(key.MutableView(), word.address);
      *out << '@' << RenderedMemoryWord(key.View(), 16U) << '\n';
    }
    *out << word.text << '\n';
  }
}

void MemoryWords::State::Read(
    const MemoryAddresses& memory, std::size_t inner_count) {
  std::visit(
      Overloaded{
          [&](TextFile& text) { ReadText(text, memory, inner_count); },
          [&](OpenFile& file) {
            // `$fread` reads a memory of one dimension (LRM 21.3.4.4), whose
            // every address is one word.
            if (inner_count != 1) {
              throw InternalError(
                  "memory words: $fread reads a memory of more than one "
                  "dimension -- please report this as a bug");
            }
            ReadBytes(file, memory);
          }},
      source);
}

void MemoryWords::State::ReadBytes(
    OpenFile& file, const MemoryAddresses& memory) {
  const std::optional<AddressRun> run = RunOver(memory);
  file.bytes_read = file.files->ReadMemoryWords(
      file.fd, file.width, memory.lowest, memory.highest,
      run ? std::optional{run->first} : std::nullopt, file.count,
      [&](std::uint64_t rank, std::span<const char> bytes) {
        words.push_back(
            Text{
                .address = memory.space.At(rank),
                .ordinal = 0,
                .text = std::string(bytes.begin(), bytes.end())});
      });
}

void MemoryWords::State::ReadText(
    TextFile& file, const MemoryAddresses& memory, std::size_t inner_count) {
  RuntimeEffects* runtime = file.runtime;
  const unsigned base = file.base;
  // The addresses index the highest dimension.
  const std::optional<AddressRun> named_run = RunOver(memory);
  if (!named_run) {
    Warn(
        *runtime,
        "'{}' was given an address holding x or z, and no word was loaded",
        TaskName(base, Direction::kLoad));
    return;
  }
  const AddressRun& run = *named_run;
  const auto text = SlurpFile(*runtime, file.filename, base);
  if (!text) return;

  std::optional<std::uint64_t> cursor = run.first;

  const std::vector<std::string> tokens = Tokenize(*text);
  std::size_t inner = 0;
  bool reported_outside = false;
  for (const std::string& token : tokens) {
    if (IsAddress(token)) {
      const auto a = ParseAtAddress(*runtime, base, token);
      if (!a) return;
      const std::uint64_t rank = memory.space.Rank(*a);
      if (!run.Holds(rank)) {
        Error(
            *runtime,
            "'{}' read the address '{}', which is outside the load range",
            TaskName(base, Direction::kLoad), token);
        return;
      }
      cursor = rank;
      inner = 0;
      continue;
    }

    if (!cursor.has_value()) break;

    // An address is an index into the memory (LRM 21.4), and a write at one
    // the memory does not hold performs no operation (LRM 7.4.5), so a range
    // reaching past the memory loads what lies inside it and still reads the
    // words the file gives the rest. That clause lets a tool warn, and a load
    // is told once, at its first word stored nowhere: a file addressing bytes
    // of a memory of wider rows loses all of it this way (LRM 21.4.3).
    if (!AdmitWord(*runtime, values, base, token)) return;
    if (*cursor >= memory.lowest && *cursor <= memory.highest) {
      words.push_back(
          Text{
              .address = memory.space.At(*cursor),
              .ordinal = inner,
              .text = token});
    } else if (!reported_outside) {
      Warn(
          *runtime,
          "'{}' read a word for an address outside the memory, which has size "
          "{} and starts at address {}; every such word is dropped",
          TaskName(base, Direction::kLoad), memory.highest - memory.lowest + 1,
          memory.space.At(memory.lowest));
      reported_outside = true;
    }
    if (++inner == inner_count) {
      cursor = run.After(*cursor);
      inner = 0;
    }
  }

  // LRM 21.4: a start/finish range with no in-file addresses must be filled
  // exactly; a word-count mismatch is a warning, not an error. The comparison
  // is between the file and the range, so every data word the file holds
  // counts, loaded or not. The addresses the words fill are what is compared,
  // since a range can span more words than a 64-bit number counts.
  if (named->size() > 1 && std::ranges::none_of(tokens, IsAddress)) {
    const std::uint64_t filled = tokens.size() / inner_count;
    const std::uint64_t past_the_first = run.highest - run.lowest;
    const bool fewer = filled <= past_the_first;
    const bool more = !fewer && (filled - 1 > past_the_first ||
                                 tokens.size() % inner_count != 0);
    if (fewer || more) {
      Warn(
          *runtime,
          "'{}' read a file holding {} words, {} than its address range "
          "takes",
          TaskName(base, Direction::kLoad), tokens.size(),
          fewer ? "fewer" : "more");
    }
  }
}

void MemoryWords::State::Plan(
    const MemoryAddresses& memory, std::size_t inner_count) {
  // Only the addresses the memory holds are written, since an address is an
  // index into it and a read at one it does not hold names no element (LRM
  // 7.4.5).
  const std::optional<AddressRun> run = RunOver(memory);
  if (!run) return;
  const std::uint64_t lowest = std::max(run->lowest, memory.lowest);
  const std::uint64_t end = std::min(run->highest, memory.highest) + 1;
  const bool ascending = run->first <= run->last;
  for (std::uint64_t i = lowest; i < end; ++i) {
    const std::uint64_t rank = ascending ? i : end - 1 - (i - lowest);
    for (std::size_t ordinal = 0; ordinal < inner_count; ++ordinal) {
      words.push_back(
          Text{
              .address = memory.space.At(rank),
              .ordinal = ordinal,
              .text = {}});
    }
  }
}

auto ReadMem(
    RuntimeEffects& runtime, const value::String& filename,
    std::span<const std::int64_t> ranges,
    std::span<const value::Position> addresses, std::int64_t base)
    -> MemoryWords {
  return {runtime, AnyNumber{}, filename, ranges, addresses, base};
}
auto ReadMem(
    RuntimeEffects& runtime, const value::Enumeration& members,
    const value::String& filename, std::span<const std::int64_t> ranges,
    std::span<const value::Position> addresses, std::int64_t base)
    -> MemoryWords {
  return {runtime, MemberValues{members}, filename, ranges, addresses, base};
}
auto WriteMem(
    RuntimeEffects& runtime, const value::String& filename,
    std::span<const std::int64_t> ranges,
    std::span<const value::Position> addresses, std::int64_t base)
    -> MemoryWords {
  return {runtime, AnyNumber{}, filename, ranges, addresses, base};
}

}  // namespace lyra::runtime
