#pragma once

#include <atomic>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <memory>
#include <optional>
#include <string_view>
#include <system_error>
#include <vector>

namespace lyra::runtime {

// The C stream a file was opened as, closed with it, which closes its
// descriptor.
using OpenedStream = std::unique_ptr<std::FILE, decltype(&std::fclose)>;

// A file the design reads and writes through one descriptor (LRM 21.3): one
// position for both (LRM 21.3.5), and one byte of pushback (LRM 21.3.4.1).
//
// What the design writes is held here until it is handed to the descriptor:
// when the buffer is full, when the design asks for it (LRM 21.3.6), when
// the file is read, positioned or closed, when the run ends, and whenever
// something else is about to write the same destination. How much of it an
// output call has finished writing is published as it is written, so that an
// ending the process can still act on -- a fault, a checker's report, a
// refused request for memory, a stop's ending -- hands that part over with
// `write` alone, which is what a signal handler may call where it may call no
// library; a crash may have stopped the design's thread anywhere. An ending
// nothing can act on loses at most what the buffer holds.
//
// Every operation on the file is an output operation of the design
// (`OutputOperation`), which does nothing once the design's thread has let go
// of its output for an ending: that ending then hands over what the file
// holds, and nothing changes it meanwhile. A hand-over an ending's request
// interrupts, on a descriptor that may never take what it is offered, keeps
// what it has not handed over and leaves, so the request is taken.
//
// Foreign code (LRM 35) writes the C library's stream on the same descriptor,
// where there is one. Each side hands what it holds over before the other
// writes: this file's bytes before foreign code runs, and the stream's before
// the design next writes, so what the two print comes out in the order it was
// printed. Where both hold bytes, the file's were written first: a stop left
// them on the way into foreign code, and a stop's ending hands them over
// before the stream's. What foreign code writes once the design's output is
// cut is the C library's alone, and no operation of the design's holds it
// back.
//
// What the descriptor refuses -- bytes handed over, a read, a move of the
// position -- is kept until an operation on the file takes it, as C's stdio
// keeps a stream's error indicator: a hand-over the design did not ask for,
// before a report on the error stream or before foreign code runs, is then
// reported by the next operation the design asks for on the file. Bytes the
// descriptor refused are dropped, as stdio drops them, since the design has no
// way to hold them back.
class File {
 public:
  // What a read answers at the end of the file.
  static constexpr int kEndOfFile = -1;

  // What the descriptor refused, and whether that lost output the design
  // wrote.
  struct Refusal {
    std::error_code code;
    bool lost_output = false;
  };

  // A file on `fd`, holding what the design writes in `capacity` bytes before
  // handing it over; a capacity of zero hands every write over at once.
  // `c_stream` is the C library's stream foreign code may write on the same
  // descriptor, or null where none does.
  File(
      int fd, bool permits_read, bool permits_write, std::size_t capacity,
      std::FILE* c_stream);
  ~File();
  File(const File&) = delete;
  auto operator=(const File&) -> File& = delete;
  File(File&&) = delete;
  auto operator=(File&&) -> File& = delete;

  [[nodiscard]] auto PermitsRead() const -> bool;
  [[nodiscard]] auto PermitsWrite() const -> bool;

  void Write(std::string_view text);

  // The next byte, taken or only looked at, or the end of the file; a read
  // the descriptor refused answers the same, and leaves the file not at its
  // end.
  auto Take() -> int;
  auto Peek() -> int;

  // Makes `byte` the next one read, and the file no longer at its end
  // (LRM 21.3.8); refused where one is already pushed back.
  auto Unget(char byte) -> bool;

  // Moves the position, `whence` being SEEK_SET, SEEK_CUR or SEEK_END, which
  // cancels any pushback (LRM 21.3.5). False where the descriptor refused.
  auto Seek(std::int64_t offset, int whence) -> bool;

  // The position the next read or write acts at, or nothing where the
  // descriptor has none.
  auto Tell() -> std::optional<std::int64_t>;

  // Whether a read has found nothing left (LRM 21.3.8).
  [[nodiscard]] auto AtEnd() const -> bool;

  // What the design wrote reaches the descriptor, or, where an ending asked
  // for the output meanwhile, as much of it as the descriptor took, the rest
  // kept. Answers whether the file now holds none of it: false where such a
  // request left some kept, or the output is cut.
  auto HandOver() -> bool;

  // Foreign code is about to run, and may write this descriptor's C stream.
  void BeforeForeignCodeRuns();

  // What finished output calls wrote reaches the descriptor, with `write`
  // alone. An ending has nobody to tell what the descriptor refuses.
  void DeliverFinished() noexcept;

  // What foreign code left in the C stream reaches the descriptor, for a
  // stop's ending, which has nobody to tell what the stream refuses. It takes
  // the stream's lock, so no signal handler may call it.
  void DeliverCStream() noexcept;

  // The first refusal the descriptor gave since the last one was taken, or
  // nothing.
  auto TakeRefusal() -> Refusal;

  // The design has been told that this file lost output, by `$ferror`
  // answering it a refusal that lost some (LRM 21.3.7).
  void ClearUntoldLoss();

  // The first refusal that lost written output since the design was last
  // told, or nothing.
  auto TakeUntoldLoss() -> std::error_code;

 private:
  void KeepRefusal(Refusal refused);
  // A refusal of written output, kept as a refusal too.
  void KeepLoss(std::error_code refused);
  // What the C stream holds reaches the descriptor, where foreign code may
  // have written it.
  void DrainCStream();
  // Positions the descriptor at the next byte the design reads and drops what
  // was read ahead, so a write lands there. The buffer holds the design's
  // writes or what was read ahead, never both: a write first drops the read
  // ahead, and a read first hands the writes over.
  void StopReading();
  // Makes the next byte readable, or answers false at the end of the file.
  auto ReadAhead() -> bool;
  // How many bytes the design has not read of what was taken from the
  // descriptor, pushback included.
  [[nodiscard]] auto Unread() const -> std::int64_t;

  int fd_;
  bool permits_read_;
  bool permits_write_;
  std::FILE* c_stream_;
  bool c_stream_may_hold_ = false;
  std::vector<char> buffer_;
  // The bytes of `buffer_` read ahead and not yet taken, while reading.
  std::size_t read_begin_ = 0;
  std::size_t read_end_ = 0;
  // The bytes of `buffer_` output calls have finished writing, while writing.
  std::atomic<std::size_t> finished_ = 0;
  std::optional<char> putback_;
  bool at_end_ = false;
  Refusal refused_;
  std::error_code untold_loss_;
};

}  // namespace lyra::runtime
