#pragma once

#include <cstdint>
#include <memory>
#include <optional>

#include "lyra/runtime/closure.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::runtime {

// What decides whether reaching a wait is an event for it, held while the
// procedure waits there: what the wait watches, which an event control
// compares from where the wait began -- an expression's value, or how many
// times the object an event names has been triggered (LRM 15.5.2) -- and the
// `iff` qualifier where the source wrote one, which is read when what is
// watched moves and not when the qualifier itself does (LRM 9.4.2, 9.4.2.3).
// Where the write that reaches the wait tells the change by itself, nothing is
// watched and the qualifier is all there is to read.
//
// Both live no longer than the wait. A change while the procedure is not parked
// at the event control is not one it reports, and the control measures from
// what its expression is worth when the procedure reaches it again -- which is
// what the standard requires of a procedure that has left and re-reached the
// control.
//
// Whoever asks runs the expression and the qualifier, so asking is done either
// by the change -- for an evaluation that only reads storage, which nothing
// can tell from the waiting process running it (LRM 4.7) -- or by the waiting
// process, whose evaluation the change schedules (LRM 4.5); an evaluation that
// can call, write or fail is only ever the waiting process's.
//
// What is watched is the expression's watch, which the compiler builds for it:
// asked to arm, it takes what the expression is worth now as the baseline;
// asked otherwise, it answers whether the expression moved the way the control
// asks for -- a change anywhere in its value, or the edge its least significant
// bit makes -- and advances the baseline either way (LRM 9.4.2). A candidate
// that does not fire still advances it, so consecutive comparisons are between
// consecutive observed states. The comparison is the expression's type's own,
// compiled with it; nothing here knows the type.
class ArmedObservation {
 public:
  // Whose read the watch is: the design's, an expression its source wrote, or
  // the tool's own, of a part an implicit sensitivity reads, which says
  // nothing a read by the design would -- an entry an associative array no
  // longer holds is no event of the design's to report (LRM 7.8.6).
  enum class Reader : std::uint8_t { kTheDesign, kTheTool };

  // An expression that is watched: its watch, whose read that is, and whether
  // it has a value to compare against, which it has once first evaluated.
  struct Watched {
    OwnedClosure<support::WatchSignature> watch;
    Reader reader;
    bool armed = false;
  };

  // The qualifier answers whether it holds, its value already reduced to LRM
  // 12.4 truth where the expression is compiled.
  ArmedObservation(
      std::optional<Watched> watched,
      std::optional<OwnedClosure<support::ConditionSignature>> condition);

  ArmedObservation(const ArmedObservation&) = delete;
  auto operator=(const ArmedObservation&) -> ArmedObservation& = delete;
  ArmedObservation(ArmedObservation&&) = delete;
  auto operator=(ArmedObservation&&) -> ArmedObservation& = delete;
  ~ArmedObservation();

  // Takes what the expression is worth now as what later changes are measured
  // from: where the wait begins, and again where a stopped process starts
  // waiting afresh (LRM 9.7). With nothing watched there is nothing to take.
  void Arm() {
    if (!watched_.has_value()) {
      return;
    }
    // Told it is arming, the watch only takes its baseline, so what it
    // answers then is no event.
    Ask(*watched_, true);
    watched_->armed = true;
  }

  // Leaves the observation with nothing to compare against, for a wait whose
  // process re-arms it on its next evaluation rather than wherever the restart
  // is asked for.
  void Disarm() {
    if (watched_.has_value()) {
      watched_->armed = false;
    }
  }

  // Whether the candidacy being asked about is an event for this wait.
  //
  // The watched expression is read first and unconditionally, because the
  // qualifier gates the event and not the watching: a change it holds back is
  // still a change, and the baseline has to advance to it or the wait goes on
  // comparing against a value the design has left behind.
  [[nodiscard]] auto Fires() -> bool {
    return Moved() && (!condition_.has_value() || (*condition_)());
  }

 private:
  friend class Observation;

  // Whether what is watched moved, which with nothing watched the candidacy
  // says already. A watch with nothing to compare against arms instead, which
  // is no event: a change is measured from a value the wait has seen.
  [[nodiscard]] auto Moved() -> bool {
    if (!watched_.has_value()) {
      return true;
    }
    if (!watched_->armed) {
      Arm();
      return false;
    }
    return Ask(*watched_, false);
  }

  // Runs the watch of `watched`, to arm it or for its answer as `arming` says,
  // as its reader reads.
  static auto Ask(Watched& watched, bool arming) -> bool;

  std::optional<Watched> watched_;
  std::optional<OwnedClosure<support::ConditionSignature>> condition_;
  // How many observations hold it, as Rust's `Rc` counts its holders in the
  // allocation it points at: a run is one thread, so a plain count serves,
  // and each holder is one pointer.
  std::uint32_t holders_ = 0;
};

// What a wait carries an observation as. One event expression has one
// observation however many places watch for it, and it lives as long as the
// wait rather than as long as the statement that reached the control, so
// whatever is watching holds it between them and none of them owns it.
//
// One factory per form the language distinguishes. Watching nothing is an event
// control whose event a write tells by itself (LRM 9.4.2), or the implicit
// sensitivity of an `always_comb` / `always_latch` body, an `@*`, a
// `wait (cond)` or a continuous assignment -- the standard makes these
// last sensitive to the variables read rather than to the value of an
// expression (LRM 9.2.2.2.1), so the observation decides nothing: being reached
// does, or for a per-interval observer the net change an interval left of those
// variables, a write telling whether what it reached changed. Where it cannot
// -- a part inside a value whose type states no parts, one further in than a
// path names, or one reached through a reference -- the implicit sensitivity
// watches the part's value as an event control watches an expression's.
//
// Every member no expression shapes is defined in the library: a unit stating
// a wait constructs, copies and destroys these, and a definition written here
// would be compiled again by each such unit.
class Observation {
 public:
  Observation();
  Observation(const Observation& other) noexcept;
  auto operator=(const Observation& other) noexcept -> Observation&;
  Observation(Observation&& other) noexcept;
  auto operator=(Observation&& other) noexcept -> Observation&;
  ~Observation();

  // Being reached is the whole condition, so there is nothing armed to hold.
  [[nodiscard]] static auto OnReaching() -> Observation;

  // A watch, with or without an `iff` qualifier, which answers whether it
  // holds as LRM 12.4 decides.
  [[nodiscard]] static auto OfWatch(OwnedClosure<support::WatchSignature> watch)
      -> Observation;
  [[nodiscard]] static auto OfWatchQualified(
      OwnedClosure<support::WatchSignature> watch,
      OwnedClosure<support::ConditionSignature> condition) -> Observation;

  // The `iff` qualifier alone, where the write that reaches the wait tells the
  // change the event is.
  [[nodiscard]] static auto OfQualifier(
      OwnedClosure<support::ConditionSignature> condition) -> Observation;

  // The watch of a part an implicit sensitivity reads, where no write can say
  // whether the part's value changed: the leaf compares it itself, since the
  // event is a change in that value (LRM 9.4.2), reading it as the tool does.
  [[nodiscard]] static auto OfPart(OwnedClosure<support::WatchSignature> watch)
      -> Observation;

  // Arms what this holds, where the wait begins. Being reached holds nothing to
  // arm.
  void Arm() const;

  // Leaves what this holds with nothing to compare against, for the waiting
  // process to arm on its next evaluation.
  void Disarm() const;

  // Whether a candidacy is an event for the wait: asked by the change where
  // the evaluation only reads storage (LRM 4.7), and by the waiting process
  // where the evaluation is its own (LRM 4.5). Being reached is the whole
  // condition where nothing is held.
  [[nodiscard]] auto Fires() const -> bool;

  // Whether being reached is the whole condition, so a candidacy is an event
  // with nothing asked.
  [[nodiscard]] auto DecidesNothing() const noexcept -> bool {
    return held_ == nullptr;
  }

  // The share this holds, as the object shared, leaving this holding none:
  // for a holder keeping it in a word with other things, which makes it a
  // share again with `FromRaw`, as Rust's `Rc::into_raw` and `Rc::from_raw`
  // do. None where being reached decides.
  [[nodiscard]] auto IntoRaw() && noexcept -> ArmedObservation*;
  [[nodiscard]] static auto FromRaw(ArmedObservation* share) noexcept
      -> Observation;

 private:
  // The first share of `made`, or another share of `shared`.
  explicit Observation(std::unique_ptr<ArmedObservation> made) noexcept;
  explicit Observation(ArmedObservation* shared) noexcept;

  // Lets go of its share, ending what it held where it was the last.
  void Release() noexcept;
  // Lets go of `share`, which it held. Kept out of line, so that where it holds
  // none -- being reached decides for most waits -- what letting go runs is
  // only the look at whether it does, which a build optimizing with the
  // library inlines wherever one is destroyed.
  [[gnu::noinline]] static void LetGoOf(ArmedObservation* share) noexcept;

  ArmedObservation* held_ = nullptr;
};

// Every place every waiting process watches holds one, so it is one pointer,
// the share counted in what it points at.
static_assert(sizeof(Observation) == 8);

}  // namespace lyra::runtime
