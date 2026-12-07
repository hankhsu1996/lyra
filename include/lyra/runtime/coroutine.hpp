#pragma once

#include <coroutine>
#include <exception>
#include <utility>
#include <variant>

#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/small_box.hpp"

namespace lyra::runtime {

class CoroutineThread;
class RuntimeEffects;
class RuntimeProcess;
struct ExecutionContext;

// One execution that can stop anywhere in its body: the activation of a
// coroutine frame -- a process body, a task body, a fork branch -- which the
// frame's promise holds beside whatever value the frame completes with, so what
// it compiles to is the library's alone. The scheduler sees it as the wait it
// is parked on and the queue it sits in, and resumes it where it stopped once
// taken off that queue; everything it waits on holds an `Activation*` and
// wakes it through it.
struct Activation final : Schedulable {
  // Defined in this struct's own source file, as is every member of it that is
  // neither parameterized nor read on every stop and resume: what a member of
  // the shipped surface compiles to is the library's to decide once, and a
  // definition written in a header is decided again in every translation unit
  // that reaches it -- a constructor or destructor defaulted here included,
  // since every frame a unit states constructs and destroys one.
  Activation();
  Activation(const Activation&) = delete;
  auto operator=(const Activation&) -> Activation& = delete;
  Activation(Activation&&) = delete;
  auto operator=(Activation&&) -> Activation& = delete;
  ~Activation() override;

  // A frame's is its thread's.
  [[nodiscard]] auto Context() const -> const ExecutionContext& override;

  // Taken off its queue: off the wait it may still be parked on -- one placed
  // at a delay, or later in the slot, is -- and run.
  auto RunQueued(RuntimeEffects& effects) -> bool override;

  // Resumes this frame where it stopped, through the thread it runs in -- the
  // innermost frame where a task the thread enabled is suspended -- answering
  // whether it was left: ended by a departure or an error rather than stopping
  // or running out its body. Where that ends its process, the process and its
  // lineage are released. The run itself holds nothing; ending the process
  // holds it, because the ending wakes what may drop every other hold on it,
  // as the last initial procedure of a program does by ending the program
  // (LRM 24.3).
  auto Run(RuntimeEffects& effects) -> bool;

  // Parks this activation on `stopped_at`: it names that awaiter, and the
  // awaiter names it as what an occurrence there wakes.
  void ParkOn(Awaiter& stopped_at) noexcept;

  // Takes this activation out of whatever would resume it: off the queue it
  // sits in, and no longer parked on its awaiter, which it keeps. It is
  // runnable again, or stopped from outside, so nothing it was waiting on may
  // resume it.
  void Withdraw() noexcept;

  // What runs once this frame completes: the frame awaiting it (a task
  // returning to its caller), or nothing, so a process body suspends at its end
  // and the engine sees `done()`.
  [[nodiscard]] auto ContinuationAfterCompletion() const noexcept
      -> std::coroutine_handle<>;

  // Read on every stop and every resume, so it is written here, and what it
  // does on a frame in no thread is the library's.
  [[nodiscard]] auto Thread() const -> CoroutineThread& {
    if (thread == nullptr) [[unlikely]] {
      ThrowRunsInNoThread();
    }
    return *thread;
  }

  // The awaiter this activation is stopped at, while it is blocked and only
  // then. What holds the wait owns it; this only names it. Stopping the
  // process from outside keeps it, and starting it again waits for the same
  // thing afresh through it (LRM 9.7).
  Awaiter* awaiter = nullptr;
  // Whether it next resumes from a wait whose resumption is a report flush
  // point, which withdraws its process's pending reports as it resumes and
  // not before: one woken and then ended without resuming never reaches it
  // (LRM 12.4.2.1, 16.4.2).
  bool resumes_at_flush_point = false;
  // The thread this frame runs in: its own process's for a process body or a
  // fork branch, its caller's for a called task (LRM 9.5).
  CoroutineThread* thread = nullptr;
  // This frame, type-erased, so the engine resumes it and asks whether it is
  // done without knowing its result type. Stored where the frame is made,
  // because a promise of one type cannot be turned back into its frame through
  // a base of it.
  std::coroutine_handle<> coroutine;
  // The frame awaiting this one's completion, resumed in its place (a task
  // returning to its caller); none for a process body, which ends its process.
  std::coroutine_handle<> continuation;

 private:
  [[noreturn]] static void ThrowRunsInNoThread();
};

// A called task takes over its caller's thread and gives it back when it
// completes (LRM 9.5). The pair keeps which frame is the thread's innermost,
// which is what a disable and process control from outside act on (LRM 9.6.2,
// 9.7) and what goes on once a foreign call the thread made returns.
void EnterActivation(Activation& leaf);
void LeaveActivation(Activation& leaf);

// Enters `called` in the thread `caller` runs in, so it reaches the same
// identity, lineage and disable membership as the body that called it
// (LRM 9.5).
void EnterCalledActivation(Activation& called, const Activation& caller);

// The activation was left by a control effect no region claimed, which its
// landing reports as a forced termination (LRM 9.6.2, 9.7).
//
// It and the form below are held wherever an outcome is, which is in every unit
// whose bodies complete with a value, so their special members are the
// library's.
struct Cancelled {
  explicit Cancelled(std::exception_ptr effect);
  Cancelled(const Cancelled&);
  auto operator=(const Cancelled&) -> Cancelled&;
  Cancelled(Cancelled&&) noexcept;
  auto operator=(Cancelled&&) noexcept -> Cancelled&;
  ~Cancelled();

  std::exception_ptr effect;
};

// The activation was left by a run-time error -- the design's (LRM 20.10) or
// the tool's own -- which its landing reports and ends the run on.
struct Raised {
  explicit Raised(std::exception_ptr error);
  Raised(const Raised&);
  auto operator=(const Raised&) -> Raised&;
  Raised(Raised&&) noexcept;
  auto operator=(Raised&&) noexcept -> Raised&;
  ~Raised();

  std::exception_ptr error;
};

// The single typed terminal outcome an activation settles: the value it
// produced, or the departure that reached its landing in one of the two forms
// above. Kept off the activation so the scheduler never sees `T` or the
// outcome.
// The slot stores the outcome and hands it to the activation's one consumer;
// whether it is re-raised in place or extracted first and re-raised after the
// frame is torn down is the consumer's decision, not the slot's. The
// alternatives are mutually exclusive -- a frame runs `return_value` /
// `return_void` xor `unhandled_exception` -- and the initial monostate is the
// not-yet-settled state, which is also where an activation cancelled while
// parked ends: it is released without resuming, so nothing ever settles here.
//
// Both departures arrive by unwinding, which is how a body this slot is the
// promise of is left. Which of the two it was is settled where the effect is
// raised, while its type can still be read, and reaches this slot already
// answered -- rather than being re-derived later by raising it again to ask, or
// carried beside the slot in a flag nothing checks against it. Both hold the
// same `exception_ptr`; the one it sits in is what says which it is.
//
// The slot is part of the frame of the body it is the promise of, and a host
// compiler may take stack for every part of a coroutine's frame as well, so the
// value is kept as any value a frame keeps aside: inline in the slot where it
// fits a frame, and in storage of its own past that.
template <class T>
class CompletionSlot {
 public:
  void return_value(const T& value) {
    outcome_.template emplace<Value>(value);
  }
  void return_value(T&& value) {
    outcome_.template emplace<Value>(std::move(value));
  }
  void unhandled_exception() noexcept {
    Unwound unwound = ClassifyUnwind();
    if (unwound.control_effect) {
      outcome_.template emplace<Cancelled>(std::move(unwound.raised));
      return;
    }
    outcome_.template emplace<Raised>(std::move(unwound.raised));
  }
  // An awaiting frame is not the activation's landing: both departures carry on
  // past it, which is why both are raised here. The value is handed over where
  // it lies, for its taker to move from while the slot lasts.
  auto Take() -> T&& {
    if (const auto* cancelled = std::get_if<Cancelled>(&outcome_)) {
      std::rethrow_exception(cancelled->effect);
    }
    if (const auto* raised = std::get_if<Raised>(&outcome_)) {
      std::rethrow_exception(raised->error);
    }
    return std::move(*std::get<Value>(outcome_));
  }

 private:
  using Value = value::SmallBox<T>;
  std::variant<std::monostate, Value, Cancelled, Raised> outcome_;
};

// The one such slot no body parameterizes -- a process body and every task
// returning nothing settle through it -- so what it compiles to is decided once
// in the library rather than in every unit that states a body.
template <>
class CompletionSlot<void> {
 public:
  CompletionSlot();
  CompletionSlot(const CompletionSlot&) = delete;
  auto operator=(const CompletionSlot&) -> CompletionSlot& = delete;
  CompletionSlot(CompletionSlot&&) = delete;
  auto operator=(CompletionSlot&&) -> CompletionSlot& = delete;
  ~CompletionSlot();

  void return_void();
  void unhandled_exception() noexcept;
  // The body was left by `effect`, a control effect no region of it claimed,
  // handed over by the handler holding it rather than raised again: what that
  // handler holds is not always what the unwinder brought it (LRM 9.6.2).
  void Cancel(std::exception_ptr effect) noexcept;
  // Whether the body was left by a control effect no region claimed, which its
  // landing reports as a forced termination rather than as an end of body.
  [[nodiscard]] auto WasCancelled() const -> bool;
  // Hands a raised error out without raising it (null unless one left the
  // body), so a consumer that must run its own teardown first can settle and
  // report afterward.
  auto TakeRaisedError() -> std::exception_ptr;
  // An awaiting frame is not the activation's landing: both departures carry on
  // past it, which is why both are raised here.
  void Take();

 private:
  struct Succeeded {};
  std::variant<std::monostate, Succeeded, Cancelled, Raised> outcome_;
};

// A suspendable activation that completes with a value of `T` -- a task body,
// or a process body with `T = void`. The completion value travels through the
// promise: the body's `co_return v` stores it, and the awaiting frame moves it
// out of the promise, which `await_resume` hands it where it lies, before this
// `Coroutine` (which owns the frame) is destroyed at the end of the awaiting
// full-expression. All scheduling lives on the non-templated `Activation` the
// engine sees; nothing per-`T` reaches the scheduler.
//
// A `Coroutine` is lazy (suspends before its first statement), and a frame
// enables a task with `co_await task(args)`, which the frame's promise turns
// into enabling the task from that frame. The awaiting frame's receiver is a
// single consumer of the completion value.
template <class T>
class Coroutine {
 public:
  struct promise_type : CompletionSlot<T> {
    // Defaulted after the class rather than here: left implicit, the frame's
    // promise would be constructed and destroyed by code every unit stating a
    // body defines itself, which no statement that the family is already
    // compiled reaches.
    promise_type();
    promise_type(const promise_type&) = delete;
    auto operator=(const promise_type&) -> promise_type& = delete;
    promise_type(promise_type&&) = delete;
    auto operator=(promise_type&&) -> promise_type& = delete;
    ~promise_type();

    auto get_return_object() -> Coroutine {
      auto handle = std::coroutine_handle<promise_type>::from_promise(*this);
      activation.coroutine = handle;
      return Coroutine{handle};
    }

    // Lazy: the frame stops before its first statement, so whoever made it
    // decides when it starts.
    auto initial_suspend() noexcept -> std::suspend_always;

    // On completion, control transfers to what continues this frame. The frame
    // the language hands over is the one completing, so its promise is where
    // that is read.
    struct FinalAwaiter {
      [[nodiscard]] auto await_ready() const noexcept -> bool;
      [[nodiscard]] auto await_suspend(
          std::coroutine_handle<promise_type> completing) const noexcept
          -> std::coroutine_handle<>;
      void await_resume() const noexcept;
    };
    auto final_suspend() noexcept -> FinalAwaiter;

    // This frame stopping at a wait. The frame the language hands over is the
    // one stopping, so its promise is where its activation is read, and whether
    // it gives up control is the wait's to say once it is stopping.
    class StopAwaiter {
     public:
      explicit StopAwaiter(Awaiter& waited) : waited_(&waited) {
      }

      [[nodiscard]] static auto await_ready() noexcept -> bool {
        return false;
      }
      auto await_suspend(std::coroutine_handle<promise_type> stopping) -> bool {
        return Park(stopping.promise().activation, *waited_);
      }
      static void await_resume() {
        RegainControl();
      }

     private:
      Awaiter* waited_;
    };

    // Every `co_await` of this frame is handed here first, so what it awaits
    // acts on this frame, as a promise hands each await its frame's context:
    // a wait parks this activation, whichever class of awaiter its construct
    // built, and an enabled task runs in its thread. A stop is then compiled
    // with this family, and only enabling a task, which joins this family to
    // the task's, is templated on a second type.
    auto await_transform(Awaiter& waited) -> StopAwaiter {
      return StopAwaiter{waited};
    }
    // The task stays its caller's to own until the end of the full-expression
    // enabling it, so this only reads which frame it is.
    template <class U>
    auto await_transform(const Coroutine<U>& task) ->
        typename Coroutine<U>::EnableAwaiter {
      return typename Coroutine<U>::EnableAwaiter{task.Handle(), activation};
    }

    Activation activation;
  };

  Coroutine() = default;
  Coroutine(const Coroutine&) = delete;
  auto operator=(const Coroutine&) -> Coroutine& = delete;

  Coroutine(Coroutine&& other) noexcept
      : handle_(std::exchange(other.handle_, {})) {
  }
  auto operator=(Coroutine&& other) noexcept -> Coroutine& {
    if (handle_) {
      handle_.destroy();
    }
    handle_ = std::exchange(other.handle_, {});
    return *this;
  }
  ~Coroutine() {
    if (handle_) {
      handle_.destroy();
    }
  }

  // This task enabled from the frame whose activation is `caller`. Starting it
  // is a symmetric transfer to its handle; it carries the enabling frame as its
  // continuation and runs in that frame's thread (LRM 9.5).
  class EnableAwaiter {
   public:
    EnableAwaiter(
        std::coroutine_handle<promise_type> called, Activation& caller)
        : called_(called), caller_(&caller) {
    }

    // A task enabled here was just called, and a task stops before its first
    // statement, so it has always yet to start.
    [[nodiscard]] static auto await_ready() noexcept -> bool {
      return false;
    }
    auto await_suspend(std::coroutine_handle<> enabling)
        -> std::coroutine_handle<promise_type> {
      Activation& called = called_.promise().activation;
      called.continuation = enabling;
      EnterCalledActivation(called, *caller_);
      return called_;
    }
    auto await_resume() -> decltype(auto) {
      LeaveActivation(called_.promise().activation);
      return called_.promise().Take();
    }

   private:
    std::coroutine_handle<promise_type> called_;
    Activation* caller_;
  };

  [[nodiscard]] auto Handle() const -> std::coroutine_handle<promise_type> {
    return handle_;
  }

  // The scheduling token for this frame -- what the engine queues and resumes.
  [[nodiscard]] auto Token() const -> Activation* {
    return handle_ ? &handle_.promise().activation : nullptr;
  }

  [[nodiscard]] auto Done() const -> bool {
    return !handle_ || handle_.done();
  }

  // Wires the promise's back-pointer to the thread running it. Called from
  // that thread's construction for the top-level coroutine.
  void BindThread(CoroutineThread& thread) {
    if (handle_) {
      handle_.promise().activation.thread = &thread;
    }
  }

 private:
  explicit Coroutine(std::coroutine_handle<promise_type> handle)
      : handle_(handle) {
  }

  std::coroutine_handle<promise_type> handle_;
};

template <class T>
Coroutine<T>::promise_type::promise_type() = default;

template <class T>
Coroutine<T>::promise_type::~promise_type() = default;

template <class T>
auto Coroutine<T>::promise_type::initial_suspend() noexcept
    -> std::suspend_always {
  return {};
}

template <class T>
auto Coroutine<T>::promise_type::FinalAwaiter::await_ready() const noexcept
    -> bool {
  return false;
}

template <class T>
auto Coroutine<T>::promise_type::FinalAwaiter::await_suspend(
    std::coroutine_handle<promise_type> completing) const noexcept
    -> std::coroutine_handle<> {
  return completing.promise().activation.ContinuationAfterCompletion();
}

template <class T>
void Coroutine<T>::promise_type::FinalAwaiter::await_resume() const noexcept {
}

template <class T>
auto Coroutine<T>::promise_type::final_suspend() noexcept -> FinalAwaiter {
  return {};
}

}  // namespace lyra::runtime
