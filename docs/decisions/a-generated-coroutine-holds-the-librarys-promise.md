# A generated coroutine holds the library's promise in its frame

Status: Accepted, 2026-12-05. Narrows
[coroutine-splitting-is-llvms](coroutine-splitting-is-llvms.md).

## Requirement

Resuming an execution is entering its frame where it stopped, and an execution is one frame, whose
end ends everything the execution is. The execution backend realizes a construct as clang realizes
the C++ backend's rendering of it ([`backend_contract.md`](../architecture/backend_contract.md)),
and the C++ backend renders a process or a task as a C++20 coroutine whose promise is the library's.
Clang makes that promise a local of the coroutine and names it to LLVM's `coro.id`, and LLVM's
coroutine passes lay it out in the frame at a fixed offset, which is what lets a handle reach the
promise by address arithmetic.

## Choice

**A body the execution backend emits as a coroutine holds the library's promise as its own**, sized
and aligned as the library states it, built at the ramp and ended at the frame's cleanup by the
library's entries, and named to `coro.id` as clang names a C++ coroutine's. The engine resumes that
frame itself, and the frame is the execution every holder keeps. What an awaited body completes with
lies in its promise after the library's part, and its awaiter moves it out from there.

## Alternatives turned down

- **A coroutine the runtime owns, driving the generated body through its handle, so that no
  generated frame holds a type of the library's.** It fails one frame per execution: each execution
  is two frames, each resume enters two bodies, and a value an awaited body completes with needs
  storage of its own beside both. The failure rests on generated code being unable to lay out a
  library object, which the library already answers by stating the size and alignment of each object
  it defines where a layer compiled without it reads them
  ([lyra-links-no-cpp-front-end](lyra-links-no-cpp-front-end.md)).

## Consequences across layers

- The promise's place in the frame is LLVM's coroutine layout, which the library's own coroutines
  get from the same release, since the clang that compiles the library is that release's. The
  library checks, as it builds a promise, that the frame lays it out where a handle finds it.
- How an execution is owned, resumed and ended is
  [`activation.md`](../architecture/activation.md)'s.
