#pragma once

#include <cstdint>

namespace lyra::value {
class ValueType;
}  // namespace lyra::value

// The execution-strategy-neutral ABI the generated module calls. Every runtime
// value crosses as an opaque pointer. The runtime owns its type; its storage
// belongs to whoever made the value, which also ends it.
//
// A `bool` is never one of those values. It is a machine predicate -- a
// condition read off a value, a question about the running execution, a
// constant of the program the entry is told rather than shown -- so it carries
// no width and no unknown state. Every other answer is a handle or nothing at
// all.
//
// A value crosses erased exactly where it states a representation the entry
// receiving it has no other way to know -- the member a union is to hold, an
// associative array's index. It then crosses as two pointers, where it lies and
// then the type it is a value of, the pair a Rust trait-object reference and a
// Swift existential carry, and is borrowed for the call. A value that conforms
// to a representation its entry already fixes crosses as the bare handle of its
// own domain instead.
//
// An integral value is the bytes its type lays it out in, and its handle is
// their address. Those bytes state no type, so an entry that reads one is told
// what it reads of the type as machine arguments following the value: how wide
// it is and whether an unknown plane follows the value plane where the entry
// reads its bits, and between them whether it is signed where the entry reads
// a number. An ordinal crosses as the bytes of a position, which the program's
// own code brought it to. An element handed to the container it goes into is
// read by the element type that container already holds; an answer the
// language fixes the type of -- an `int` size, the `bit` of a case equality --
// is laid out as that type on both sides; and a value handed to what holds
// one wider than a word is read at the width that holder was told where it
// was installed.
//
// A fixed-size unpacked array is its elements one after another, laid out by
// the body that holds it, and its handle is their address. The elements state
// no type either, so an entry realized for arrays of one type is told that
// type once, a pointer to it, after its operands, as a generic function takes
// its type argument once; an array of another type it reads crosses followed
// by its own type, and an entry building an array of another type takes
// `answer_type` just before `out`. An array handed as an element to the
// container it goes into crosses alone, as any element does.
//
// What the type of an answer fixes reaches the entry with that type, and never
// as a value built only to show it. An entry whose answer nothing it is handed
// states the type of -- a value read out of a stream of bits, a reduction, an
// index an associative array may not hold -- is told that type as `answer_type`
// just before `out`. An entry asking what an element type answers for an index
// naming no element is told that type as `element_type`.
//
// A comparison of two values of a kind the runtime holds answers one scalar in
// a byte -- 0, 1, or 3 where it is unknown (LRM 11.4.4, 11.4.5) -- which the
// caller holds as a value of the type the comparison has.
//
// An entry whose declaration does not excuse it is handed where the operation
// calling it was written, as `location`, its last operand: one
// `lyra::base::SourceLocation`, the word that value is, naming the record of
// that place the program states. What the entry is told of a type and the
// storage of its answer follow it, as they follow every operand. An entry over
// a function of the library that takes a place hands it on; one over code
// compiled for every type binds it for the extent of the call, so each path
// opens one scope.
//
// A run of values crosses as two values, where they lie and how many there
// are, never as a structure holding both: every value here crosses as a
// scalar or an address, which lands where its own kind says on every target,
// while a structure passed whole lands where that target's rules for
// structures put it, which a generated module does not reproduce.
//
// Definitions wrap the runtime; a host resolves these symbols when it loads a
// generated module (JIT-compiled, AOT-linked, or interpreted).
extern "C" {

// One run of bits of an integral value, in which the bits a write is handed
// lie: where it starts within the run before it -- the value itself for the
// first -- stated as a position, and how many bits it has.
struct LyraBitRun {
  const void* start;
  std::int64_t width;
};

// A code address whose prototype is erased, which is how a body the runtime
// looks up crosses back: one lookup serves bodies of every signature, and the
// asking code restores the exact type the body was generated with. It stays a
// function pointer rather than becoming a data pointer, because converting
// between the two is not something the language guarantees.
using LyraMethodEntry = void (*)();

// The function of a type laid out by its type that takes the positions a
// procedural continuous assignment holds (LRM 10.6.2), as the library declares
// one.
using LyraTakePositions = void (*)(
    const lyra::value::ValueType& type, const void* into, const void* from,
    const std::int64_t* first, const std::int64_t* count, void* out);

auto lyra_rt_current_runtime() noexcept -> void*;
auto lyra_rt_files(void* runtime) -> void*;
auto lyra_rt_time_format(void* runtime) -> const void*;

// Writes the `$timeformat` state a formatted time is rendered against, which is
// one setting the whole design shares rather than a per-scope one (LRM 20.4.3).
// The two powers and the minimum width cross as machine integers, like every
// runtime scalar, and the suffix as an opaque string. Spelling the arguments
// and omitting them are different requests -- the second restores the defaults
// rather than passing them -- so each is its own entry.
void lyra_rt_set_time_format(
    void* runtime, std::int64_t units_power, std::int64_t precision,
    const void* suffix, std::int64_t min_width);
void lyra_rt_reset_time_format(void* runtime);

// The file operations, reached on the broker the runtime hands out rather than
// on the runtime itself (LRM 21.3). Every descriptor, byte count, position and
// character crosses as a machine integer, like every runtime scalar, and every
// name and mode as an opaque string, so no host file handle crosses the
// boundary; every answer is an integral value of the type the language fixes
// for it, laid out in `out`. Where the source may spell an argument or leave
// it out -- a mode on open, a descriptor on flush -- each form is its own
// entry, because the two are different requests rather than one carrying a
// default.
auto lyra_rt_file_open(void* files, const void* name, void* out) -> void*;
auto lyra_rt_file_open_mode(
    void* files, const void* name, const void* mode, void* out) -> void*;
void lyra_rt_file_close(void* files, std::int64_t descriptor);
auto lyra_rt_file_getc(void* files, std::int64_t fd, void* out) -> void*;
auto lyra_rt_file_ungetc(
    void* files, std::int64_t c, std::int64_t fd, void* out) -> void*;
// LRM 21.3.4.2 `$fgets`: the line read, as text of at most `max_characters`
// characters, which is how many fill the variable it is read into.
auto lyra_rt_file_gets(
    void* files, std::int64_t fd, std::int64_t max_characters, void* out)
    -> void*;
// LRM 21.3.4.3 `$fscanf`, parsing from the descriptor's stream: the completion
// is `$sscanf`'s, the two counts and one value per output.
auto lyra_rt_file_scan(
    void* files, std::int64_t fd, const void* format, const void* scope_path,
    const void* time_format, std::int64_t timeunit_power, const void* location,
    const void* answer_type, void* out) -> void*;
// LRM 21.3.7 `$ferror`: the code of the error the descriptor's most recent
// operation met, and the text describing the error a code is.
auto lyra_rt_file_error(void* files, std::int64_t fd, void* out) -> void*;
auto lyra_rt_describe_file_error(std::int64_t code, void* out) -> void*;
// A binary read completes with how many bytes it read and the destination
// those bytes filled (LRM 21.3.4.4). It is handed the destination as well,
// because its shape decides how much is read and what the file does not reach
// keeps what it held. Reading into a memory is a request of its own, handed the
// memory's declared ranges, the start the call names where it names one, and
// the most words it takes. It answers the words, which the memory's own code
// then loads.
auto lyra_rt_file_read(
    void* files, const void* dest, std::int64_t dest_width, bool dest_is_signed,
    bool dest_is_four_state, std::int64_t fd, const void* answer_type,
    void* out) -> void*;
auto lyra_rt_file_read_words(
    void* files, std::int64_t fd, void* ranges, std::uint64_t ranges_count,
    void* addresses, std::uint64_t addresses_count, std::int64_t count,
    std::int64_t word_width, void* out) -> void*;
auto lyra_rt_file_seek(
    void* files, std::int64_t fd, std::int64_t offset, std::int64_t operation,
    void* out) -> void*;
auto lyra_rt_file_rewind(void* files, std::int64_t fd, void* out) -> void*;
auto lyra_rt_file_tell(void* files, std::int64_t fd, void* out) -> void*;
auto lyra_rt_file_eof(void* files, std::int64_t fd, void* out) -> void*;
void lyra_rt_file_flush(void* files, std::int64_t descriptor);
void lyra_rt_file_flush_all(void* files);

// The joint cancel state of the channels a descriptor names (LRM 21.3.2), built
// in storage the caller gives. A deferred write snapshots it so the write
// short-circuits if any of those channels is closed before the region that
// performs it runs.
auto lyra_rt_cancellation_for(void* files, std::int64_t descriptor, void* out)
    -> void*;

// Whether any channel that cancel state covers has been closed since it was
// taken (LRM 21.3.2), as an integral value laid out in `out`.
auto lyra_rt_is_cancelled(const void* cancellation, void* out) -> void*;

auto lyra_rt_string_from_text(void* cstr, void* out) -> void*;
auto lyra_rt_string_default(void* out) -> void*;
// The `length` characters a literal writes from `text`, a zero one included
// (LRM 5.9.1): as text, and as a print item writing them as they are.
auto lyra_rt_byte_string_from_text(
    const void* text, std::int64_t length, void* out) -> void*;
auto lyra_rt_text_print_item_make(
    const void* text, std::int64_t length, void* out) -> void*;
auto lyra_rt_format(
    void* items, std::uint64_t items_count, const void* time_format,
    const void* location, void* out) -> void*;
// The same, completing with the string the text makes (LRM 21.3.3, 6.16).
auto lyra_rt_format_as_string(
    void* items, std::uint64_t items_count, const void* time_format,
    const void* location, void* out) -> void*;
void lyra_rt_writeln(void* files, std::int64_t descriptor, void* text);
void lyra_rt_write(void* files, std::int64_t descriptor, void* text);

// The severity-fixed diagnostic channel (LRM 20.10). The dispatcher is reached
// from the runtime once, then emitted to; `text` is already formatted, `scope`
// is the hierarchical name of the scope the call is written in, and where the
// call is written is handed over as to every entry that reports for the
// design, which locates the report. One entry per severity, so the generated
// module names the severity it means and no severity tag crosses the boundary.
auto lyra_rt_diagnostic(void* runtime) -> void*;
void lyra_rt_emit_info(
    void* dispatcher, const void* text, const void* scope,
    const void* location);
void lyra_rt_emit_warning(
    void* dispatcher, const void* text, const void* scope,
    const void* location);
void lyra_rt_emit_error(
    void* dispatcher, const void* text, const void* scope,
    const void* location);
void lyra_rt_emit_fatal(
    void* dispatcher, const void* text, const void* scope,
    const void* location);
// A report of the tool's whose text the program formats, which names the
// procedure that was running.
void lyra_rt_report_info(
    void* dispatcher, const void* text, const void* location);
void lyra_rt_report_warning(
    void* dispatcher, const void* text, const void* location);
void lyra_rt_report_error(
    void* dispatcher, const void* text, const void* location);
void lyra_rt_report_fatal(
    void* dispatcher, const void* text, const void* location);

// The promise a generated coroutine body's frame holds where a C++ compiler
// lays out a coroutine's promise: the activation the engine queues and resumes,
// and how the body completed. It is built in `storage` once the frame exists,
// told that the body returned, asked where control goes once the body has
// completed, and ended with the frame. Building it checks that the frame finds
// it where it was built, since the engine reaches it through the frame and
// nothing else, and tells the activation its frame, as a C++ promise's
// `get_return_object` does. `final_suspend` is what the body's last suspension
// awaits, in the shape a C++ compiler's wrapper of an awaiter's suspension has:
// handed the promise and the completing frame, it answers the frame control
// transfers to.
//
// An execution -- the frame a generated body's call answers, built with its
// arguments in place and stopped before its first statement -- crosses as the
// address of that frame. An entry that starts or registers one takes over the
// frame it owns, as one handed a C++ coroutine's return object by value does;
// one that awaits it only borrows it. The frame holds everything the body
// reads: a receiver it borrows, which outlives every execution reading it, or
// the box of a closure it took over, which it ends when it ends (LRM 9.3.2).
void lyra_rt_promise_construct(void* storage, void* frame);
void lyra_rt_promise_destroy(void* storage) noexcept;
void lyra_rt_promise_return_void(void* storage) noexcept;
auto lyra_rt_promise_final_suspend(void* storage, void* frame) noexcept
    -> void*;

// Calling a task (LRM 13.3, where the call is also named a task enable), as a
// C++ awaiter's two steps. The awaiter keeps the execution it awaits and ends
// it, which destroys its frame, once it has taken what it completed with.
// `await_suspend` gives the calling thread to `execution` and runs it there, so
// it executes in the caller's process (LRM 9.5) rather than as one of its own,
// and answers whether the caller must park -- which a task that consumed no
// time makes unnecessary. The caller is handed over as the promise of the frame
// awaiting (`awaiting`), as a C++ awaiter is handed the coroutine suspending at
// it, and is what the called activation continues once it completes.
// `await_resume` takes the thread back and raises into the caller what the call
// was left by other than its return, since the call is one statement of the
// calling thread; the value it completed with stays in its promise for the
// caller to take.
auto lyra_rt_await_suspend(void* awaiting, void* execution) -> bool;
void lyra_rt_await_resume(void* execution);

// A static process of the scope `self` handed to the run to start with its
// instance: a coroutine the run resumes, or a reaction whose parts the run
// calls on the scope. `definition` and `reaction` are the unit's constant
// records of it, the second naming the first, and `written_at` where the
// source writes it.
void lyra_rt_register_coroutine(
    void* self, void* unit_instance, void* runs_as, const void* definition,
    const void* written_at, void* coroutine);
void lyra_rt_register_reaction(
    void* self, void* unit_instance, void* runs_as, const void* written_at,
    const void* reaction);
// A continuous driver the run carries, which starts no process and is seeded
// as one is.
void lyra_rt_seed_carried_driver(void* unit_instance);
// A final procedure, and a concurrent assertion's action, each with where the
// source writes it and the unit's constant record of what it writes it as.
void lyra_rt_register_final(
    void* self, void* unit_instance, void* closure, const void* written_at,
    const void* description);
void lyra_rt_start_assertion_action(
    void* self, void* unit_instance, void* coroutine, const void* written_at,
    const void* description);
void lyra_rt_call_assertion_action(
    void* self, void* unit_instance, void* body, const void* written_at,
    const void* description);

void lyra_rt_enter_scope_static_init(void* runtime, void* unit_instance);
void lyra_rt_enter_namespace_static_init(void* runtime, const char* name);
void lyra_rt_leave_static_init(void* runtime) noexcept;

void lyra_rt_enter_dpi_scope(
    void* runtime, void* decl_scope, bool is_task, const void* location);
void lyra_rt_enter_namespace_dpi_scope(
    void* runtime, const void* declarations, bool is_task,
    const void* location);
void lyra_rt_leave_dpi_scope(void* runtime) noexcept;

// The DPI-C disable protocol (LRM 35.9). The int an exported task's entry hands
// its foreign caller, and the checks the clause makes the simulator's: where an
// import's call returns, which for a `context` import also runs what foreign
// code asked for through `vpi_control` (LRM 38.4), and where an export is
// entered. None of them raises for a breach of the protocol: it is reported and
// ends the run. The one at an export's entry also holds the call to LRM 35.8,
// which never lets an imported function call an exported task, and to LRM
// 35.5.3, which lets an export be called only from inside a `context` import's;
// that breach finds the execution told nothing, so it is raised, and the region
// of the function foreign code called settles it.
auto lyra_rt_exported_task_return_value(void* runtime) -> std::int32_t;
void lyra_rt_import_task_returned(
    void* runtime, std::int32_t returned, const void* location);
void lyra_rt_context_import_task_returned(
    void* runtime, std::int32_t returned, const void* location);
void lyra_rt_context_import_function_returned(
    void* runtime, const void* location);
void lyra_rt_check_export_reachable(void* runtime, bool is_task);
void lyra_rt_before_foreign_code_runs(void* runtime) noexcept;

// A string an export hands to its foreign caller (LRM Annex H.8.10), kept by
// the run until the import call that let that caller in returns.
auto lyra_rt_hand_string_to_foreign_caller(void* runtime, const void* text)
    -> const char*;

auto lyra_rt_claim_namespace_initialize(void* runtime, const char* name)
    -> std::int64_t;
// A package or a compilation unit's scope is one object of the run (LRM
// 37.10); installing its storage is where it hands the run what it states of
// itself.
void lyra_rt_register_namespace(void* runtime, const void* scope_declarations);
// The scope at the root of the design, which runs what code of a namespace
// needs run, a namespace having no instance to run it (LRM 26.2).
auto lyra_rt_design_root(void* runtime) -> void*;

// What one program-global export symbol resolves against (LRM 35.4, 35.5.3):
// the instance the foreign call chain has current, null where a package or
// compilation unit is, and the entry the current scope publishes under the
// exported name. The symbol takes only the C arguments its prototype states, so
// it recovers both from the run rather than from its caller. The entry answers
// as a code address with its prototype erased, which the call site restores to
// the one it was compiled against.
auto lyra_rt_current_export_scope() -> void*;
auto lyra_rt_find_export_entry(const void* subroutine) -> LyraMethodEntry;

// The two directions of a DPI-C task across the boundary. Going out, the call
// is a wait, built in storage the caller gives like every wait below, and made
// as the caller stops at it, on a stack of the runtime's own so an exported
// task it reaches can suspend while simulation time advances (LRM 35.5.1.1).
// Coming in, a foreign caller is not a coroutine and cannot await (LRM 35.8),
// so the entry it called drives the execution to completion on the stack that
// call is running on, in the thread that entered the foreign call, and then
// takes the thread back and what it completed with as an awaiter does
// (`await_resume` above). The entry keeps the execution and ends it.
auto lyra_rt_foreign_task_call(void* runtime, void* closure, void* out)
    -> void*;
void lyra_rt_run_exported_task_to_completion(void* execution);

// LRM 9.3.2 Table 9-1. Each takes the branches one `fork` spawned, in source
// order, and hands them to the engine, which does not run any of them until the
// spawning process blocks or terminates. `spawn_all` is `join_none`, whose
// parent never waits and so answers nothing; the other two answer the parent's
// wait for its join, built in storage the caller gives.
void lyra_rt_spawn_all(
    void* runtime, void* branches, std::uint64_t branches_count);
auto lyra_rt_fork_wait_all(
    void* runtime, void* branches, std::uint64_t branches_count, void* out)
    -> void*;
auto lyra_rt_fork_wait_first(
    void* runtime, void* branches, std::uint64_t branches_count, void* out)
    -> void*;

// LRM 9.6.1 `wait fork` and 9.6.3 `disable fork`. Both read the executing
// process, so neither names the children it reaches. `wait fork` answers the
// wait for every immediate child to have terminated; `disable fork` never
// blocks.
auto lyra_rt_wait_fork(void* runtime, void* out) -> void*;
void lyra_rt_disable_fork(void* runtime);

// LRM 13.4.4: what a statement that schedules past its function's return asks
// first, where it runs during a function call. Raises the design's error unless
// an initial or always procedure, or a fork of one, created the running thread.
void lyra_rt_require_caller_may_schedule_after_return(
    void* runtime, const void* location);

// What a deferred body that evaluates what the source wrote takes where it is
// made, built at `out`, and the entry the body opens with, which takes it on
// as what runs on no thread (LRM 21.2.2, 18.14).
auto lyra_rt_take_no_thread_context(void* runtime, void* out) -> void*;
void lyra_rt_enter_no_thread(const void* taken);

// LRM 9.7 process control. The receiver is a handle of the managed-reference
// domain naming a process node; `self` builds one for the calling process,
// which the engine already owns, so nothing is constructed here, and a null one
// where no process is calling. `await` is the one that waits, and it answers
// the wait for the target to terminate, which the caller then stops at.
auto lyra_rt_process_self(void* runtime, void* out) -> void*;
auto lyra_rt_process_status(const void* self, const void* location, void* out)
    -> void*;
void lyra_rt_process_kill(
    const void* self, void* runtime, const void* location);
auto lyra_rt_process_await(
    const void* self, void* runtime, const void* location, void* out) -> void*;
void lyra_rt_process_suspend(
    const void* self, void* runtime, const void* location);
void lyra_rt_process_resume(
    const void* self, void* runtime, const void* location);

// LRM 18.13.3 -- 18.13.5 on the generator of a class object (LRM 18.14.3), a
// process's included (LRM 9.7), which crosses as the object itself, however
// the call reached it.
void lyra_rt_object_srandom(
    void* object, const void* seed, std::int64_t seed_width,
    bool seed_is_signed, bool seed_is_four_state);
auto lyra_rt_object_get_randstate(void* object, void* out) -> void*;
void lyra_rt_object_set_randstate(
    void* object, const void* state, const void* location);

// LRM 8.12's shallow copy of a class object, which crosses as the object
// itself, however the copy reached it; the copy is the handle written to `out`.
auto lyra_rt_clone_object(void* object, const void* location, void* out)
    -> void*;

// LRM 18.6.2's hooks on a class object: the built-in ones every object starts
// with, and the ones the object's own class runs (LRM 8.26.9).
void lyra_rt_builtin_pre_randomize();
void lyra_rt_builtin_post_randomize();
void lyra_rt_object_pre_randomize(void* object);
void lyra_rt_object_post_randomize(void* object);

// LRM 8.30's weak reference: a handle crosses as a value of the
// managed-reference domain, a weak reference as the library object holding
// one, and the report of a wait evaluating the upgrade as its address, null
// where no wait evaluates it.
auto lyra_rt_weak_downgrade(const void* strong, void* out) -> void*;
auto lyra_rt_weak_upgrade(const void* weak, void* evaluation, void* out)
    -> void*;
auto lyra_rt_weak_refers_to(const void* weak, const void* strong) -> bool;
auto lyra_rt_object_identity(const void* object, void* out) -> void*;

// A call of `randomize()` (LRM 18.6, 18.7, 18.11, 18.12), as the steps its
// caller runs. The problem crosses as the address of the handle to it the
// first step answered; a variable as a reference to it, and the value it holds
// now with that value's type; a term as a machine integer. Whether a mode is
// to be on, and how an operation reads its operands, cross as the predicates
// they are.
auto lyra_rt_randomize_object(
    void* object, void* runtime, const void* location, void* out) -> void*;
auto lyra_rt_randomize_object_listed(
    void* object, void* runtime, const void* location, void* out) -> void*;
auto lyra_rt_randomize_scope(void* runtime, const void* location, void* out)
    -> void*;
void lyra_rt_randomize_list_part(const void* problem);
void lyra_rt_randomize_list_bits(
    const void* problem, std::int64_t chosen_first, std::int64_t chosen_count,
    const void* reference);
void lyra_rt_randomize_list_bits_randc(
    const void* problem, std::int64_t chosen_first, std::int64_t chosen_count,
    const void* reference);
void lyra_rt_randomize_reach_objects(const void* problem);
void lyra_rt_randomize_constrain(const void* problem);
auto lyra_rt_randomize_finish(const void* problem, void* out) -> void*;
void lyra_rt_constraint_members(
    const void* problem, const void* reference, const void* enumeration);
void lyra_rt_constraint_rand(const void* problem, const void* reference);
void lyra_rt_constraint_randc(const void* problem, const void* reference);
// A random variable walked by its own type's code (LRM 18.4), after a call
// above, or the walk to the part a `rand_mode()` call names (LRM 18.8) or a
// call lists, begins the walk on the whole of it: each array it holds by a
// reference to it, one whose size the program chooses with its type's record
// too, each value it holds by a reference and its type's record, and each part
// entered before it and left after it -- an element by its position, an entry
// by where its index lies, its type's record and the kind that orders it, a
// member by its place and whether it is declared `randc`, followed by its
// enumeration where it is of one -- and asked, before a member that can hold no
// random handle, whether it visits the values it reaches.
void lyra_rt_random_walk_mode(const void* problem, const void* reference);
void lyra_rt_random_walk_array(const void* problem, const void* reference);
void lyra_rt_random_walk_resizable_array(
    const void* problem, const void* reference, const void* type);
void lyra_rt_random_walk_enter(const void* problem, std::int64_t position);
void lyra_rt_random_walk_enter_entry(
    const void* problem, const void* index, const void* type,
    std::int64_t kind);
void lyra_rt_random_walk_enter_member(
    const void* problem, std::int64_t member, bool cyclic);
void lyra_rt_random_walk_members(const void* problem, const void* enumeration);
auto lyra_rt_random_walk_visits_values(const void* problem) -> bool;
void lyra_rt_random_walk_leave(const void* problem);
void lyra_rt_random_walk_leaf(
    const void* problem, const void* reference, const void* type);
void lyra_rt_random_walk_end(const void* problem);
auto lyra_rt_constraint_variable(
    const void* problem, const void* reference, const void* value,
    const void* value_type) -> std::int64_t;
auto lyra_rt_constraint_constant(
    const void* problem, const void* value, const void* value_type)
    -> std::int64_t;
void lyra_rt_randomize_nested(const void* problem, const void* reference);
auto lyra_rt_constraint_block_enabled(void* object, const void* name) -> bool;
auto lyra_rt_static_constraint_block_enabled(const void* key) -> bool;
auto lyra_rt_constraint_negate(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_bitwise_not(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_reduce_and(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_reduce_or(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_reduce_xor(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_count_ones(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_ceiling_log2(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_logical_not(const void* problem, std::int64_t a)
    -> std::int64_t;
auto lyra_rt_constraint_add(const void* problem, std::int64_t a, std::int64_t b)
    -> std::int64_t;
auto lyra_rt_constraint_subtract(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_multiply(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_divide(
    const void* problem, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t;
auto lyra_rt_constraint_remainder(
    const void* problem, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t;
auto lyra_rt_constraint_bitwise_and(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_bitwise_or(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_bitwise_xor(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_shift_left(
    const void* problem, std::int64_t a, std::int64_t amount) -> std::int64_t;
auto lyra_rt_constraint_shift_right(
    const void* problem, std::int64_t a, std::int64_t amount, bool arithmetic)
    -> std::int64_t;
auto lyra_rt_constraint_equal(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_less(
    const void* problem, std::int64_t a, std::int64_t b, bool is_signed)
    -> std::int64_t;
auto lyra_rt_constraint_logical_and(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_logical_or(
    const void* problem, std::int64_t a, std::int64_t b) -> std::int64_t;
auto lyra_rt_constraint_concatenate(
    const void* problem, std::int64_t high, std::int64_t low) -> std::int64_t;
auto lyra_rt_constraint_select(
    const void* problem, std::int64_t condition, std::int64_t then_term,
    std::int64_t else_term) -> std::int64_t;
auto lyra_rt_constraint_resize(
    const void* problem, std::int64_t a, std::int64_t bits, bool sign_extend)
    -> std::int64_t;
auto lyra_rt_constraint_slice(
    const void* problem, std::int64_t a, std::int64_t position,
    std::int64_t bits) -> std::int64_t;
auto lyra_rt_constraint_reverse_blocks(
    const void* problem, std::int64_t a, std::int64_t block) -> std::int64_t;
auto lyra_rt_constraint_membership(const void* problem, std::int64_t of)
    -> std::int64_t;
void lyra_rt_constraint_membership_value(
    const void* problem, std::int64_t membership, std::int64_t value,
    std::int64_t present);
auto lyra_rt_constraint_membership_holds(
    const void* problem, std::int64_t membership) -> std::int64_t;
auto lyra_rt_constraint_chooses(const void* problem, std::int64_t term) -> bool;
auto lyra_rt_constraint_held_value(const void* problem, std::int64_t term)
    -> std::int64_t;
auto lyra_rt_constraint_primary_bits(
    const void* problem, std::int64_t first, std::int64_t count,
    const void* declared, const void* storage) -> std::int64_t;
auto lyra_rt_constraint_primary_size(
    const void* problem, const void* declared, const void* array)
    -> std::int64_t;
auto lyra_rt_constraint_primary_elements(
    const void* problem, const void* declared, const void* array)
    -> std::int64_t;
auto lyra_rt_constraint_primary_every_part(
    const void* problem, const void* declared) -> std::int64_t;
auto lyra_rt_constraint_primary_no_part(const void* problem) -> std::int64_t;
auto lyra_rt_constraint_primary_placed_by(
    const void* problem, std::int64_t position) -> std::int64_t;
void lyra_rt_constraint_primary_may_be(
    const void* problem, std::int64_t placed, std::int64_t part);
auto lyra_rt_constraint_no_object(const void* problem, const void* location)
    -> std::int64_t;
auto lyra_rt_constraint_no_interface(const void* problem, const void* location)
    -> std::int64_t;
auto lyra_rt_constraint_no_element(const void* problem, const void* location)
    -> std::int64_t;
auto lyra_rt_constraint_wrong_tag(const void* problem, const void* location)
    -> std::int64_t;
auto lyra_rt_constraint_size_open(const void* problem, const void* reference)
    -> bool;
auto lyra_rt_constraint_holds(
    const void* problem, const void* reference, std::int64_t position)
    -> std::int64_t;
auto lyra_rt_constraint_past_storage(const void* problem, const void* reference)
    -> std::int64_t;
auto lyra_rt_constraint_unknown(const void* problem, std::int64_t like)
    -> std::int64_t;
void lyra_rt_constraint_iterate(const void* problem, const void* reference);
void lyra_rt_constraint_enter_iteration(
    const void* problem, const void* reference);
void lyra_rt_constraint_leave_iteration(const void* problem);
void lyra_rt_constraint_enter_assumption(
    const void* problem, std::int64_t term, std::int64_t value);
void lyra_rt_constraint_leave_assumption(const void* problem);
auto lyra_rt_constraint_past_end_fails(
    const void* problem, const void* reference) -> bool;
auto lyra_rt_constraint_admits(const void* problem, std::int64_t guard) -> bool;
auto lyra_rt_constraint_held_as(
    const void* problem, std::int64_t term, bool truth) -> bool;
auto lyra_rt_constraint_unselected(
    const void* problem, std::int64_t condition, bool truth) -> bool;
void lyra_rt_constraint_require(const void* problem, std::int64_t condition);
void lyra_rt_constraint_prefer(
    const void* problem, std::int64_t condition, void* named,
    std::uint64_t named_count);
void lyra_rt_constraint_disable_soft(
    const void* problem, std::int64_t target, std::int64_t guard);
void lyra_rt_constraint_solve_before(
    const void* problem, std::int64_t before, std::int64_t after);
auto lyra_rt_constraint_distribution(
    const void* problem, std::int64_t subject, bool is_signed) -> std::int64_t;
void lyra_rt_constraint_distribution_item(
    const void* problem, std::int64_t distribution, std::int64_t low,
    std::int64_t high, std::int64_t weight, bool per_value);
void lyra_rt_constraint_distribution_default(
    const void* problem, std::int64_t distribution, std::int64_t weight);
void lyra_rt_constraint_distribution_require(
    const void* problem, std::int64_t distribution, std::int64_t guard);
void lyra_rt_constraint_distribution_prefer(
    const void* problem, std::int64_t distribution, std::int64_t guard,
    void* named, std::uint64_t named_count);
auto lyra_rt_constraint_unique_set(const void* problem) -> std::int64_t;
void lyra_rt_constraint_unique_member(
    const void* problem, std::int64_t set, std::int64_t term,
    std::int64_t present);
void lyra_rt_constraint_unique_require(
    const void* problem, std::int64_t set, std::int64_t guard);
auto lyra_rt_constraint_array_size(
    const void* problem, const void* reference, std::int64_t count)
    -> std::int64_t;
auto lyra_rt_constraint_computation(const void* problem) -> std::int64_t;
void lyra_rt_constraint_computation_reads(
    const void* problem, std::int64_t computation, std::int64_t term);
auto lyra_rt_constraint_computation_ready(
    const void* problem, std::int64_t computation) -> bool;
auto lyra_rt_constraint_computation_unknown(
    const void* problem, std::int64_t computation, std::int64_t bits)
    -> std::int64_t;
auto lyra_rt_constraint_known(const void* problem, std::int64_t term) -> bool;
auto lyra_rt_constraint_unnamed_part(
    const void* problem, std::int64_t why, std::int64_t bits) -> std::int64_t;
auto lyra_rt_randomize_next_step(const void* problem) -> bool;

// LRM 18.8 and 18.9. A part of a variable crosses as the problem whose mode
// walk has reached it, which knows the object or the run owning it; a block by
// its name on an object, or a static block by its key; the answer of a query
// is an `int` laid out in `out`.
auto lyra_rt_rand_mode_begin(void* runtime, const void* location, void* out)
    -> void*;
void lyra_rt_rand_mode_set(const void* problem, bool on);
auto lyra_rt_rand_mode_get(const void* problem, void* out) -> void*;
void lyra_rt_object_rand_mode_set(void* object, bool on);
void lyra_rt_constraint_mode_set(void* object, const void* name, bool on);
auto lyra_rt_constraint_mode_get(void* object, const void* name, void* out)
    -> void*;
void lyra_rt_object_constraint_mode_set(void* object, bool on);
void lyra_rt_static_constraint_mode_set(const void* key, bool on);
auto lyra_rt_static_constraint_mode_get(const void* key, void* out) -> void*;

// Ends a closure held through a box of a closure of no known type, and gives
// the storage back: what ending such a box is, since only the definition the
// closure opens with knows what it holds.
void lyra_rt_closure_box_end(void* closure);

// The handle the program's `new` answers (LRM 8.3), owning `object`: a whole
// value of a class extending the part every object starts with, created whole
// by its class's allocating creation, before its constructor runs, and held by
// nothing yet. The handle ends the value through the end its class's
// definition names when the last reference to it goes, and is built in storage
// the caller gives like every value the boundary hands back.
auto lyra_rt_object_adopt(void* object, void* out) -> void*;

// A counted hold on a new, empty cell of the named domain -- what a block's
// local lives in when a branch the block spawns can outlive it (LRM 6.21). The
// hold is built in storage the frame that names it gives, and the cell ends
// with the last hold on it. A cell of a value laid out by its type is told the
// type, and one of a container the type of the container, as an entry building
// the empty container is told it.
auto lyra_rt_string_shared_cell_make(void* out) -> void*;
auto lyra_rt_real_shared_cell_make(void* out) -> void*;
auto lyra_rt_shortreal_shared_cell_make(void* out) -> void*;
auto lyra_rt_unmanagedref_shared_cell_make(void* out) -> void*;
auto lyra_rt_managedref_shared_cell_make(void* out) -> void*;
auto lyra_rt_laidout_shared_cell_make(const void* held_type, void* out)
    -> void*;

// Where the cell a hold names lies. A hold is a value rather than the address
// of what it names, exactly as a class handle is, so reaching the storage
// behind one is an operation.
auto lyra_rt_shared_pointer_deref(void* handle) -> void*;

// The object a class handle names (LRM 8.3), which is what a member access is
// applied to. Which object that is, is a fact the handle holds rather than is,
// so reaching it is an operation; a handle referring to no object fails the run
// here rather than further in.
auto lyra_rt_object_of(const void* handle, const void* location) -> void*;

// The handle referring to the object a body runs on (LRM 8.11), given the
// object's start.
auto lyra_rt_self_handle(void* self, void* out) -> void*;

// A handle to a new object of the class at `position` among those the bodies of
// the run-time class at `cls` create an object of or cast to, with no
// constructor run (LRM 8.7, 8.25); and the handle `handle` is where the object
// it refers to is a value of that class, and one referring to no object
// otherwise (LRM 8.16).
auto lyra_rt_create_object_of_resolved_definition(
    const void* cls, std::int64_t position, void* out) -> void*;
auto lyra_rt_dynamic_cast_to_resolved_definition(
    const void* handle, const void* cls, std::int64_t position, void* out)
    -> void*;

// The handle `handle` is where the object it refers to is an object of the
// class whose definition is at `definition`, and one referring to no object
// otherwise (LRM 8.16).
auto lyra_rt_dynamic_cast(const void* handle, const void* definition, void* out)
    -> void*;

// The handle `handle` is where the object it refers to is a value of the
// run-time class at `cls`, and one referring to no object otherwise (LRM 6.22,
// 8.16, 8.25).
auto lyra_rt_dynamic_cast_to_run_time_class(
    const void* handle, const void* cls, void* out) -> void*;

// The run-time class of the class whose definition is at `definition` applied
// to the `instances_count` instances at `instances`, loaded where the run has
// none yet (LRM 6.22, 8.25), as the specialization whose pattern is at
// `pattern` has it, null for a class an instance declares.
auto lyra_rt_load_run_time_class(
    void* runtime, const void* definition, const void* pattern, void* instances,
    std::uint64_t instances_count) -> const void*;

// The cell of the static property at `position` among those the run-time class
// at `cls` resolves for its bodies (LRM 8.9).
auto lyra_rt_run_time_class_resolved_static(
    const void* cls, std::int64_t position) noexcept -> void*;

// Gives what declares that static property, or the run-time class of the class
// at `position` among those the bodies create an object of, the values its
// declarations assign (LRM 10.5), where nothing has yet.
void lyra_rt_initialize_resolved_static(
    void* runtime, const void* cls, std::int64_t position);
void lyra_rt_initialize_resolved_definition(
    void* runtime, const void* cls, std::int64_t position);

// Links the run-time class at `cls` with what it extends and the interface
// classes its declaration names.
void lyra_rt_link_run_time_class(
    const void* cls, const void* base, void* local_interfaces,
    std::uint64_t local_interfaces_count);

// Takes the run-time class at `cls`, which the program states, among those of
// the run, and makes its static properties, each at the value its type starts
// with (LRM 8.9).
void lyra_rt_register_run_time_class(void* runtime, const void* cls);

// Has the run-time class at `cls` hold its static properties in the object the
// handle at `statics` refers to (LRM 8.9), which the run keeps from then on.
void lyra_rt_keep_run_time_class_statics(
    void* runtime, const void* cls, const void* statics);

// Gives the static properties of the run-time class at `cls`, or of every one
// of the run, the values their declarations assign (LRM 10.5), where nothing
// has yet.
void lyra_rt_initialize_run_time_class(void* runtime, const void* cls);
void lyra_rt_initialize_run_time_classes(void* runtime);

// Has every run-time class of the run start keeping what its class's code
// samples (LRM 16.5.1, 16.9.3).
void lyra_rt_activate_run_time_classes(void* runtime);

// The table of the bodies the class of the object at `object` answers what the
// interface class whose definition is at `iface` declares itself with (LRM
// 8.26.5).
auto lyra_rt_interface_table(const void* object, const void* iface) -> const
    void*;

// `which` is the library declaration naming a library class. Builds
// that class's part of an object at `at`, before any member of the object's
// own; and ends it there, after every one of them.
void lyra_rt_begin_library_part(std::uint8_t which, void* at);
void lyra_rt_end_library_part(std::uint8_t which, void* at);

// What reports a change to an object's properties (LRM 9.4.2), each taking the
// object as the root every object shares: the source a wait on the object
// enrols on, and a write into its properties, opened on the object alone
// in storage the writing body gives, which answers the object the properties
// are reached through and whose end tells the object.
auto lyra_rt_object_event_source(void* object) -> void*;
auto lyra_rt_open_object_write(void* object, void* out) -> void*;
auto lyra_rt_written_object(const void* write) -> void*;

// What an enumeration's member list answers about a value (LRM 6.19.5,
// 6.24.2). Whether it is a member crosses as the machine integer every computed
// answer crosses as; a host `bool` here would say the call parks its caller.
auto lyra_rt_enumeration_has(
    const void* enumeration, const void* value, std::int64_t value_width,
    bool value_is_four_state) -> std::int64_t;
auto lyra_rt_enumeration_name(
    const void* enumeration, const void* value, std::int64_t value_width,
    bool value_is_four_state, void* out) -> void*;
auto lyra_rt_enumeration_next(
    const void* enumeration, const void* value, std::int64_t value_width,
    bool value_is_four_state, std::int64_t count, void* out) -> void*;
auto lyra_rt_enumeration_prev(
    const void* enumeration, const void* value, std::int64_t value_width,
    bool value_is_four_state, std::int64_t count, void* out) -> void*;

// The keepers a closure the program defers is made in (LRM 4.4): the deferred
// effects of the region that will run it -- the write a non-blocking assignment
// defers, the print a `$strobe` postpones, an assertion's tick -- and the
// assertion control of a `unique` / `unique0` / `priority` statement, where its
// violation report is kept until it matures. The program makes the
// closure at the address `*_allocate` hands out, `size` bytes at a multiple of
// `alignment`, and `*_commit` takes over the closure made at `made`: it is
// ended once it has run, or once it is dropped unrun.
auto lyra_rt_nba_effects(void* runtime, std::uint64_t statements) -> void*;
auto lyra_rt_postponed_effects(void* runtime) -> void*;
auto lyra_rt_observed_effects(void* runtime) -> void*;
auto lyra_rt_reactive_effects(void* runtime) -> void*;
auto lyra_rt_next_observed_effects(void* runtime) -> void*;
auto lyra_rt_now(void* runtime) -> std::uint64_t;
auto lyra_rt_simulation_started(void* runtime) noexcept -> bool;
auto lyra_rt_deferred_effects_allocate(
    void* effects, std::uint64_t size, std::uint64_t alignment) -> void*;
void lyra_rt_deferred_effects_commit(void* effects, void* made);
auto lyra_rt_assertion_control_allocate(
    void* control, std::uint64_t size, std::uint64_t alignment) -> void*;
void lyra_rt_assertion_control_commit(const void* control, void* made);

// Hands a callable to what is owed once the simulation has ended, after the
// final procedures: writing the coverage database (LRM 19.9). It takes the
// closure's box over.
void lyra_rt_submit_at_run_end(void* runtime, void* closure);
// The same before the final procedures: answering the evaluation attempts an
// assertion has in flight by what the finished trace says of them (LRM Annex
// F.5.3.1).
void lyra_rt_submit_at_trace_end(void* runtime, void* closure);

// What a statement's assertion control holds: what the assertion control tasks
// set for it (LRM 20.11) and what an immediate cover records on it.
// `describe` states, where its storage is constructed, that it is the control
// of a statement of Table 20-6 `type` stating Table 20-7 `directive`, 0 where
// it states none, whose label's disable target is `label`, null where it has
// none, written at `written_at`. `register_in` and `register`
// make it one the tasks select under the run's `effects`, held by the instance
// `scope` or by none; `register_within` makes it one a task naming `block`
// selects under the same `effects`. `allowed` is what an execution beginning
// now may do, as `support::kAssertion*` bits, and `generation` what an attempt
// begun now is of, which a Kill ends. `submit_observed` and `submit_final`
// queue a deferred assertion's action, which is started as an execution of its
// own once the report matures (LRM 16.4), each taking ownership of the
// coroutine `body` points at, built where the statement is. `record_coverage`
// records one evaluation of an immediate cover and whether it succeeded (LRM
// 16.3).
void lyra_rt_assertion_control_describe(
    void* control, std::uint64_t type, std::uint64_t directive,
    const void* label, const void* written_at);
void lyra_rt_assertion_control_register_in(
    void* control, void* runtime, void* scope);
void lyra_rt_assertion_control_register(void* control, void* runtime);
void lyra_rt_assertion_control_register_within(
    void* control, void* runtime, const void* block);
auto lyra_rt_assertion_control_allowed(const void* control) -> std::uint64_t;
auto lyra_rt_assertion_control_generation(const void* control) -> std::uint64_t;
void lyra_rt_assertion_control_submit_observed(const void* control, void* body);
void lyra_rt_assertion_control_submit_final(const void* control, void* body);
void lyra_rt_assertion_control_record_coverage(void* control, bool succeeded);

// An assertion control task (LRM 20.11): its `control_type`,
// `assertion_type`, `directive_type` and `levels` as evaluated, applied to the
// whole design, to the instance or generate block `scope`, to the named block
// or subroutine whose disable target is `block`, or to every block the loop
// generate construct `blocks` built.
void lyra_rt_assert_control_of_design(
    void* runtime, std::int64_t control_type, std::int64_t types,
    std::int64_t directives, std::int64_t levels, const void* location);
void lyra_rt_assert_control_of_scope(
    void* runtime, void* scope, std::int64_t control_type, std::int64_t types,
    std::int64_t directives, std::int64_t levels, const void* location);
void lyra_rt_assert_control_of_block(
    void* runtime, const void* block, std::int64_t control_type,
    std::int64_t types, std::int64_t directives, const void* location);
void lyra_rt_assert_control_of_loop(
    void* runtime, const void* blocks, std::int64_t control_type,
    std::int64_t types, std::int64_t directives, std::int64_t levels,
    const void* location);

// The NBA region of an effect carrying a delay control (LRM 9.4.5): the region
// is the same, the slot is the one `duration` steps of the scope's time unit
// (`unit_power`) away, read and rounded exactly as a delay control's amount is.
auto lyra_rt_nba_effects_after(
    void* runtime, const void* duration, std::int64_t duration_width,
    bool duration_is_signed, bool duration_is_four_state,
    std::int64_t unit_power, std::int64_t precision_power) -> void*;
auto lyra_rt_nba_effects_after_real(
    void* runtime, const void* duration, std::int64_t unit_power,
    std::int64_t precision_power) -> void*;

// The effects of `region` itself of the slot `duration` away, whichever region
// set the thread making the effect runs in: where a construct places its effect
// in a region it names itself, as a clocking block keeps in the Active region
// an input's value that skew behind its signal (LRM 14.13).
auto lyra_rt_region_effects_after(
    void* runtime, std::int64_t region, const void* duration,
    std::int64_t duration_width, bool duration_is_signed,
    bool duration_is_four_state, std::int64_t unit_power,
    std::int64_t precision_power) -> void*;
auto lyra_rt_region_effects_after_real(
    void* runtime, std::int64_t region, const void* duration,
    std::int64_t unit_power, std::int64_t precision_power) -> void*;

// The effects run once the pass of the region running now has run everything
// it held (LRM 14.16.2).
auto lyra_rt_pass_end_effects(void* runtime) -> void*;

// What a statement leaves going that the standard makes no process of, run
// apart from every lineage (LRM 9.6.1, 9.6.3): an execution the building body
// made in its own frame, taken the way a fork branch is.
void lyra_rt_run_detached(void* runtime, void* started);

// An update carrying an event control (LRM 9.4.5, 15.5.1), which cannot name
// its slot where the statement is reached: `update`, the closure of it in a
// box, lands in the NBA region of the slot `due` ends in, in the order the
// statements ran (LRM 4.6). `due` is an execution as above, waiting out the
// control.
void lyra_rt_submit_nba_once_due(void* runtime, void* due, void* update);

// The wait for `region` itself of the slot `duration` steps of the waiting
// scope's time unit away: where a synchronous drive stops once its clocking
// event has matured it, the Re-NBA region of the slot its output skew names
// (LRM 14.4, 14.16).
auto lyra_rt_resume_in_region_after(
    void* runtime, std::int64_t region, const void* duration,
    std::int64_t duration_width, bool duration_is_signed,
    bool duration_is_four_state, std::int64_t unit_power,
    std::int64_t precision_power, void* out) -> void*;
auto lyra_rt_resume_in_region_after_real(
    void* runtime, std::int64_t region, const void* duration,
    std::int64_t unit_power, std::int64_t precision_power, void* out) -> void*;

// An execution of no lineage that runs at each occurrence of what it waits
// for: a covergroup sampled on its clocking event (LRM 19.3).
void lyra_rt_run_observing(void* runtime, void* started);

// The wait of a delay (LRM 9.4.1): `duration` steps of its scope's time unit
// (`unit_power`), from now. The runtime rounds that amount to the scope's
// precision (`precision_power`) and scales it to the engine's global tick; a
// zero wait lands on the current slot's inactive region. The two powers cross
// as machine integers, like every runtime scalar. The duration crosses as the
// design's own value, because an unknown amount is a delay of its own (LRM
// 9.4.1) and a machine integer cannot say so.
auto lyra_rt_delay(
    void* runtime, const void* duration, std::int64_t duration_width,
    bool duration_is_signed, bool duration_is_four_state,
    std::int64_t unit_power, std::int64_t precision_power, void* out) -> void*;

// The same for a delay the design wrote as a real expression, which can name a
// fraction of a time unit and is rounded to the precision (LRM 3.14.1).
auto lyra_rt_delay_real(
    void* runtime, const void* duration, std::int64_t unit_power,
    std::int64_t precision_power, void* out) -> void*;

// How many steps of the scope's precision a delay amount is, read as a delay
// control reads it (LRM 9.4.1, 3.14.1): what a continuous assignment's delays
// are compared and scheduled in (LRM 10.3.3).
auto lyra_rt_delay_ticks(
    const void* duration, std::int64_t duration_width, bool duration_is_signed,
    bool duration_is_four_state, std::int64_t unit_power,
    std::int64_t precision_power) -> std::uint64_t;
auto lyra_rt_delay_ticks_real(
    const void* duration, std::int64_t unit_power, std::int64_t precision_power)
    -> std::uint64_t;

// The delay a change of a scalar or a vector net to `value` takes, of the rise,
// fall and turn-off delays given in steps (LRM 28.16, 10.3.3).
auto lyra_rt_scalar_propagation_delay(
    const void* value, std::int64_t value_width, bool value_is_four_state,
    std::uint64_t rise, std::uint64_t fall, std::uint64_t turn_off)
    -> std::uint64_t;
auto lyra_rt_vector_propagation_delay(
    const void* value, std::int64_t value_width, bool value_is_four_state,
    std::uint64_t rise, std::uint64_t fall, std::uint64_t turn_off)
    -> std::uint64_t;

// A delayed continuous assignment's timer (LRM 10.3.3): what it fires, bound
// once, and its one pending event, armed `ticks` steps of a scope whose
// precision is `precision_power` from now in place of the one before.
void lyra_rt_timer_bind(void* timer, void* closure);
void lyra_rt_timer_arm(
    void* timer, void* runtime, std::uint64_t ticks,
    std::int64_t precision_power);

// What a sampled value function keeps of a read in its operand whose variable
// is chosen where the read is made (LRM 16.9.3, 25.9): installed with how many
// ticks it keeps, directly or through the history `inner` reads `inner_back`
// ticks before; keeping the variable of type `value_type` that `reference`
// names; each kept variable recorded at a tick; and the part `reference`
// names, as it was `back` ticks before this time slot.
void lyra_rt_sampled_histories_install(void* histories, std::int64_t entries);
void lyra_rt_sampled_histories_install_through(
    void* histories, std::int64_t entries, const void* inner,
    std::int64_t inner_back);
void lyra_rt_sampled_histories_keep(
    void* histories, const void* reference, const void* value_type);
void lyra_rt_sampled_histories_push(void* histories);
auto lyra_rt_sampled_histories_at(
    const void* histories, const void* reference, std::int64_t back) -> const
    void*;

// Keeps, on the object it lies in, what the property of type `value_type` that
// `reference` names held before the current time slot first wrote the object
// (LRM 16.5.1).
void lyra_rt_keep_sampled_property(
    const void* reference, const void* value_type);

// Builds one leaf of a wait: the place it watches, what decides whether what
// happens there is an event -- which the leaves watching for one event share --
// which part of the place it watches, as the steps that reach the part (an
// element's ordinal, a member's index; none for the whole place), and which
// positions of that part it reads -- bits of a packed value, elements of an
// array -- as a `(first, count)` pair, a count of zero being the
// whole of it and what a named event's leaf carries; and the edge of the
// part's least significant bit the leaf waits for, or any change of the part
// (LRM 9.4.2), as the position of `support::EventEdge`. The steps, the pair
// and the edge cross as machine integers, like every runtime scalar. The leaf
// is built in storage the caller gives.
auto lyra_rt_trigger_make(
    void* place, const void* observation, void* steps,
    std::uint64_t steps_count, std::int64_t first, std::int64_t count,
    std::int64_t edge, void* out) -> void*;

// What decides whether reaching a wait is an event for it (LRM 9.4.2). Two
// halves, and one entry per combination the language makes of them, so the
// call states which form it is building. A watched half is a watch the
// compiler builds -- over an expression, or over the triggers of the object an
// event names (LRM 15.5.2) -- which arms itself on what it is worth and answers
// whether it moved the way the control asks for. A qualifying half is an `iff`
// condition, answering whether it holds by LRM 12.4 truth (LRM 9.4.2.3), and
// stands beside a watched one, or alone where a write tells the event. Each is
// handed over as a closure of no known type, which the observation takes. An
// event a write tells with no `iff` on it has neither half, and so has an
// implicit sensitivity (LRM 9.2.2.2.1), except on a part no write can say has
// changed, whose value its leaf watches as a read of the tool's own.
// Like a trigger these are transient, and the waits built from them hold them
// for as long as they last.
//
// Building one evaluates nothing. The wait holding it arms it with what the
// expression is worth where the wait begins, and the waiting process asks it
// where the process decides -- the answer crossing as the machine integer
// every computed answer crosses as, since a host `bool` here would say the
// call parks its caller.
auto lyra_rt_observation_on_reaching(void* out) -> void*;
auto lyra_rt_observation_of_watch(void* watch, void* out) -> void*;
auto lyra_rt_observation_of_watch_qualified(
    void* watch, void* condition, void* out) -> void*;
auto lyra_rt_observation_of_qualifier(void* condition, void* out) -> void*;
auto lyra_rt_observation_of_part(void* watch, void* out) -> void*;
auto lyra_rt_observation_fires(const void* observation) -> std::int64_t;

// The waits on the places an evaluation the process made reached, one read
// report per expression evaluated: an event control its process decides, with
// the observations that decide it, and a `wait (cond)` whose loop tests the
// condition (LRM 9.4.2, 9.4.3). The two part company where a stopped process is
// started again: the condition is the loop's to read, while an event control
// waits for the next occurrence (LRM 9.7). Each is built watching nothing,
// once for the body holding it, and each stop at it first has it `watch` what
// the evaluation just made reached, which leaves the reports empty for the
// next evaluation; a stop never takes storage once the most places it watches
// have been watched.
auto lyra_rt_wait_recollecting_event(void* out) -> void*;
void lyra_rt_wait_recollecting_event_watch(
    void* wait, void* reports, std::uint64_t reports_count, void* observations,
    std::uint64_t observations_count);
auto lyra_rt_wait_recollecting_condition(void* out) -> void*;
void lyra_rt_wait_recollecting_condition_watch(
    void* wait, void* reports, std::uint64_t reports_count);

// A wait for what happens at one of `triggers` to be an event for it (LRM
// 9.4.2 / 9.4.2.2 / 15.5.2). An empty span means "never wake up".
auto lyra_rt_wait_on(void* triggers, std::uint64_t triggers_count, void* out)
    -> void*;
// The same for a `wait (cond)` whose condition reads what `triggers` watch and
// nothing else: the loop stopping at it tests the condition once woken, and
// once started again after being stopped (LRM 9.4.3, 9.7).
auto lyra_rt_wait_until(void* triggers, std::uint64_t triggers_count, void* out)
    -> void*;
// The wait of an `always_comb` or `always_latch` on the implicit list a report
// settled (LRM 9.2.2.2.1), woken by each change of a leaf; and the same wait in
// a design built to coalesce combinational updates, woken by the net change an
// execution of another such procedure leaves on a leaf, and by each write no
// such execution accumulated.
auto lyra_rt_wait_per_change_on_implicit_list(const void* report, void* out)
    -> void*;
auto lyra_rt_wait_per_interval_on_implicit_list(const void* report, void* out)
    -> void*;

// The wait of a continuous process on the source elements of its expression,
// which a change made while it executes evaluates again (LRM 4.9.1, 4.9.2).
auto lyra_rt_wait_continuously_on(
    void* triggers, std::uint64_t triggers_count, void* out) -> void*;

// The wait of a `wait_order` (LRM 15.5.4) on the events of its list; and, once
// it is over, whether they were triggered in the list's order.
auto lyra_rt_wait_on_event_order(
    void* runtime, void* events, std::uint64_t events_count, void* out)
    -> void*;
auto lyra_rt_event_order_succeeded(const void* wait) -> bool;

// The wait an expect statement stops at (LRM 16.17): it watches the leaves of
// the clocking events of the property's clocks, `clocks`, each of the clock
// `clock_of_leaf` numbers at the leaf's position, and what the conditions
// tested between ticks read, `read_between_ticks`. The evaluation waited on
// keeps what is in flight inside the property in the table
// `property_evaluation_table` answers, and is the closure `bind_step` takes,
// called for each time step a clock ticks in, and the one `bind_test` takes,
// called after each change of the rest, or of what `watch` was last handed the
// report of a test as having reached. Those ask `take_tick` whether a clock
// has ticked since it was last asked of, `step_in_this_slot` and
// `step_at_next_slot` for a call in this time slot and in the next whatever
// ticks, and say by `answer` that the process goes on and by `abandon` that it
// never does.
auto lyra_rt_wait_on_property_evaluation(
    void* runtime, void* clocks, std::uint64_t clocks_count,
    void* clock_of_leaf, std::uint64_t clock_of_leaf_count,
    void* read_between_ticks, std::uint64_t read_between_ticks_count, void* out)
    -> void*;
auto lyra_rt_property_evaluation_table(void* wait) -> void*;
void lyra_rt_property_evaluation_bind_step(void* wait, void* closure);
void lyra_rt_property_evaluation_bind_test(void* wait, void* closure);
void lyra_rt_property_evaluation_watch(void* wait, void* report);
auto lyra_rt_property_evaluation_take_tick(void* wait, std::uint64_t clock)
    -> bool;
void lyra_rt_property_evaluation_step_in_this_slot(void* wait);
void lyra_rt_property_evaluation_step_at_next_slot(void* wait);
void lyra_rt_property_evaluation_answer(void* wait);
void lyra_rt_property_evaluation_abandon(void* wait);

// Every wait above is built in storage the caller gives, as an object of its
// own construct's class, and every stop is this, at one of them, answering
// whether the caller must give up control. The frame stopping is handed over
// as its promise (`stopping`), as a C++ awaiter is handed the coroutine
// suspending at it.
auto lyra_rt_park_coroutine(void* runtime, void* stopping, void* wait) -> bool;

// A reaction's setup makes the reaction it is handed wait from here on, as a
// frame holding the wait of the same name above would: the reaction holds the
// memberships itself, stops there whenever it is not running, and ends them
// when it ends.
void lyra_rt_reaction_waits_on(
    void* reaction, void* triggers, std::uint64_t triggers_count);
void lyra_rt_reaction_waits_per_change_on_implicit_list(
    void* reaction, const void* report);
void lyra_rt_reaction_waits_per_interval_on_implicit_list(
    void* reaction, const void* report);
void lyra_rt_reaction_waits_continuously_on(
    void* reaction, void* triggers, std::uint64_t triggers_count);

// What an evaluation states the places it reached in: the report a waited
// evaluation hands on, one an implicit list is collected into, and one a
// constant function call hands on, which nothing is stated into; a place read
// and the bits of it read, and the same with the observation of a part whose
// value an implicit list compares, each place with the part of it meant, as a
// leaf names one; an object a property is read on; what a body accesses, run on
// what it runs on, as the report's purpose asks, its calls followed; the cells
// the text of a body a waited evaluation runs reads; settling it as a
// procedure's implicit list once all is reported; one or zero for whether a
// function handed it runs the body a constant function call runs; the bracket
// an evaluation takes around itself; and the report of the evaluation in
// progress, which an exported function foreign code calls is handed; and
// emptying a waited evaluation's report as its statement is left, so it holds
// no object past it. A body reading something no wait can watch yet refuses a
// report that asks what it reads, and the design fails there. The observation a
// body makes of a part it compares is stored where the library asked for it.
auto lyra_rt_access_report_for_waited_evaluation(void* out) -> void*;
auto lyra_rt_access_report_for_implicit_list(void* out) -> void*;
auto lyra_rt_access_report_for_constant_evaluation(void* out) -> void*;
void lyra_rt_access_report_add(
    void* report, void* place, void* steps, std::uint64_t steps_count,
    std::int64_t first, std::int64_t count) noexcept;
void lyra_rt_access_report_add_object(void* report, void* object);
void lyra_rt_access_report_report_accesses(
    void* report, const void* summary, const void* on);
void lyra_rt_access_report_report_cells_read(
    void* report, const void* summary, const void* on);
void lyra_rt_access_report_settle_as_implicit_list(void* report);
auto lyra_rt_access_report_evaluates_as_constant(const void* report) noexcept
    -> std::int64_t;
void lyra_rt_access_report_begin_evaluation(void* report, void* runtime);
void lyra_rt_access_report_end_evaluation(void* report, void* runtime) noexcept;
auto lyra_rt_evaluation_in_progress(void* runtime) -> void*;
void lyra_rt_access_report_clear(void* report) noexcept;
void lyra_rt_store_observation(
    void* observations, std::int64_t index, const void* observation);

// An event (LRM 15.5), which crosses as the address of its value, a reference
// to a synchronization object or to none. A wait on one is an ordinary wait put
// on what the object reports to, and measures the object's triggers from where
// it began; `triggered` and those triggers state the object in the report an
// evaluation hands them, null where it makes none.
auto lyra_rt_event_new(void* out) -> void*;
void lyra_rt_trigger(const void* event, void* runtime);
auto lyra_rt_triggered(
    const void* event, void* runtime, void* evaluation, void* out) -> void*;
auto lyra_rt_event_occurrences(const void* event, void* evaluation)
    -> std::int64_t;
auto lyra_rt_event_reports_to(const void* event) -> void*;

// LRM 9.6.2 `disable`. A target, a body and an activation each cross as an
// address, and a control effect as the activation it names, since that is all
// one carries.
//
// A target is told where it is written as its owner is brought up, and an
// activation which body it is of and where the variable is that says what it
// stands inside: a static process's then too, a call's as the call begins,
// which its end undoes. That variable is the generated code's to assign, so
// entering and leaving a target calls nothing here. `lyra_rt_disable` marks
// each activation standing inside the target to leave it, wakes the blocked
// ones, and ends the activities enabled within it. Where a body regains control
// it asks for the departure it owes, if any -- its own termination, which no
// region may land, and otherwise the outermost activation with a target to
// leave -- because a simulated process cannot be made to run code partway
// through a statement. A region, once its activation stands outside the target
// again, asks whether the departure it caught lands there. The disabling forms
// for a statement written inside its target return where the execution leaves
// that target and no other, and the generated code jumps out of it; the one for
// a function call ends the target for that call alone.
void lyra_rt_cancellation_target_place(
    void* target, void* body, void* outer, bool outermost_of_process) noexcept;
void lyra_rt_cancellable_activation_enroll(
    void* activation, void* body, void* position) noexcept;
auto lyra_rt_cancellable_call_make(void* body, void* position, void* out)
    -> void*;
void lyra_rt_disable(void* runtime, void* target);
void lyra_rt_disable_enclosing(void* runtime, void* target, void* activation);
void lyra_rt_disable_in_call(void* runtime, void* target, void* activation);
auto lyra_rt_region_lands_effect(
    void* runtime, void* effect, void* activation, void* target, void* out)
    -> void*;
void lyra_rt_take_departure_if_due(void* runtime);

// A departure a handler took, in the steps only the runtime can take. The
// handler has begun handling whatever the platform carried, and receiving
// turns it into the departure it carries -- a run-time error is settled there
// and becomes the departure no region may claim -- and answers the activation
// that departure names, which is what the handler tests; anything else is
// carried on from inside the receive, unchanged. Declining raises the departure
// the handler holds again, outward. Settling hands it to the `promise` of the
// suspendable body it leaves, which is how such a body is left by one: it then
// completes as it would by returning, and whoever owns it carries the departure
// on. Where handling begins and ends is the generated code's, which spells it
// as clang does, so these name no raised type and leave the extent of a handler
// to the code that knows it.
auto lyra_rt_receive_departure() -> void*;
[[noreturn]] void lyra_rt_decline_departure(void* landing);
void lyra_rt_settle_departure(void* promise, void* landing);

// Reads the current simulation time, scaled to the time unit of the design
// element the call sits in (LRM 20.3). That unit is the caller's property
// rather than the runtime's, so its power of ten crosses as a machine integer,
// like every runtime scalar; the first two answers are integral values laid
// out in `out` and the third is an opaque real, keeping whatever fraction of a
// unit the instant falls on.
auto lyra_rt_sim_time(void* runtime, std::int64_t unit_power, void* out)
    -> void*;
auto lyra_rt_stime(void* runtime, std::int64_t unit_power, void* out) -> void*;
auto lyra_rt_realtime(void* runtime, std::int64_t unit_power, void* out)
    -> void*;

// Records a request to tear the simulation down once the current time slot
// completes, prints what the finish number selects about it (LRM 20.2, Table
// 20-1), and departs from the calling execution, so neither returns. The
// finish number crosses as a machine integer, like every runtime scalar, and
// where the call is written as to every entry that reports for the design.
[[noreturn]] void lyra_rt_finish(
    void* runtime, std::int64_t finish_number, const void* location);
[[noreturn]] void lyra_rt_stop(
    void* runtime, std::int64_t finish_number, const void* location);

// LRM 24.7 `$exit`: departs from the calling execution where it ends the
// program that execution originates in, and returns where it is ignored,
// reporting the call where it is written.
void lyra_rt_exit(void* runtime, const void* location);

// Runs a command line through the host's command processor and yields what it
// answered; the null form runs nothing and yields whether a command processor
// exists at all (LRM 20.17.1). The command crosses as an opaque string value
// and the answer is an integral value laid out in `out`.
auto lyra_rt_run_host_command(void* runtime, const void* command, void* out)
    -> void*;
auto lyra_rt_run_null_host_command(void* out) -> void*;

// Describes the frame a `$stacktrace` call is made in (LRM 20.17.2): the
// hierarchical name of its scope, an opaque string, and where it is written,
// into the string value laid out in `out`.
auto lyra_rt_stacktrace(const void* scope, const void* location, void* out)
    -> void*;

// The run's value dump (LRM 21.7.1), acted on through the runtime handle: its
// file named as an opaque string, an instance a `$dumpvars` names by its
// address, and a variable by the trigger a wait for a change of it enrols.
void lyra_rt_dump_file(void* runtime, const void* name, const void* location);
void lyra_rt_dump_vars_levels(
    void* runtime, std::int64_t levels, const void* location);
void lyra_rt_dump_vars_of(
    void* runtime, std::int64_t levels, void* instance, const void* location);
void lyra_rt_dump_vars_of_variable(
    void* runtime, const void* variable, const void* location);
void lyra_rt_dump_off(void* runtime);
void lyra_rt_dump_on(void* runtime);
void lyra_rt_dump_all(void* runtime);
void lyra_rt_dump_limit(void* runtime, std::int64_t bytes);
void lyra_rt_dump_flush(void* runtime);
// The extended dumps of ports (LRM 21.7.3), each file named as an opaque
// string, the empty one naming every file.
void lyra_rt_dump_ports_of(
    void* runtime, void* instance, const void* name, const void* location);
void lyra_rt_dump_ports_off(void* runtime, const void* name);
void lyra_rt_dump_ports_on(void* runtime, const void* name);
void lyra_rt_dump_ports_all(void* runtime, const void* name);
void lyra_rt_dump_ports_limit(
    void* runtime, std::int64_t bytes, const void* name);
void lyra_rt_dump_ports_flush(void* runtime, const void* name);

// What the code reading a data object hands the reader that asked for it --
// an integral value's planes, a real, a string, the object an event or class
// variable names -- and what the code watching one hands it: the trigger a wait
// for a change of the object would enrol (LRM 38.15, 21.7.2.3, 9.4.2).
void lyra_rt_value_serializer_bits(
    void* serializer, const void* bits, std::int64_t bits_width,
    bool bits_are_four_state);
void lyra_rt_real_value_serializer_real(void* serializer, const void* value);
void lyra_rt_shortreal_value_serializer_real(
    void* serializer, const void* value);
void lyra_rt_value_serializer_text(void* serializer, const void* text);
void lyra_rt_value_serializer_object(void* serializer, const void* object);
auto lyra_rt_value_serializer_size(void* serializer, std::int64_t size) -> bool;
void lyra_rt_value_serializer_key(
    void* serializer, const void* key, const void* key_type);
void lyra_rt_subscriber_subscribe(void* subscriber, const void* trigger);

// What the code reaching a part of a data object asks of the selection it is
// handed, and what the code writing one takes from the deserializer it is
// handed (LRM 37.19, 37.26, 38.34).
auto lyra_rt_selection_depth(const void* selection) -> std::int64_t;
auto lyra_rt_selection_number(const void* selection, std::int64_t depth)
    -> std::int64_t;
auto lyra_rt_selection_key(
    const void* selection, std::int64_t depth, const void* answer_type,
    void* out) -> void*;
void lyra_rt_selection_settler_settle_key(
    void* settler, std::int64_t depth, const void* key, const void* key_type);
void lyra_rt_selection_settler_settle_positions(
    void* settler, std::int64_t before);
void lyra_rt_selection_settler_settle_unfixed(void* settler);
void lyra_rt_selection_settler_settle_watched_step(
    void* settler, std::int64_t step);
void lyra_rt_selection_settler_settle_unwatched(void* settler);
auto lyra_rt_selection_settler_fixed(void* settler) -> bool;
auto lyra_rt_selection_settler_positions(void* settler) -> std::int64_t;
auto lyra_rt_value_deserializer_bits(void* deserializer, void* out) -> void*;
auto lyra_rt_value_deserializer_real(void* deserializer, void* out) -> void*;
auto lyra_rt_value_deserializer_text(void* deserializer, void* out) -> void*;

// Whether the simulation's own arguments carry a plusarg with the given prefix
// (LRM 21.6). Those arguments are the runtime's, so only the prefix crosses, as
// an opaque string; the answer is an integral value laid out in `out`.
auto lyra_rt_test_plusargs(void* runtime, const void* user_string, void* out)
    -> void*;

// The value a plusarg carries, converted as the user string's format specifier
// asks (LRM 21.6). It completes with whether one matched and the converted
// value at the type `answer_type` states, which decides how a match is fitted;
// the caller stores the value only where one matched. A pair of format and type
// the language gives no conversion is refused at `location`.
auto lyra_rt_value_plusargs(
    void* runtime, const void* user_string, const void* location,
    const void* answer_type, void* out) -> void*;

// Draws from the calling process's generator (LRM 18.13.1 -- 18.13.2). The
// generator is the running process's, read from the runtime, so none crosses
// the boundary; the seed and the two bounds cross as machine integers, as
// every runtime scalar does, and the result is an integral value laid out in
// `out`.
auto lyra_rt_urandom(void* runtime, void* out) -> void*;
auto lyra_rt_urandom_seeded(void* runtime, std::int64_t seed, void* out)
    -> void*;
auto lyra_rt_urandom_range(
    void* runtime, std::int64_t maxval, std::int64_t minval, void* out)
    -> void*;

// The positions a dynamic array of 64-bit two-state positions holds put in an
// order drawn from the calling process's generator, the order `shuffle`
// applies (LRM 7.12.2).
void lyra_rt_shuffle_positions(void* order, void* runtime);

// `$random` with no seed (LRM 20.14.1): the same process draw, read signed.
auto lyra_rt_random(void* runtime, void* out) -> void*;

// Draws by the algorithm LRM Annex N states (LRM 20.14.2). The seed is the
// whole state, so no runtime crosses the boundary; each answers with a product
// of the value drawn and the seed that draw advanced, which the caller stores
// back into the design's own seed variable.
auto lyra_rt_dist_uniform(
    std::int64_t seed, std::int64_t start, std::int64_t end,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_dist_normal(
    std::int64_t seed, std::int64_t mean, std::int64_t standard_deviation,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_dist_exponential(
    std::int64_t seed, std::int64_t mean, const void* location,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_dist_poisson(
    std::int64_t seed, std::int64_t mean, const void* location,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_dist_chi_square(
    std::int64_t seed, std::int64_t degrees_of_freedom, const void* location,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_dist_t(
    std::int64_t seed, std::int64_t degrees_of_freedom, const void* location,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_dist_erlang(
    std::int64_t seed, std::int64_t stages, std::int64_t mean,
    const void* location, const void* answer_type, void* out) -> void*;

// The queue tasks of LRM 20.15. Each argument is an `integer`, handed over as
// the design holds it, and each answers with a product of what the call returns
// and then its output arguments.
auto lyra_rt_job_queue_initialize(
    void* runtime, const void* id, const void* type, const void* max_length,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_job_queue_add(
    void* runtime, const void* id, const void* job_id, const void* inform_id,
    const void* answer_type, void* out) -> void*;
auto lyra_rt_job_queue_remove(
    void* runtime, const void* id, const void* answer_type, void* out) -> void*;
auto lyra_rt_job_queue_full(
    void* runtime, const void* id, const void* answer_type, void* out) -> void*;
auto lyra_rt_job_queue_examine(
    void* runtime, const void* id, const void* statistic,
    std::int64_t unit_power, const void* location, const void* answer_type,
    void* out) -> void*;

// Builds a scope's structural identity from the declaration it fills, a
// record of the declaring scope's class, and per-dimension indices (a span of
// machine integers, empty for a scalar), in storage the caller gives.
auto lyra_rt_hierarchy_segment_make(
    const void* declaration, void* indices, std::uint64_t indices_count,
    void* out) -> void*;

// The hierarchical name of what `below` names inside the scope (LRM 21.2.1.5;
// the `%m` source), as a string built in storage the caller gives.
auto lyra_rt_name_below_run_time_class(
    const void* cls, const void* below, void* out) -> void*;
auto lyra_rt_hierarchical_path_of(void* self, const void* below, void* out)
    -> void*;

// Gives a scope its place -- its parent and its segment -- before its
// constructor runs anything of the scope's own.
void lyra_rt_set_scope_place(void* self, void* parent, const void* segment);

// Takes a freshly built child into the runtime tree, owned by the parent its
// constructor placed it under; returns the child as a borrowed scope handle.
auto lyra_rt_attach_scope(void* child) -> void*;

// Where a hierarchical name leaving the instance `self` stands in starts (LRM
// 23.6 / 23.8): of the scopes above it of the class `definition` describes, the
// one past the first `passed`, or past the topmost a top-level instance of it.
auto lyra_rt_enclosing_scope(
    void* self, const void* definition, std::int64_t passed) -> void*;

// The scope `self` is, once its interface port at `port` is connected (LRM
// 25.3), and whether the scope holding `instance` is to connect the one at
// `port` of it now.
auto lyra_rt_with_port_bound(void* self, std::int64_t port) -> void*;
auto lyra_rt_claim_port_connection(
    void* runtime, const void* instance, std::int64_t port) -> bool;

// The scopes of the design hierarchy of the class `definition` describes or
// one extending it, in the tree's order: how many, and the one at `position`
// (LRM 25.9).
auto lyra_rt_scopes_of_class_count(void* runtime, const void* definition)
    -> std::int64_t;
auto lyra_rt_scope_of_class_at(
    void* runtime, const void* definition, std::int64_t position) -> void*;

// The blocks one loop generate built (LRM 27.4): filing the block built where
// the index stood at `index`, and the block a name reaching that value asks for
// (LRM 23.6).
void lyra_rt_loop_blocks_add(void* blocks, std::int64_t index, void* block);
auto lyra_rt_loop_blocks_at(const void* blocks, std::int64_t index) -> void*;

// Reads bits of an integral value where it lies (LRM 11.5.1): the
// `bits_width` bits at the position `start` names within the last of the runs
// `outer_runs` spans, outermost first, of the value `whole_width` bits wide at
// `whole`, into `bits`. A position no run reaches reads x, or 0 in a
// two-state answer, and a start naming no position reads none.
void lyra_rt_extract_bits(
    const void* whole, std::int64_t whole_width, bool whole_is_four_state,
    void* outer_runs, std::uint64_t outer_runs_count, const void* start,
    void* bits, std::int64_t bits_width, bool bits_are_four_state);

// Writes bits into an integral value where it lies (LRM 11.5.1): the
// `bits_width` bits at `bits`, at the position `start` names within the last
// of the runs `outer_runs` spans, outermost first, of the value `whole_width`
// bits wide at `whole`. Every other bit of the value is left as it stands; a
// run reaches nothing outside the run it is taken in, and a start naming no
// position writes nothing.
void lyra_rt_insert_bits(
    void* whole, std::int64_t whole_width, bool whole_is_four_state,
    void* outer_runs, std::uint64_t outer_runs_count, const void* start,
    const void* bits, std::int64_t bits_width, bool bits_are_four_state);

// The sequence of handles a declaration standing for several objects builds,
// in the order its coordinates count, and the handle at a position in one. A
// sequence is held by address for the rest of the run, which is what lets a
// dimension of a multidimensional declaration be an ordinary handle in the
// dimension above it. A declaration counts its objects out as it builds them,
// so the sequence it holds starts from none and has one handle appended per
// object; the owner keeps it once it is complete, and until then nothing else
// names it. A port bound to instances already built is handed a sequence made
// at once from their handles.
auto lyra_rt_sequence_make(void* handles, std::uint64_t handles_count) -> void*;
auto lyra_rt_sequence_empty() -> void*;
void lyra_rt_sequence_push(void* sequence, void* element);
auto lyra_rt_sequence_at(const void* sequence, std::int64_t index) -> void*;

// Where a program starts, answering its exit status: the arguments it was
// started with, the entry its design root's unit builds its object through --
// given the scope it is built under and the identity it is reached by, an
// instance built with `new` that this library then owns -- and the notices of
// what the program holds, which it prints when asked.
auto lyra_rt_run_program(
    std::int32_t argc, char** argv, void* (*make)(void*, const void*),
    const char* notices) -> std::int32_t;

// How the instance at instantiation `at` of a construction table is made: the
// entry making it, and the table it is constructed with.
auto lyra_rt_instantiation_entry(const void* table, std::int64_t at)
    -> LyraMethodEntry;
auto lyra_rt_instantiation_table(const void* table, std::int64_t at) -> const
    void*;
// How the block at place `place` of the generate at `generate` of a
// construction table is made: the entry making it, and the table it is
// constructed with.
auto lyra_rt_block_entry(
    const void* table, std::int64_t generate, std::int64_t place)
    -> LyraMethodEntry;
auto lyra_rt_block_table(
    const void* table, std::int64_t generate, std::int64_t place) -> const
    void*;
// The value elaboration settled for the elaboration constant at `at` of a
// construction table, an `int` laid out in `out`.
auto lyra_rt_elaboration_constant(const void* table, std::int64_t at, void* out)
    -> void*;
// Where the first piece of the text supplied to the scope's definition from
// outside it lies for the object a construction table builds.
auto lyra_rt_supplied_positions(const void* table) -> const void*;

// A reference, built in the storage the caller gives: where a value lies, and
// what holds that storage, if anyone is told about it. A body holding a
// reference is lowered once for every caller and cannot ask what it was lent
// (LRM 13.5.2), while a write through one has to wake whoever waits on the
// variable or the object holding the storage at the moment it lands (LRM 4.3,
// 9.4.2), so the holder travels with the reference. One over a subscribable
// variable's cell names the whole of it, and is named by the domain the cell
// holds since where the value lies inside the cell is the cell's type's to
// say; one over storage nothing is told about is handed the value's handle and
// names nothing; and one over a class property is held by the object and given
// the property's storage.
auto lyra_rt_refer_storage(void* storage, void* out) -> void*;
auto lyra_rt_refer_property(void* object, void* storage, void* out) -> void*;
// A member standing for a variable a continuous assignment drives bound, where
// its owner is built, to the variable its declaration makes, which is the value
// it holds of its own (LRM 10.3.2).
void lyra_rt_bind_own_value(void* member, const void* own);
// Foreign code is about to write what `reference` names (LRM 38.34), which is
// kept in its own value from here on, so the write reaches no other name.
void lyra_rt_unshare(const void* reference);
// The reference to hold, built into `out`, for longer than the statement
// binding it, to what `reference` names (LRM 13.5.2), which is kept in its own
// value for the rest of the run.
auto lyra_rt_pin(const void* reference, void* out) -> void*;
// A `ref` port bound to what its connection names (LRM 23.3.3.2).
void lyra_rt_bind_alias(void* alias, const void* bound);
// A reference an object holds bound to what its construction was handed (LRM
// 13.5.2).
void lyra_rt_bind_reference(void* member, const void* bound);

// States that a continuous assignment drives the storage `reference` names
// (LRM 10.3).
void lyra_rt_drives_continuously(const void* reference);

// Where the storage `reference` names lies, for a write that then only stores
// there, or null where whatever holds the storage has to hear of the write.
auto lyra_rt_unwatched_contents(const void* reference) noexcept -> void*;
// The same for a write that compares before it changes anything, or null where
// a write of the value already there is not nothing (LRM 10.6.2).
auto lyra_rt_unoverridden_contents(const void* reference) noexcept -> void*;
// Whether several writes of parts of the variable `cell` lying apart may be
// made as one, since nothing looks at it as it changes (LRM 4.3, 10.6).
auto lyra_rt_may_merge_writes(const void* cell) noexcept -> bool;

// Replaces the part of a variable that `steps` lead to -- an element's ordinal
// or a member's index each -- by the value at `value`, which it does not equal,
// and tells whatever watches the variable (LRM 4.3). The part, of
// `value_type`, lies at `part`, and the variable is reached as itself or
// through what a reference names.
void lyra_rt_cell_replace_part(
    void* cell, void* part, const void* value, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_ref_replace_part(
    const void* reference, void* part, const void* value, const void* steps,
    std::uint64_t steps_count, const void* value_type);
// The same of the bits from `first` of the integral part at `part`, as many as
// `bits` has, for each layout such a part has.
void lyra_rt_bit8_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit16_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit32_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit64_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit_wide_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic8_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic16_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic32_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic64_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic_wide_cell_replace_bits(
    void* cell, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit8_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit16_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit32_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit64_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_bit_wide_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic8_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic16_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic32_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic64_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);
void lyra_rt_logic_wide_ref_replace_bits(
    const void* reference, void* part, std::int64_t first, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state, const void* steps,
    std::uint64_t steps_count, const void* value_type);

auto lyra_rt_string_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_real_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_shortreal_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_unmanagedref_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_managedref_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_laidout_cell_refer(void* cell, void* out) -> void*;

// A step a reference takes into an element or a component of what it names
// (LRM 13.5.2), answering with a reference to that part in the storage the
// caller gives. The part belongs to the variable the reference it was taken on
// belongs to; forming an element can change that variable (LRM 7.8.7), and the
// variable is told so where the step is taken. An array laid out by its type
// states nothing of what its elements are, so a step into one is told the
// array's type, each kind of array its own: a fixed-size one's, a dynamic
// one's and a queue's.
auto lyra_rt_laidout_refer_element(
    const void* reference, const void* position, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_dynamic_array_refer_element(
    const void* reference, const void* position, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_queue_refer_element(
    const void* reference, const void* position, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_assoc_refer_element(
    const void* reference, const void* index, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_refer_component(
    const void* reference, std::int64_t index, const void* tuple_type,
    void* out) -> void*;

// What a call's binding of a reference leases where the program can let go of
// what the reference reaches through while the call runs, each answering, in
// the storage the caller gives, the reference with a lease keeping that thing
// in existence until the call returns (LRM 13.5.2, 8.29); and the reference a
// leased one carries.
auto lyra_rt_lease_object(const void* reference, void* out) -> void*;
auto lyra_rt_laidout_dynamic_array_refer_element_leased(
    const void* reference, const void* position, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_queue_refer_element_leased(
    const void* reference, const void* position, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_assoc_refer_element_leased(
    const void* reference, const void* index, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_leased_reference(const void* leased, void* out) -> void*;

// Observable storage cell operations, reached through the cell's address. The
// entry names the cell's value domain; the runtime never inspects a type tag.
// A read of what a cell, a net, a driver or a reference holds answers with the
// value where it lies; a reader copies it only to keep it.
//
// `arm_sampling` and `sampled_get` are the same access to the same storage,
// differing only in which of the two values a cell holds answers: the current
// one, or the one the current time slot found there before anything in it ran
// (LRM 4.4.2.1, 16.5.1). Only an armed cell keeps the second, so a cell nothing
// samples carries neither the storage nor the work of maintaining it.
//
// The takeover entries put the positions a first one and a count name of what
// a cell holds, as its type numbers them, under a procedural continuous
// assignment and take them back out (LRM 10.6).
// Beginning one answers with the generation the evaluation driving it carries;
// driving answers whether that evaluation still holds any of them, which is
// what stops one a later takeover superseded.
//
// The `ref` entries read and write storage a caller lent, which answers
// through the form the reference carries: a watchable variable's own access,
// or a plain read and write where nothing can watch. A reference to a
// fixed-size unpacked array names its elements where they lie, so an entry
// that reads or writes the whole array through one is told the array's type,
// ahead of the type each array operand and array answer crosses with.
auto lyra_rt_string_ref_get(void* reference) -> const void*;
void lyra_rt_string_ref_set(void* reference, const void* value);
void lyra_rt_string_ref_arm_sampling(void* reference);
auto lyra_rt_string_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_real_ref_get(void* reference) -> const void*;
void lyra_rt_real_ref_set(void* reference, const void* value);
void lyra_rt_real_ref_arm_sampling(void* reference);
auto lyra_rt_real_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_shortreal_ref_get(void* reference) -> const void*;
void lyra_rt_shortreal_ref_set(void* reference, const void* value);
void lyra_rt_shortreal_ref_arm_sampling(void* reference);
auto lyra_rt_shortreal_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_unmanagedref_ref_get(void* reference) -> const void*;
void lyra_rt_unmanagedref_ref_set(void* reference, const void* value);
void lyra_rt_unmanagedref_ref_arm_sampling(void* reference);
auto lyra_rt_unmanagedref_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_managedref_ref_get(void* reference) -> const void*;
void lyra_rt_managedref_ref_set(void* reference, const void* value);
void lyra_rt_managedref_ref_arm_sampling(void* reference);
auto lyra_rt_managedref_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_laidout_ref_get(void* reference) -> const void*;
void lyra_rt_laidout_ref_set(
    void* reference, const void* value, const void* value_type);
void lyra_rt_laidout_ref_arm_sampling(void* reference);
auto lyra_rt_laidout_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_string_cell_get(void* cell) -> const void*;
void lyra_rt_string_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_string_cell_set(void* cell, const void* value);
void lyra_rt_string_cell_arm_sampling(void* cell);
auto lyra_rt_string_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_bitvec_cell_get(void* cell) -> const void*;
void lyra_rt_bitvec_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_bitvec_cell_set(void* cell, const void* value);
auto lyra_rt_real_cell_get(void* cell) -> const void*;
void lyra_rt_real_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_real_cell_set(void* cell, const void* value);
void lyra_rt_real_cell_arm_sampling(void* cell);
auto lyra_rt_real_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_shortreal_cell_get(void* cell) -> const void*;
void lyra_rt_shortreal_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_shortreal_cell_set(void* cell, const void* value);
void lyra_rt_shortreal_cell_arm_sampling(void* cell);
auto lyra_rt_shortreal_cell_sampled_get(void* cell, const void* location)
    -> const void*;
auto lyra_rt_string_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_string_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_string_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_string_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_string_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_string_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_real_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_real_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_real_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_real_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_real_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_real_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_shortreal_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_shortreal_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_shortreal_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_shortreal_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_shortreal_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_shortreal_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);

// What the ticks of one clocking event settled for one expression (LRM
// 16.9.3), reached only through the history's own address. The entry names the
// representation every value in it is realized in.
//
// `install` fills it with the expression's default sampled value and fixes how
// far back it reaches, so a read has no empty case and nothing counts ticks;
// `push` records what a tick settled, dropping the entry no read can name; and
// `at` answers where the history keeps what the tick a read names settled,
// counting back from 1 for the most recent.
void lyra_rt_string_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_string_sampled_history_push(void* history, const void* value);
auto lyra_rt_string_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
void lyra_rt_real_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_real_sampled_history_push(void* history, const void* value);
auto lyra_rt_real_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
void lyra_rt_shortreal_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_shortreal_sampled_history_push(void* history, const void* value);
auto lyra_rt_shortreal_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
void lyra_rt_laidout_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth,
    const void* default_value_type);
void lyra_rt_laidout_sampled_history_push(void* history, const void* value);
auto lyra_rt_laidout_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
void lyra_rt_managedref_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_managedref_sampled_history_push(void* history, const void* value);
auto lyra_rt_managedref_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
void lyra_rt_unmanagedref_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_unmanagedref_sampled_history_push(
    void* history, const void* value);
auto lyra_rt_unmanagedref_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;

// The evaluations of one property that have no answer yet (LRM 16.14.1), a row
// each, which code compiled from the property takes through a tick 64 at a
// time: the words of a block hold a bit a row, and its queues the rows waiting
// for a number of ticks. `begin_tick` answers how many blocks there are, and
// `settle` how many evaluations stood in the rows `acting`. A table inside
// holds the evaluations of a part of the property that rows of the block
// `asker` of the one around `ask` for. Code keeping values of each evaluation,
// by the number of its row, also says which of those `standing_as` a row
// `share` it. Rows can `need` others of their table to hold or to fail, and
// `resolve` settles each by its own part and by those.
void lyra_rt_evaluation_table_install(
    void* table, std::uint64_t words, std::uint64_t queues,
    std::uint64_t inner);
auto lyra_rt_evaluation_table_inner(void* table, std::uint64_t inner) -> void*;
void lyra_rt_evaluation_table_keep_values(void* table);
auto lyra_rt_evaluation_row_number(std::uint64_t block, std::uint64_t row)
    -> std::uint64_t;
auto lyra_rt_evaluation_table_lacks_room(void* table) -> bool;
void lyra_rt_evaluation_table_make_room(void* table);
auto lyra_rt_evaluation_table_standing_as(
    const void* table, std::uint64_t block, std::uint64_t row) -> std::uint64_t;
void lyra_rt_evaluation_table_share(
    void* table, std::uint64_t block, std::uint64_t into, std::uint64_t other);
auto lyra_rt_evaluation_table_blocks(const void* table) -> std::uint64_t;
void lyra_rt_evaluation_table_ask(
    void* table, const void* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t place);
auto lyra_rt_evaluation_table_begun_for(
    const void* table, const void* from, std::uint64_t asker,
    std::uint64_t rows, std::uint64_t place, std::uint64_t after)
    -> std::uint64_t;
void lyra_rt_evaluation_table_join(
    void* table, const void* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t evaluation_row);
auto lyra_rt_evaluation_table_begin(
    void* table, const void* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t place) -> std::uint64_t;
auto lyra_rt_evaluation_table_next_begun(void* table) -> std::uint64_t;
void lyra_rt_evaluation_table_run_for(
    void* table, const void* from, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t evaluation_row);
auto lyra_rt_evaluation_table_attempts_yet_to_run(
    void* table, std::uint64_t block, std::uint64_t row) -> std::uint64_t;
auto lyra_rt_evaluation_table_askers(
    const void* table, std::uint64_t asker, std::uint64_t word)
    -> std::uint64_t;
void lyra_rt_evaluation_table_need(
    void* table, std::uint64_t block, std::uint64_t rows,
    std::uint64_t evaluation_row, bool holds);
void lyra_rt_evaluation_table_need_from(
    void* table, std::uint64_t block, std::uint64_t rows, std::uint64_t place,
    bool holds);
void lyra_rt_evaluation_table_stand_under(
    void* table, std::uint64_t block, std::uint64_t rows, std::uint64_t abort,
    bool holds);
auto lyra_rt_evaluation_table_standing_under(
    const void* table, std::uint64_t block, std::uint64_t abort)
    -> std::uint64_t;
void lyra_rt_evaluation_table_end_under(
    void* table, std::uint64_t block, std::uint64_t rows, std::uint64_t abort);
auto lyra_rt_evaluation_table_begun_to_need(
    const void* table, std::uint64_t block, std::uint64_t row,
    std::uint64_t place, bool holds, std::uint64_t after) -> std::uint64_t;
void lyra_rt_evaluation_table_resolve(
    void* table, std::uint64_t holds, std::uint64_t fails, std::uint64_t waits);
void lyra_rt_evaluation_table_resolve_as_it_stands(
    void* table, std::uint64_t holds, std::uint64_t would_hold,
    std::uint64_t would_fail);
void lyra_rt_evaluation_table_answer(
    void* table, std::uint64_t block, std::uint64_t rows);
auto lyra_rt_evaluation_table_begin_tick(void* table, std::uint64_t evaluations)
    -> std::uint64_t;
auto lyra_rt_evaluation_table_stand(void* table, std::uint64_t word)
    -> std::uint64_t;
void lyra_rt_evaluation_table_begin_standing(void* table, std::uint64_t word);
auto lyra_rt_evaluation_table_block(void* table, std::uint64_t block) -> void*;
void lyra_rt_evaluation_table_wait(
    void* table, std::uint64_t block, std::uint64_t queue, std::uint64_t rows,
    std::uint64_t seen);
auto lyra_rt_evaluation_table_release(
    void* table, std::uint64_t block, std::uint64_t queue, std::uint64_t least,
    std::uint64_t most) -> std::uint64_t;
auto lyra_rt_evaluation_table_waiting(
    const void* table, std::uint64_t block, std::uint64_t queue)
    -> std::uint64_t;
void lyra_rt_evaluation_table_withdraw(
    void* table, std::uint64_t block, std::uint64_t rows,
    std::uint64_t first_word, std::uint64_t end_word, std::uint64_t first_queue,
    std::uint64_t end_queue, std::uint64_t first_inner,
    std::uint64_t end_inner);
auto lyra_rt_evaluation_table_evaluations(
    const void* table, std::uint64_t block, std::uint64_t rows)
    -> std::uint64_t;
void lyra_rt_evaluation_table_settle(
    void* table, std::uint64_t block, std::uint64_t rows);
auto lyra_rt_evaluation_table_asked(
    const void* table, std::uint64_t asker, std::uint64_t rows,
    std::uint64_t block) -> std::uint64_t;
auto lyra_rt_evaluation_table_remaining(
    const void* table, void* sets, std::uint64_t block, std::uint64_t queue,
    std::uint64_t row, std::uint64_t least, std::uint64_t most)
    -> std::uint64_t;
auto lyra_rt_evaluation_table_sets(void* table) -> void*;

// The sets of ticks the code of a property works out at one tick, each named by
// the number the call making it answers until `clear`.
void lyra_rt_tick_sets_clear(void* sets);
auto lyra_rt_tick_sets_between(
    void* sets, std::uint64_t first, std::uint64_t last) -> std::uint64_t;
auto lyra_rt_tick_sets_union(void* sets, std::uint64_t lhs, std::uint64_t rhs)
    -> std::uint64_t;
auto lyra_rt_tick_sets_sum(void* sets, std::uint64_t lhs, std::uint64_t rhs)
    -> std::uint64_t;
auto lyra_rt_tick_sets_repeated(
    void* sets, std::uint64_t of, std::uint64_t done, std::uint64_t least,
    std::uint64_t most) -> std::uint64_t;
auto lyra_rt_tick_sets_shared(void* sets, std::uint64_t lhs, std::uint64_t rhs)
    -> std::uint64_t;
auto lyra_rt_tick_sets_later(void* sets, std::uint64_t lhs, std::uint64_t rhs)
    -> std::uint64_t;
auto lyra_rt_tick_sets_share_any(
    const void* sets, std::uint64_t lhs, std::uint64_t rhs) -> bool;

// A value cell keeping an object of the library's own, read and written where
// the library keeps it. `store` overwrites the cell -- the first store
// installs the declared representation -- and `load` answers with the value
// where the cell holds it. No runtime handle and no subscriber wakeup: it is no
// variable, and nothing waits on it.
void lyra_rt_string_value_cell_store(void* cell, const void* value) noexcept;
auto lyra_rt_string_value_cell_load(void* cell) noexcept -> void*;

// A check an access owes (LRM 11.9, 25.9): raises `message` as a simulation
// error unless `holds`. `message` is a literal and crosses as the constant
// itself, which is what every literal operand does.
void lyra_rt_assert(bool holds, const char* message, const void* location);

// LRM 6.16: an integral value's bytes as text, its NUL bytes removed.
auto lyra_rt_string_from_bits(
    const void* bits, std::int64_t bits_width, bool bits_are_four_state,
    void* out) -> void*;
// LRM 5.9, 6.16: the string that takes text, its NUL bytes removed.
auto lyra_rt_string_from_literal_text(const void* text, void* out) -> void*;
// A string's characters as text (LRM 21.3.4.3, 5.9).
auto lyra_rt_string_as_text(const void* value, void* out) -> void*;
// A string's characters read where they lie, which the string must outlive.
auto lyra_rt_string_view(const void* value, void* out) -> void*;
// The C string a `string` crosses the DPI-C boundary as (LRM 35.5.6). It points
// into the SV value, which outlives the call, so the foreign side may read it
// for the call's duration.
auto lyra_rt_string_cstr(const void* value) -> const char*;
auto lyra_rt_string_len(const void* value, void* out) -> void*;
auto lyra_rt_string_getc(const void* value, const void* position, void* out)
    -> void*;
auto lyra_rt_string_toupper(const void* value, void* out) -> void*;
auto lyra_rt_string_tolower(const void* value, void* out) -> void*;
auto lyra_rt_string_compare(const void* lhs, const void* rhs, void* out)
    -> void*;
auto lyra_rt_string_icompare(const void* lhs, const void* rhs, void* out)
    -> void*;
auto lyra_rt_string_substr(
    const void* value, const void* first, const void* last, void* out) -> void*;
auto lyra_rt_string_atoi(const void* value, void* out) -> void*;
auto lyra_rt_string_atohex(const void* value, void* out) -> void*;
auto lyra_rt_string_atooct(const void* value, void* out) -> void*;
auto lyra_rt_string_atobin(const void* value, void* out) -> void*;
auto lyra_rt_string_atoreal(const void* value, void* out) -> void*;
// LRM 6.16.3 writes one character of the receiver, and LRM 6.16.14 -- 6.16.18
// format the receiver from a number; each changes the string where it lies.
void lyra_rt_string_putc(
    void* value, const void* position, const void* character,
    std::int64_t character_width, bool character_is_signed,
    bool character_is_four_state);
void lyra_rt_string_itoa(
    void* value, const void* number, std::int64_t number_width,
    bool number_is_signed, bool number_is_four_state);
void lyra_rt_string_hextoa(
    void* value, const void* number, std::int64_t number_width,
    bool number_is_signed, bool number_is_four_state);
void lyra_rt_string_octtoa(
    void* value, const void* number, std::int64_t number_width,
    bool number_is_signed, bool number_is_four_state);
void lyra_rt_string_bintoa(
    void* value, const void* number, std::int64_t number_width,
    bool number_is_signed, bool number_is_four_state);
void lyra_rt_string_realtoa(void* value, const void* number);

// LRM 21.3.4.3 `$sscanf` of the text `input`. The completion leads with the
// count of input items and the count of outputs written, then carries one value
// per output, each of the type `answer_type` states for it. The hierarchical
// name a `%m` answers and the time scale a `%t` is read against are facts of
// the call site, so they arrive as operands.
auto lyra_rt_scan_string(
    const void* input, const void* format, const void* scope_path,
    const void* time_format, std::int64_t timeunit_power, const void* location,
    const void* answer_type, void* out) -> void*;
// The text `$sscanf` reads an integral value or an unpacked array of bytes as:
// the characters of the bytes `run` holds, a zero one included.
auto lyra_rt_byte_string_of_characters(const void* run, void* out) -> void*;
// Text as the stream of an unpacked array of bytes holding its characters,
// every one kept (LRM 5.9, 7.6).
auto lyra_rt_byte_string_to_bit_vec(const void* text, void* out) -> void*;
// How many characters text is, as an `int` (LRM 21.3.4.2).
auto lyra_rt_byte_string_len(const void* text, void* out) -> void*;

auto lyra_rt_string_add(const void* lhs, const void* rhs, void* out) -> void*;
auto lyra_rt_string_concat(void* parts, std::uint64_t parts_count, void* out)
    -> void*;
auto lyra_rt_replicate_string(
    const void* operand, std::int64_t count, void* out) -> void*;
auto lyra_rt_string_eq(const void* lhs, const void* rhs) -> std::uint8_t;
auto lyra_rt_string_ne(const void* lhs, const void* rhs) -> std::uint8_t;
auto lyra_rt_string_case_equal(const void* lhs, const void* rhs, void* out)
    -> void*;
auto lyra_rt_string_lt(const void* lhs, const void* rhs) -> std::uint8_t;
auto lyra_rt_string_le(const void* lhs, const void* rhs) -> std::uint8_t;
auto lyra_rt_string_gt(const void* lhs, const void* rhs) -> std::uint8_t;
auto lyra_rt_string_ge(const void* lhs, const void* rhs) -> std::uint8_t;

// The `real` / `realtime` domain. A real is the C double generated code lays
// out, copies and computes on itself (LRM 6.12), so what is here is what the
// library has content for, each entry reading the real where it lies: `===`,
// the mathematics, reading a real out as an integer or its bits and building
// one from either, reshaping the other precision, a cell holding a real past
// the body that wrote it, and printing.
auto lyra_rt_real_case_equal(const void* lhs, const void* rhs, void* out)
    -> void*;

// The LRM 20.8.2 Table 20-4 mathematics, whose behavior the standard defines
// to be that of the C library function each is cross-listed with. The
// two-argument rows take their second operand after the receiver, and `pow` is
// the row LRM 11.4.3 `**` on real operands asks for as well.
auto lyra_rt_real_pow(const void* base, const void* exponent, void* out)
    -> void*;
auto lyra_rt_real_ln(const void* value, void* out) -> void*;
auto lyra_rt_real_log10(const void* value, void* out) -> void*;
auto lyra_rt_real_exp(const void* value, void* out) -> void*;
auto lyra_rt_real_sqrt(const void* value, void* out) -> void*;
auto lyra_rt_real_floor(const void* value, void* out) -> void*;
auto lyra_rt_real_ceil(const void* value, void* out) -> void*;
auto lyra_rt_real_sin(const void* value, void* out) -> void*;
auto lyra_rt_real_cos(const void* value, void* out) -> void*;
auto lyra_rt_real_tan(const void* value, void* out) -> void*;
auto lyra_rt_real_asin(const void* value, void* out) -> void*;
auto lyra_rt_real_acos(const void* value, void* out) -> void*;
auto lyra_rt_real_atan(const void* value, void* out) -> void*;
auto lyra_rt_real_atan2(const void* y, const void* x, void* out) -> void*;
auto lyra_rt_real_hypot(const void* x, const void* y, void* out) -> void*;
auto lyra_rt_real_sinh(const void* value, void* out) -> void*;
auto lyra_rt_real_cosh(const void* value, void* out) -> void*;
auto lyra_rt_real_tanh(const void* value, void* out) -> void*;
auto lyra_rt_real_asinh(const void* value, void* out) -> void*;
auto lyra_rt_real_acosh(const void* value, void* out) -> void*;
auto lyra_rt_real_atanh(const void* value, void* out) -> void*;

// Reading a real out as an integer: LRM 6.12.1 rounds, LRM 20.5 `$rtoi`
// truncates, and the bit-pattern pair carries the IEEE 754 encoding itself.
auto lyra_rt_real_to_integral(
    const void* value, std::int64_t out_width, bool out_is_four_state,
    void* out) -> void*;
auto lyra_rt_real_truncate(const void* value) -> std::int64_t;
auto lyra_rt_real_to_bits(const void* value) -> std::int64_t;
auto lyra_rt_real_from_bits(std::int64_t bits, void* out) -> void*;

auto lyra_rt_real_from_integral(
    const void* value, std::int64_t value_width, bool value_is_signed,
    bool value_is_four_state, void* out) -> void*;
auto lyra_rt_real_convert_from_shortreal(const void* value, void* out) -> void*;
auto lyra_rt_real_convert_from_real(const void* value, void* out) -> void*;
void lyra_rt_real_value_cell_store(void* cell, const void* value) noexcept;
auto lyra_rt_real_value_cell_load(void* cell) noexcept -> void*;
auto lyra_rt_real_print_item_make(
    const void* value, const void* spec, void* out) -> void*;
auto lyra_rt_real_format_arg_make(const void* value, void* out) -> void*;

// The `shortreal` domain, the C float peer of the real domain above.
auto lyra_rt_shortreal_case_equal(const void* lhs, const void* rhs, void* out)
    -> void*;
auto lyra_rt_shortreal_pow(const void* base, const void* exponent, void* out)
    -> void*;
auto lyra_rt_shortreal_to_integral(
    const void* value, std::int64_t out_width, bool out_is_four_state,
    void* out) -> void*;
auto lyra_rt_shortreal_to_bits(const void* value) -> std::int64_t;
auto lyra_rt_shortreal_from_bits(std::int64_t bits, void* out) -> void*;
auto lyra_rt_shortreal_from_integral(
    const void* value, std::int64_t value_width, bool value_is_signed,
    bool value_is_four_state, void* out) -> void*;
auto lyra_rt_shortreal_convert_from_real(const void* value, void* out) -> void*;
void lyra_rt_shortreal_value_cell_store(void* cell, const void* value) noexcept;
auto lyra_rt_shortreal_value_cell_load(void* cell) noexcept -> void*;
auto lyra_rt_shortreal_print_item_make(
    const void* value, const void* spec, void* out) -> void*;
auto lyra_rt_shortreal_format_arg_make(const void* value, void* out) -> void*;

// The domain of a reference that owns nothing: a chandle (LRM 6.14) and a
// virtual interface (LRM 25.9). Its value is one address, which generated code
// copies, compares, tests and converts itself, so what is here is what a
// variable holding one and a whole-value question ask of the library.
auto lyra_rt_unmanagedref_case_equal(
    const void* lhs, const void* rhs, void* out) -> void*;
void lyra_rt_unmanagedref_value_cell_store(
    void* cell, const void* value) noexcept;
auto lyra_rt_unmanagedref_value_cell_load(void* cell) noexcept -> void*;
auto lyra_rt_unmanagedref_cell_get(void* cell) -> const void*;
void lyra_rt_unmanagedref_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_unmanagedref_cell_set(void* cell, const void* value);
void lyra_rt_unmanagedref_cell_arm_sampling(void* cell);
auto lyra_rt_unmanagedref_cell_sampled_get(void* cell, const void* location)
    -> const void*;

// The managed-reference domain (LRM 8.3, and the LRM 9.7 `process` a handle
// names). What a handle carries is the object's address together with a share
// of its ownership, and a share cannot be recovered from an address alone, so
// the two travel together and a store copies both. LRM Table 11-1's "Any data
// type" row is the whole operator surface -- the equality family and the
// boolean test. A null handle is every byte of it zero, so generated code
// writes one with no entry.
auto lyra_rt_managedref_eq(const void* lhs, const void* rhs) -> std::uint8_t;
auto lyra_rt_managedref_ne(const void* lhs, const void* rhs) -> std::uint8_t;
auto lyra_rt_managedref_case_equal(const void* lhs, const void* rhs, void* out)
    -> void*;
auto lyra_rt_managedref_to_bool(const void* operand) -> bool;
void lyra_rt_managedref_value_cell_store(
    void* cell, const void* value) noexcept;
auto lyra_rt_managedref_value_cell_load(void* cell) noexcept -> void*;
auto lyra_rt_managedref_cell_get(void* cell) -> const void*;
void lyra_rt_managedref_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_managedref_cell_set(void* cell, const void* value);
void lyra_rt_managedref_cell_arm_sampling(void* cell);
auto lyra_rt_managedref_cell_sampled_get(void* cell, const void* location)
    -> const void*;
auto lyra_rt_managedref_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_managedref_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_managedref_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_managedref_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_managedref_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_managedref_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);

// The domain of a value laid out by its type: a structure (LRM 7.2), a union
// (LRM 7.3), a tuple a lowering composes, and a fixed-size unpacked array (LRM
// 7.4.2). Such a value is laid out by the program that uses it and states
// nothing of its type in its bytes: a holder is told the type, with how a
// value of it starts, where it is built, and an entry realized for the domain
// is told it once, after its operands. Building one, comparing two and every
// other operation on the whole value are the program's own, compiled for the
// type. What remains here is what a storage wrapper does with such a value,
// whatever its type, and what the language does with an array's elements.
void lyra_rt_laidout_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_laidout_cell_set(void* cell, const void* value);
void lyra_rt_laidout_cell_arm_sampling(void* cell);
auto lyra_rt_laidout_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location, LyraTakePositions value_take_positions)
    -> std::int64_t;
auto lyra_rt_laidout_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_laidout_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_laidout_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location, LyraTakePositions value_take_positions)
    -> std::int64_t;
auto lyra_rt_laidout_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_laidout_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_laidout_cell_sampled_get(void* cell, const void* location) -> const
    void*;

// The core a dynamic array is, laid out as its type says: an array of no
// elements told the record `element` of its element type and the bounds
// `bounds` it was declared with (LRM 7.10.5), built in `out`;
// storage for `count` elements, holding no value; that storage made the
// array's elements; and the array letting go of its elements, answering
// whether its own code ends them, and the storage of elements so ended given
// back. Where an element of the storage lies, and how many the array holds,
// are read off the core's published fields where they lie.
auto lyra_rt_dynamic_array_construct(
    const void* element, const void* bounds, void* out) noexcept -> void*;
auto lyra_rt_dynamic_array_generation(
    const void* array, std::uint64_t count) noexcept -> void*;
void lyra_rt_dynamic_array_adopt(
    void* array, void* data, std::uint64_t count) noexcept;
auto lyra_rt_dynamic_array_let_go(void* array) noexcept -> bool;
void lyra_rt_dynamic_array_free(void* array) noexcept;
// A fixed-size unpacked array (LRM 7.4.2). The body that holds one lays it out
// as its elements one after another and nothing else, so its bytes state no
// type: an entry realized for arrays of one type is told that type once, after
// its operands, and every array of it crosses as the address of its elements;
// an array of another type crosses followed by its own type, and the type of
// an array an entry builds of another type is told just ahead of `out`. A cell,
// a net, a driver and a value cell each hold one with its type, so reading what
// one holds answers with the array's elements where they lie. Every access
// names an element by its ordinal: the declared range is the static type's, and
// a select has read it before any of these is reached. `repeat` lays copies of
// `unit` down one after another until the array is full (LRM 10.9.1): how many
// times is the type's to say, since it fixes the element count.
auto lyra_rt_laidout_repeat(
    void* unit, std::uint64_t unit_count, const void* answer_type, void* out)
    -> void*;
auto lyra_rt_laidout_size(const void* array, const void* array_type, void* out)
    -> void*;

// Nets and their drivers (LRM 6.5, 6.6). A net is storage of its own, like a
// cell: one `net_initialize` entry per resolution fixes, once, the
// contribution its net type makes to its own resolution -- the scalar it shows
// at each position nothing drives, and the strength it holds that scalar at
// (LRM 6.7.1). A net is told its declared type where it is built -- how many
// positions an integral one has, and the type of an unpacked aggregate. A net
// of a type no net type resolves -- a real, a string, a class handle, or an
// aggregate holding one -- is a net of a nettype with no resolution function
// (LRM 6.6.7): its `unresolved_net_initialize` entry hands it a value of its
// type, which it shows where no driver decides it, and its net type
// contributes nothing. What a net of a net type shows is the resolution of
// every contribution. A net takes no store -- a value reaches a net only
// through a driver.
//
// `attach_part_driver` issues a driver of some of a net's positions, at the
// strengths its source drives a 0 and a 1 at, whatever type the net holds: a
// driver names positions, which carry no type, so one entry attaches it to any
// net that resolves them. `attach_whole_driver` issues a driver of all of them,
// and `attach_three_state_driver` a three-state driver of some (LRM 28.6), the
// same way. `unresolved_net_attach_driver` issues the one driver of a net of a
// nettype with no resolution function. Each builds the driver in the storage
// its source holds it in, and the net keeps for it only its contribution.
// `part_net_driver_set` gives a driver of some positions those it drives as
// one integral value; `whole_net_driver_set` gives a driver of a whole net a
// value of the net's type, which the net reads as it lies, so it is told
// nothing of that type; `three_state_net_driver_set_with_enable` gives a
// three-state driver's value and whether it drives each position, as two
// values of the 4-state part a gate's output is connected to (LRM 28.6,
// 23.3.3); and `unresolved_net_driver_set` gives the one driver of a net with
// no resolution function its whole value, after which the net shows what its
// drivers then determine and wakes its subscribers only on a real change. That
// one driver is also read back by `unresolved_net_driver_get`, and written in
// part through `unresolved_net_driver_open_for_write`.
//
// `net_join` states that some positions of one net and as many positions of
// another are one physical net, whose contributions resolve together (LRM
// 23.3.3.7, 10.11). It takes the other net rather than a value, the position
// each side starts at in its own net, and how many positions they cover; it
// states no direction, and both nets then answer over those positions with what
// that one resolution produces. A connection between two whole nets states
// every position of them; `net_join_whole` states that of two whole nets of
// one type, which then show one value under both names, where it lies. A net
// of an unpacked aggregate numbers its positions part by part (LRM 6.7.1), so
// a connection names them as it names a vector's bits; a net no net type
// resolves has no positions a resolution reaches, and no `net_join`.
//
// These exist for every integral domain, for a value laid out by its type,
// and for a real, a string and a class handle: LRM 6.7.1 names a net of a
// 4-state integral type and of an aggregate of them, and an input port written
// with no port kind declares a net of whatever type it is written with (LRM
// 23.2.2.3).
//
// Forcing a net and releasing it (LRM 10.6.2) changes the value the net shows;
// its drivers go on updating their contributions underneath, which is what
// the net answers with again once it is released.
void lyra_rt_net_join(
    void* net, void* other, std::int64_t here, std::int64_t there,
    std::int64_t count, std::int64_t here_reached_first,
    std::int64_t here_reached_count, std::int64_t there_reached_first,
    std::int64_t there_reached_count, const void* location);
void lyra_rt_net_join_whole(void* net, void* other, const void* location);
// The text the strength conversion writes `count` positions of a net from
// `first` as (LRM 21.2.1.4), of which the net has those of the run reached.
auto lyra_rt_net_strength_text(
    const void* net, std::int64_t first, std::int64_t count,
    std::int64_t reached_first, std::int64_t reached_count, void* out) -> void*;
auto lyra_rt_attach_part_driver(
    void* net, std::int64_t strength0, std::int64_t strength1,
    std::int64_t first, std::int64_t reached_first, std::int64_t reached_count,
    const void* location, void* out) -> void*;
auto lyra_rt_attach_whole_driver(
    void* net, std::int64_t strength0, std::int64_t strength1,
    const void* location, void* out) -> void*;
auto lyra_rt_attach_three_state_driver(
    void* net, std::int64_t strength0, std::int64_t strength1,
    std::int64_t first, std::int64_t reached_first, std::int64_t reached_count,
    const void* location, void* out) -> void*;
void lyra_rt_laidout_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_laidout_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_laidout_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_laidout_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_laidout_unresolved_net_initialize(
    void* net, const void* prototype);
auto lyra_rt_laidout_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_laidout_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_laidout_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_laidout_resolved_net_arm_sampling(void* net);
auto lyra_rt_laidout_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
auto lyra_rt_laidout_unresolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location, LyraTakePositions value_take_positions)
    -> std::int64_t;
auto lyra_rt_laidout_unresolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_laidout_unresolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_laidout_unresolved_net_arm_sampling(void* net);
auto lyra_rt_laidout_unresolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_laidout_whole_net_driver_set(void* driver, const void* value);
auto lyra_rt_laidout_unresolved_net_attach_driver(
    void* net, const void* location, void* out) -> void*;
auto lyra_rt_laidout_unresolved_net_driver_get(void* driver) -> const void*;
void lyra_rt_laidout_unresolved_net_driver_set(void* driver, const void* value);
void lyra_rt_string_unresolved_net_initialize(void* net, const void* prototype);
auto lyra_rt_string_unresolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_string_unresolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_string_unresolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_string_unresolved_net_arm_sampling(void* net);
auto lyra_rt_string_unresolved_net_sampled_get(void* net, const void* location)
    -> const void*;
auto lyra_rt_string_unresolved_net_attach_driver(
    void* net, const void* location, void* out) -> void*;
auto lyra_rt_string_unresolved_net_driver_get(void* driver) -> const void*;
void lyra_rt_string_unresolved_net_driver_set(void* driver, const void* value);
void lyra_rt_real_unresolved_net_initialize(void* net, const void* prototype);
auto lyra_rt_real_unresolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_real_unresolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_real_unresolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_real_unresolved_net_arm_sampling(void* net);
auto lyra_rt_real_unresolved_net_sampled_get(void* net, const void* location)
    -> const void*;
auto lyra_rt_real_unresolved_net_attach_driver(
    void* net, const void* location, void* out) -> void*;
auto lyra_rt_real_unresolved_net_driver_get(void* driver) -> const void*;
void lyra_rt_real_unresolved_net_driver_set(void* driver, const void* value);
void lyra_rt_shortreal_unresolved_net_initialize(
    void* net, const void* prototype);
auto lyra_rt_shortreal_unresolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_shortreal_unresolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_shortreal_unresolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_shortreal_unresolved_net_arm_sampling(void* net);
auto lyra_rt_shortreal_unresolved_net_sampled_get(
    void* net, const void* location) -> const void*;
auto lyra_rt_shortreal_unresolved_net_attach_driver(
    void* net, const void* location, void* out) -> void*;
auto lyra_rt_shortreal_unresolved_net_driver_get(void* driver) -> const void*;
void lyra_rt_shortreal_unresolved_net_driver_set(
    void* driver, const void* value);
void lyra_rt_managedref_unresolved_net_initialize(
    void* net, const void* prototype);
auto lyra_rt_managedref_unresolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_managedref_unresolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_managedref_unresolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_managedref_unresolved_net_arm_sampling(void* net);
auto lyra_rt_managedref_unresolved_net_sampled_get(
    void* net, const void* location) -> const void*;
auto lyra_rt_managedref_unresolved_net_attach_driver(
    void* net, const void* location, void* out) -> void*;
auto lyra_rt_managedref_unresolved_net_driver_get(void* driver) -> const void*;
void lyra_rt_managedref_unresolved_net_driver_set(
    void* driver, const void* value);

// Fresh storage from the run's recycler `recycler`, whose free list is empty;
// the storage `storage` points at, which holds no value, as C++'s reserved
// placement form answers it; and the reports that a queue grew past its bound
// and that a write through an invalid index was ignored, each said where
// `location` names.
auto lyra_rt_recycler_allocate(void* recycler) noexcept -> void*;
auto lyra_rt_default_placement_new(void* storage) noexcept -> void*;
void lyra_rt_queue_grew_past_its_bound(const void* location) noexcept;
void lyra_rt_queue_written_at_an_invalid_index(const void* location) noexcept;
void lyra_rt_assoc_read_at_an_invalid_index(const void* location) noexcept;
void lyra_rt_assoc_read_at_a_missing_entry(const void* location) noexcept;
void lyra_rt_assoc_written_at_an_invalid_index(const void* location) noexcept;

// The core a queue is, laid out as its type says (LRM 7.10): a queue of no
// elements told the record `element` of its element type and the bounds
// `bounds` it was declared with (LRM 7.10.5), built in `out`; a ring long
// enough for `count` elements; the element built at `storage` put at
// `position`; the ring of a queue holding no element given back; what `from`
// holds made the elements of a queue that let go of its own, `from` left
// holding none and the queue keeping its bounds; the elements in the opposite
// order; the element at `position` taken out of the order, answering the
// storage it still lies in; and the elements put in the order of positions
// `order`, a dynamic array of 64-bit two-state integers, holds. How many
// elements the queue holds, and where one lies, are read off the core's
// published fields where they lie.
auto lyra_rt_queue_construct(
    const void* element, const void* bounds, void* out) noexcept -> void*;
void lyra_rt_queue_reserve(void* queue, std::uint64_t count) noexcept;
void lyra_rt_queue_commit(
    void* queue, std::uint64_t position, void* storage) noexcept;
void lyra_rt_queue_free_ring(void* queue) noexcept;
void lyra_rt_queue_adopt(void* queue, void* from) noexcept;
void lyra_rt_queue_reverse(void* queue) noexcept;
auto lyra_rt_queue_unlink(void* queue, std::uint64_t position) noexcept
    -> void*;
void lyra_rt_queue_apply_order(void* queue, const void* order) noexcept;

// The core an associative array is, laid out as its type says (LRM 7.8): an
// array of no entries ordered by the index kind numbered `kind`, told the
// records of its index and element types and the bounds `bounds` it was
// declared with (LRM 7.10.5), built in `out`; the element of the entry an index
// of a kind the core orders names, or none; storage for an entry, answering
// where its element lies, and where its index lies; the entry built there
// committed; the entry whose element lies at `element` removed, or every entry;
// the entries in order, and the one after or before an index; storage for the
// value a `default:` clause gives, that value set, and where it lies, none
// where none was given (LRM 7.9.11); and the whole ended. How many entries the
// array holds is read off the core's field where it lies.
auto lyra_rt_assoc_construct(
    std::int64_t kind, const void* index, const void* element,
    const void* bounds, void* out) noexcept -> void*;
auto lyra_rt_assoc_find(const void* array, const void* index) noexcept -> void*;
auto lyra_rt_assoc_prepare(const void* array) noexcept -> void*;
auto lyra_rt_assoc_index_of(const void* array, void* element) noexcept -> void*;
void lyra_rt_assoc_commit(void* array, void* element) noexcept;
void lyra_rt_assoc_remove(void* array, void* element) noexcept;
void lyra_rt_assoc_clear(void* array) noexcept;
auto lyra_rt_assoc_core_first(const void* array) noexcept -> void*;
auto lyra_rt_assoc_core_last(const void* array) noexcept -> void*;
auto lyra_rt_assoc_core_next(const void* array, const void* element) noexcept
    -> void*;
auto lyra_rt_assoc_core_previous(
    const void* array, const void* element) noexcept -> void*;
auto lyra_rt_assoc_after(const void* array, const void* index) noexcept
    -> void*;
auto lyra_rt_assoc_before(const void* array, const void* index) noexcept
    -> void*;
auto lyra_rt_assoc_prepare_default(const void* array) noexcept -> void*;
void lyra_rt_assoc_set_default(void* array, void* element) noexcept;
auto lyra_rt_assoc_core_stated_default(const void* array) noexcept -> const
    void*;
void lyra_rt_assoc_end(void* array) noexcept;
void lyra_rt_assoc_adopt(void* array, void* from) noexcept;
// LRM 7.8.1, 7.8.6: whether a wildcard index holds an x or a z.
auto lyra_rt_wildcard_index_has_unknown(const void* index) noexcept -> bool;

// LRM 21.4 / 21.5 memory load and dump: the words a task moves, built in `out`
// from the file name, the declared ranges of a memory of fixed size -- a
// sequence of machine integers, each dimension's left bound, its right and its
// increment (LRM 20.7), the addressed dimension first, and none for any other
// memory -- the addresses the call names, none, a start, or a start and a
// finish, each a value of the position type, and the radix. A load into a
// memory of an enumerated type is handed the enumeration's members ahead of the
// file name, since only a member's value is a word of it (LRM 21.4.2). The
// memory's own code then reads the file through them, by the addresses of its
// kind, and takes each word, or hands each word of a dump over and has it
// written.
auto lyra_rt_read_mem(
    void* runtime, const void* name, void* dims, std::uint64_t dims_count,
    void* addresses, std::uint64_t addresses_count, std::int64_t base,
    void* out) -> void*;
auto lyra_rt_read_enumerated_mem(
    void* runtime, const void* enumeration, const void* name, void* dims,
    std::uint64_t dims_count, void* addresses, std::uint64_t addresses_count,
    std::int64_t base, void* out) -> void*;
auto lyra_rt_write_mem(
    void* runtime, const void* name, void* dims, std::uint64_t dims_count,
    void* addresses, std::uint64_t addresses_count, std::int64_t base,
    void* out) -> void*;
void lyra_rt_memory_words_read_grid(void* words, const void* location);
void lyra_rt_memory_words_read_dense(
    void* words, std::int64_t count, const void* location);
void lyra_rt_memory_words_read_keyed(
    void* words, std::int64_t lowest, std::int64_t highest,
    const void* location);
void lyra_rt_memory_words_plan_grid(void* words);
void lyra_rt_memory_words_plan_dense(void* words, std::int64_t count);
void lyra_rt_memory_words_plan_keyed(
    void* words, std::int64_t lowest, std::int64_t highest);
auto lyra_rt_memory_words_count(const void* words) noexcept -> std::int64_t;
auto lyra_rt_memory_words_ordinal(
    const void* words, std::int64_t k, std::int64_t dimension) noexcept
    -> std::int64_t;
auto lyra_rt_memory_words_key(const void* words, std::int64_t k) noexcept
    -> std::int64_t;
auto lyra_rt_memory_words_bytes_read(const void* words) noexcept
    -> std::int64_t;
auto lyra_rt_memory_words_word(
    const void* words, std::int64_t k, const void* answer_type, void* out)
    -> void*;
void lyra_rt_memory_words_put(
    void* words, std::int64_t k, const void* word, const void* word_type);
void lyra_rt_memory_words_put_keyed(
    void* words, std::int64_t key, const void* word, const void* word_type);
void lyra_rt_memory_words_commit(void* words, const void* location);

// LRM 20.6.2 `$bits` over the domains whose value is a bit stream: how many
// bits the value currently holds, which for an aggregate is its parts' streams
// laid end to end.
auto lyra_rt_string_bitstream_width(
    const void* value, const void* location, void* out) -> void*;

// LRM 6.24.3: the bits a value makes, one entry per domain a fixed-size stream
// is built from; a domain whose width only the running program fixes has no
// entry, because no stream over one is nameable. The stream is laid out in
// `out` as the unsigned integral value the caller states it is: how wide, and
// whether it holds x or z. A value read back from one is one entry for every
// type: it is told the type it answers, `answer_type`, which builds the value
// the stream replaces, and that type's operations, `answer_operations`, which
// fix how many positions each part takes and read the stream back.
auto lyra_rt_from_bitstream(
    const void* bits, std::int64_t bits_width, bool bits_are_four_state,
    const void* location, const void* answer_type,
    const void* answer_operations, void* out) -> void*;

// LRM 20.9 `$countbits` over the domains whose value is a bit stream. An
// aggregate reduces over its parts, so each of these is the same fold seen at a
// different element type.
auto lyra_rt_string_count_bits(
    const void* value, const void* control_bits, const void* location,
    void* out) -> void*;

// The whole-value operations of each domain a structure's own functions apply
// to its members (LRM 7.2): a member of any domain is asked them, so each has
// an entry here even where no program asks it of a value of that domain alone.
// Where a domain the language admits has no such operation on this backend
// yet, its entry answers as an operation not carried out; where the language
// gives the domain none, there is no entry and no structure holding one has
// the operation.
//
// A structure's type is handed the stream it writes its bits into, or is read
// out of, as a view of its words, while the function compiled for a structure
// answers and reads values of the types its own code states. These entries
// stand between. `stream_write` is handed the function answering a structure's
// stream as a value of `bits_width` bits: it holds that value while the
// function makes it, and writes it into the stream below its `filled` most
// significant positions. `stream_build` is handed the function building a
// structure from such a value: it reads the value out of the stream below its
// `taken` most significant positions and holds it while the function builds
// the structure in `out`. Each answers how many positions are filled, or
// taken, after it. A function compiled for a structure reports at its caller,
// and each that calls one is reached through a type's table, which is handed no
// place, so it hands the function none and the place bound stands.
using LyraStreamOf =
    void (*)(const void* value, const void* location, void* bits);
using LyraBuiltFromStream =
    void (*)(const void* bits, const void* location, void* out);
auto lyra_rt_stream_write(
    LyraStreamOf stream_of, const void* value, std::int64_t bits_width,
    bool bits_are_four_state, const void* stream, std::uint64_t filled)
    -> std::uint64_t;
auto lyra_rt_stream_build(
    LyraBuiltFromStream built_from, const void* stream, std::uint64_t taken,
    std::int64_t bits_width, bool bits_are_four_state, void* out)
    -> std::uint64_t;
// The same two for a structure whose stream is a run of bits as long as the
// value makes it (LRM 6.24.3): `run_write` holds the run the function answers
// and writes it below the stream's `filled` most significant positions, and
// `run_build` hands the function the run of the stream's positions from
// `taken` up to `until` to build the structure from.
using LyraRunOf = void (*)(const void* value, const void* location, void* run);
using LyraBuiltFromRun =
    void (*)(const void* run, const void* location, void* out);
auto lyra_rt_run_write(
    LyraRunOf run_of, const void* value, const void* stream,
    std::uint64_t filled) -> std::uint64_t;
auto lyra_rt_run_build(
    LyraBuiltFromRun built_from, const void* stream, std::uint64_t taken,
    std::uint64_t until, void* out) -> std::uint64_t;
// The positions a net resolves of a value of a type laid out by its type, which
// `positions_of` answers as a value of `bits_width` bits, held while it makes
// them and written into the view `out`. Making them can fail at nothing, so
// the function is handed no place to report at.
using LyraPositionsOf = void (*)(const void* value, void* bits);
void lyra_rt_positions_write(
    LyraPositionsOf positions_of, const void* value, std::int64_t bits_width,
    bool bits_are_four_state, const void* out);
// What a type's table or its operations hold for an operation the language
// does not define for the type, which the front end leaves no program to ask:
// a type generated code states fails it as a type the library defines does.
[[noreturn]] void lyra_rt_type_lacks_operation();
// An index of a wildcard-indexed array where an assignment pattern states it
// (LRM 7.8.1, 7.9.11): such an index has no type but the one it was written
// in, so it is an object holding a copy of the value with that type, as the
// array keeps each of its indices. `make` builds one of a value crossing with
// its type, `default` one of no value yet, and the rest are that object's
// lifecycle.
auto lyra_rt_wildcard_index_default(void* out) -> void*;
auto lyra_rt_wildcard_index_make(
    const void* value, const void* value_type, void* out) -> void*;
auto lyra_rt_wildcard_index_copy(const void* value, void* out) -> void*;
auto lyra_rt_wildcard_index_relocate(void* value, void* out) -> void*;
void lyra_rt_wildcard_index_destroy(void* object);
void lyra_rt_wildcard_index_assign(void* storage, const void* value);
// A value of any type (LRM 15.4.9). `make` keeps a copy of a value crossing
// with its type, together with the identity a value is tested by;
// `see_as_any` makes a reference to one, which receives into the storage its
// first operand refers to, of the type told after its operands, and is then
// carried on by the closure it borrows; and `receive_any` writes a value of any
// type where such a reference stands, where the two are of one identity,
// answering whether it did (LRM 15.4.5). The rest are such a value's lifecycle.
auto lyra_rt_any_make(
    const void* value, const void* value_type, const char* identity, void* out)
    -> void*;
auto lyra_rt_see_as_any(
    const void* incoming, const char* identity, void* carry,
    const void* value_type, void* out) -> void*;
auto lyra_rt_receive_any(const void* reference, const void* value) -> bool;
auto lyra_rt_any_default(void* out) -> void*;
auto lyra_rt_any_reference_default(void* out) -> void*;
auto lyra_rt_variable_reference_default(void* out) -> void*;
auto lyra_rt_weak_reference_default(void* out) -> void*;
auto lyra_rt_any_copy(const void* value, void* out) -> void*;
auto lyra_rt_any_relocate(void* value, void* out) -> void*;
void lyra_rt_any_destroy(void* object);
void lyra_rt_any_assign(void* storage, const void* value);
// What holds a value of any type in a variable, and a reference to one.
auto lyra_rt_any_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_any_cell_get(void* cell) -> const void*;
void lyra_rt_any_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_any_cell_set(void* cell, const void* value);
void lyra_rt_any_cell_arm_sampling(void* cell);
auto lyra_rt_any_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_any_cell_open_for_write(void* cell, void* out) -> void*;
void lyra_rt_any_cell_construct(void* storage);
void lyra_rt_any_cell_destroy(void* storage);
auto lyra_rt_any_ref_get(void* reference) -> const void*;
void lyra_rt_any_ref_set(void* reference, const void* value);
void lyra_rt_any_ref_arm_sampling(void* reference);
auto lyra_rt_any_ref_sampled_get(void* reference, const void* location) -> const
    void*;
auto lyra_rt_any_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_any_value_cell_store(void* cell, const void* value) noexcept;
auto lyra_rt_any_value_cell_load(void* cell) noexcept -> void*;
void lyra_rt_any_value_cell_construct(void* storage);
void lyra_rt_any_value_cell_destroy(void* storage);
auto lyra_rt_any_shared_cell_make(void* out) -> void*;
void lyra_rt_any_designation_set(const void* designation, const void* value);
void lyra_rt_any_sampled_history_construct(void* storage);
auto lyra_rt_string_bit_identical(const void* lhs, const void* rhs) -> bool;
auto lyra_rt_real_bit_identical(const void* lhs, const void* rhs) -> bool;
auto lyra_rt_shortreal_bit_identical(const void* lhs, const void* rhs) -> bool;
auto lyra_rt_unmanagedref_bit_identical(const void* lhs, const void* rhs)
    -> bool;
auto lyra_rt_managedref_bit_identical(const void* lhs, const void* rhs) -> bool;
auto lyra_rt_string_has_unknown(const void* value) -> bool;
auto lyra_rt_real_has_unknown(const void* value) -> bool;
auto lyra_rt_shortreal_has_unknown(const void* value) -> bool;
auto lyra_rt_unmanagedref_has_unknown(const void* value) -> bool;
auto lyra_rt_managedref_has_unknown(const void* value) -> bool;
auto lyra_rt_managedref_bitstream_width(
    const void* value, const void* location, void* out) -> void*;
auto lyra_rt_managedref_count_bits(
    const void* value, const void* control_bits, const void* location,
    void* out) -> void*;

// LRM 6.24.3, 11.4.14: the stream a string makes, as a run of bits whose
// length is its own; the string a run holds exactly; and what a run is made of
// and taken apart into.
auto lyra_rt_string_to_bitvec(
    const void* value, const void* location, void* out) -> void*;
auto lyra_rt_string_from_bitvec(
    const void* run, const void* location, void* out) -> void*;
auto lyra_rt_bitvec_default(void* out) -> void*;
auto lyra_rt_bitvec_of(
    const void* bits, std::int64_t bits_width, bool bits_are_four_state,
    void* out) -> void*;
void lyra_rt_bitvec_extend(
    void* run, const void* bits, std::int64_t bits_width,
    bool bits_are_four_state);
void lyra_rt_bitvec_append(void* run, const void* part);
void lyra_rt_bitvec_insert_bits(void* run, std::int64_t at, const void* part);
auto lyra_rt_bitvec_reverse_blocks(
    const void* run, std::int64_t block, void* out) -> void*;
auto lyra_rt_bitvec_len(const void* run) noexcept -> std::int64_t;
auto lyra_rt_bitvec_extract_bits(
    const void* run, std::int64_t at, std::int64_t count, void* out) -> void*;
auto lyra_rt_bitvec_load(
    const void* run, std::int64_t at, std::int64_t out_width,
    bool out_is_four_state, void* out) -> void*;
auto lyra_rt_bitvec_resized(
    const void* run, std::int64_t length, void* out) noexcept -> void*;

// Builds one conversion's format specification, and the print item that pairs a
// value with it. Each field arrives as a machine integer, like every runtime
// scalar.
auto lyra_rt_format_spec_make(
    std::int64_t kind, std::int64_t field_width, std::int64_t precision,
    std::int64_t zero_pad, std::int64_t left_align, std::int64_t timeunit_power,
    void* out) -> void*;
auto lyra_rt_integral_print_item_make(
    const void* value, std::int64_t value_width, bool value_is_signed,
    bool value_is_four_state, const void* spec, void* out) -> void*;
auto lyra_rt_string_print_item_make(
    const void* value, const void* spec, void* out) -> void*;
// The stream of an unpacked array of bytes, which prints as its characters (LRM
// 21.2.1.7).
auto lyra_rt_bitvec_print_item_make(
    const void* value, const void* spec, void* out) -> void*;
// An index of a wildcard-indexed associative array (LRM 7.8.1).
auto lyra_rt_wildcard_index_print_item_make(
    const void* value, const void* spec, void* out) -> void*;
auto lyra_rt_unmanagedref_print_item_make(
    const void* value, const void* spec, void* out) -> void*;
auto lyra_rt_managedref_print_item_make(
    const void* value, const void* spec, void* out) -> void*;

// A format performed at run time (LRM 21.3.3), where the format string is not a
// literal and so no print item could be built for it at compile time: the text
// is parsed against the arguments as it is rendered. Each argument borrows the
// value it formats, which holds because both belong to the full-expression that
// performs the format. The hierarchical name a `%m` renders, the library and
// cell a `%l` renders and the time scale a `%t` is read against are facts of
// the call site, so they arrive as operands rather than being reached from
// here.
auto lyra_rt_format_runtime(
    const void* format, void* args, std::uint64_t args_count,
    const void* scope_path, const void* library_binding,
    const void* time_format, std::int64_t timeunit_power, const void* location,
    void* out) -> void*;
// The same, completing with the string the text makes (LRM 21.3.3, 6.16).
auto lyra_rt_format_runtime_as_string(
    const void* format, void* args, std::uint64_t args_count,
    const void* scope_path, const void* library_binding,
    const void* time_format, std::int64_t timeunit_power, const void* location,
    void* out) -> void*;
auto lyra_rt_integral_format_arg_make(
    const void* value, std::int64_t value_width, bool value_is_signed,
    bool value_is_four_state, void* out) -> void*;
auto lyra_rt_string_format_arg_make(const void* value, void* out) -> void*;
// The same operand, carrying the text LRM 21.2.1.6 renders it as -- composed
// where the type that decides it was still in hand, because a format string
// the program computes reaches no directive until it is parsed.
auto lyra_rt_patterned_format_arg_make(
    const void* value, std::int64_t value_width, bool value_is_signed,
    bool value_is_four_state, const void* pattern, void* out) -> void*;
// The operand `arg`, part of a net, carrying besides the text the strength
// conversion writes for it (LRM 21.2.1.4).
auto lyra_rt_net_format_arg_make(
    const void* arg, const void* strength, void* out) -> void*;
// An operand that reads only as that text, there being no other conversion the
// language defines for what it stands for.
auto lyra_rt_rendered_format_arg_make(const void* pattern, void* out) -> void*;
// An operand of characters, an unpacked array of bytes: the stream the string
// conversion prints beside the text LRM 21.2.1.6 renders it as.
auto lyra_rt_characters_format_arg_make(
    const void* run, const void* pattern, void* out) -> void*;
// An operand that is an unpacked structure or union %u and %z write: the
// integral value whose unformatted form is its members', whether a tagged
// union's tag let every member be read, and the text LRM 21.2.1.6 renders it
// as.
auto lyra_rt_record_format_arg_make(
    const void* value, std::int64_t value_width, bool value_is_signed,
    bool value_is_four_state, bool every_member_read, const void* pattern,
    void* out) -> void*;
// An empty argument, which every conversion writes as one space (LRM 21.2.1).
auto lyra_rt_empty_format_arg_make(void* out) -> void*;
auto lyra_rt_unmanagedref_format_arg_make(const void* value, void* out)
    -> void*;
auto lyra_rt_managedref_format_arg_make(const void* value, void* out) -> void*;

// The DPI-C boundary (LRM 35.5.6, Annex H.7.7, H.10). A packed value is
// written into the canonical groups at `dst` -- `bit` the value plane only,
// `logic` both -- wherever they lie: in the storage a call presents an
// argument to C in, or in a foreign caller's own storage an exported
// subroutine hands an argument back through (LRM 35.5.1.2). Reading a value
// back out of groups is an operation answering an integral value, stated
// among those.
void lyra_rt_write_canonical_bit_vec(
    void* dst, const void* sv, std::int64_t sv_width, bool sv_is_four_state);
void lyra_rt_write_canonical_logic_vec(
    void* dst, const void* sv, std::int64_t sv_width, bool sv_is_four_state);

// A 1-bit 4-state value's `svLogic` scalar encoding (Annex H.10.1.1), which
// crosses as the machine byte the C side declares rather than as a handle.
auto lyra_rt_to_sv_logic(
    const void* sv, std::int64_t sv_width, bool sv_is_four_state)
    -> std::uint8_t;

// The storage an open array is presented to C in for one call (Annex H.7,
// H.12), built clear: `ranges` is the left bound, the right one and the
// increment (LRM 20.7) of each unpacked dimension, outermost first, and each
// element is `element_size` bytes at `element_align`. It is `packed_width` bits
// in the state domain `four_state` names, none where its type has none, held as
// canonical groups where `canonical` says and as the C scalar of its type
// otherwise. The call site fills it at its first element, hands the foreign
// side the handle, and reads it back at the first element.
auto lyra_rt_dpi_open_array_make(
    void* ranges, std::uint64_t ranges_count, std::int64_t element_size,
    std::int64_t element_align, std::int64_t packed_width, bool four_state,
    bool canonical, void* out) -> void*;
void lyra_rt_dpi_open_array_append_subarray(
    void* array, std::int64_t dimension, std::int64_t count);
auto lyra_rt_dpi_open_array_allocate(void* array) -> void*;
auto lyra_rt_dpi_open_array_handle(void* array) -> void*;

// Binds `location` as the place whatever is reported is reported at where the
// code reporting it was handed none, until the scope built at `out` ends.
auto lyra_rt_source_location_scope_make(
    const void* location, void* out) noexcept -> void*;

// A write into the storage a wrapper stands for (LRM 11.5.1), opened in storage
// the writing body gives. The body designates the wrapper's contents within
// it, takes its steps from there, writes the parts it writes where they lie,
// and ends it once the write is over, which is when the wrapper learns what
// the write did. A write through a reference to a fixed-size unpacked array is
// told the array's type, which the elements the reference names do not state.
auto lyra_rt_string_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_bitvec_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_real_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_shortreal_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_unmanagedref_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_managedref_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_laidout_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_string_ref_open_for_write(void* reference, void* out) -> void*;
auto lyra_rt_real_ref_open_for_write(void* reference, void* out) -> void*;
auto lyra_rt_shortreal_ref_open_for_write(void* reference, void* out) -> void*;
auto lyra_rt_unmanagedref_ref_open_for_write(void* reference, void* out)
    -> void*;
auto lyra_rt_managedref_ref_open_for_write(void* reference, void* out) -> void*;
auto lyra_rt_laidout_ref_open_for_write(
    void* reference, const void* value_type, void* out) -> void*;
auto lyra_rt_laidout_unresolved_net_driver_open_for_write(
    void* driver, void* out) -> void*;
auto lyra_rt_string_unresolved_net_driver_open_for_write(
    void* driver, void* out) -> void*;
auto lyra_rt_real_unresolved_net_driver_open_for_write(void* driver, void* out)
    -> void*;
auto lyra_rt_shortreal_unresolved_net_driver_open_for_write(
    void* driver, void* out) -> void*;
auto lyra_rt_managedref_unresolved_net_driver_open_for_write(
    void* driver, void* out) -> void*;
// A net attaching, as the design is built, a driver of the whole of it that
// gives it the whole of a variable's cell, of another net, or of what an input
// port's reference names, of the net's own type, unchanged, which the run
// carries from there. A net resolving positions is handed the strengths the
// driver drives a 0 and a 1 at, and one no net type resolves none.
void lyra_rt_bit8_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit16_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit32_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit64_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit_wide_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic8_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic16_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic32_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic64_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic_wide_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_laidout_resolved_net_drive_from_cell(
    void* net, void* cell, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_string_unresolved_net_drive_from_cell(
    void* net, void* cell, const void* location);
void lyra_rt_real_unresolved_net_drive_from_cell(
    void* net, void* cell, const void* location);
void lyra_rt_shortreal_unresolved_net_drive_from_cell(
    void* net, void* cell, const void* location);
void lyra_rt_managedref_unresolved_net_drive_from_cell(
    void* net, void* cell, const void* location);
void lyra_rt_laidout_unresolved_net_drive_from_cell(
    void* net, void* cell, const void* location);
void lyra_rt_bit8_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit16_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit32_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit64_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit_wide_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic8_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic16_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic32_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic64_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic_wide_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_laidout_resolved_net_drive_from_resolved_net(
    void* net, void* source, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_string_unresolved_net_drive_from_unresolved_net(
    void* net, void* source, const void* location);
void lyra_rt_real_unresolved_net_drive_from_unresolved_net(
    void* net, void* source, const void* location);
void lyra_rt_shortreal_unresolved_net_drive_from_unresolved_net(
    void* net, void* source, const void* location);
void lyra_rt_managedref_unresolved_net_drive_from_unresolved_net(
    void* net, void* source, const void* location);
void lyra_rt_laidout_unresolved_net_drive_from_unresolved_net(
    void* net, void* source, const void* location);
void lyra_rt_bit8_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit16_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit32_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit64_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_bit_wide_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic8_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic16_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic32_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic64_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_logic_wide_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_laidout_resolved_net_drive_from_ref(
    void* net, void* reference, std::int64_t strength0, std::int64_t strength1,
    const void* location);
void lyra_rt_string_unresolved_net_drive_from_ref(
    void* net, void* reference, const void* location);
void lyra_rt_real_unresolved_net_drive_from_ref(
    void* net, void* reference, const void* location);
void lyra_rt_shortreal_unresolved_net_drive_from_ref(
    void* net, void* reference, const void* location);
void lyra_rt_managedref_unresolved_net_drive_from_ref(
    void* net, void* reference, const void* location);
void lyra_rt_laidout_unresolved_net_drive_from_ref(
    void* net, void* reference, const void* location);
// The same of a variable a continuous assignment drives, named by the member
// that stands for it, given the whole of a variable's cell, of a net, or of
// what another such member names, of its own type, unchanged.
void lyra_rt_bit8_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_bit16_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_bit32_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_bit64_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_bit_wide_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_logic8_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_logic16_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_logic32_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_logic64_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_logic_wide_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_real_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_shortreal_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_string_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_managedref_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_laidout_ref_drive_from_cell(
    void* member, void* cell, const void* location);
void lyra_rt_bit8_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_bit16_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_bit32_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_bit64_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_bit_wide_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_logic8_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_logic16_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_logic32_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_logic64_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_logic_wide_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_laidout_ref_drive_from_resolved_net(
    void* member, void* source, const void* location);
void lyra_rt_real_ref_drive_from_unresolved_net(
    void* member, void* source, const void* location);
void lyra_rt_shortreal_ref_drive_from_unresolved_net(
    void* member, void* source, const void* location);
void lyra_rt_string_ref_drive_from_unresolved_net(
    void* member, void* source, const void* location);
void lyra_rt_managedref_ref_drive_from_unresolved_net(
    void* member, void* source, const void* location);
void lyra_rt_laidout_ref_drive_from_unresolved_net(
    void* member, void* source, const void* location);
void lyra_rt_bit8_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_bit16_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_bit32_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_bit64_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_bit_wide_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_logic8_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_logic16_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_logic32_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_logic64_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_logic_wide_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_real_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_shortreal_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_string_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_managedref_ref_drive_from_ref(
    void* member, void* reference, const void* location);
void lyra_rt_laidout_ref_drive_from_ref(
    void* member, void* reference, const void* location);
// Where occurrences at the storage a capability wrapper stands for are
// reported, which a wait enrols on and an access report names, as the word a
// watched place crosses in: a variable's cell answers itself; a reference what
// a write through it is told to, by the member it was bound into where it was
// (LRM 13.5.2, 23.3.3, 10.6.2), and null for storage nothing is told about; a
// net the member it shows its value through. One per wrapper and value
// representation, as every access through a wrapper is.
auto lyra_rt_bit8_cell_reports_to(void* cell) -> void*;
auto lyra_rt_bit16_cell_reports_to(void* cell) -> void*;
auto lyra_rt_bit32_cell_reports_to(void* cell) -> void*;
auto lyra_rt_bit64_cell_reports_to(void* cell) -> void*;
auto lyra_rt_bit_wide_cell_reports_to(void* cell) -> void*;
auto lyra_rt_logic8_cell_reports_to(void* cell) -> void*;
auto lyra_rt_logic16_cell_reports_to(void* cell) -> void*;
auto lyra_rt_logic32_cell_reports_to(void* cell) -> void*;
auto lyra_rt_logic64_cell_reports_to(void* cell) -> void*;
auto lyra_rt_logic_wide_cell_reports_to(void* cell) -> void*;
auto lyra_rt_string_cell_reports_to(void* cell) -> void*;
auto lyra_rt_real_cell_reports_to(void* cell) -> void*;
auto lyra_rt_shortreal_cell_reports_to(void* cell) -> void*;
auto lyra_rt_unmanagedref_cell_reports_to(void* cell) -> void*;
auto lyra_rt_managedref_cell_reports_to(void* cell) -> void*;
auto lyra_rt_laidout_cell_reports_to(void* cell) -> void*;
auto lyra_rt_any_cell_reports_to(void* cell) -> void*;
auto lyra_rt_bit8_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_bit16_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_bit32_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_bit64_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_bit_wide_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_logic8_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_logic16_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_logic32_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_logic64_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_logic_wide_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_string_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_real_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_shortreal_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_unmanagedref_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_managedref_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_laidout_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_any_ref_reports_to(const void* reference) -> void*;
auto lyra_rt_bit8_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_bit16_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_bit32_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_bit64_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_bit_wide_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_logic8_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_logic16_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_logic32_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_logic64_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_logic_wide_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_string_unresolved_net_reports_to(void* net) -> void*;
auto lyra_rt_real_unresolved_net_reports_to(void* net) -> void*;
auto lyra_rt_shortreal_unresolved_net_reports_to(void* net) -> void*;
auto lyra_rt_managedref_unresolved_net_reports_to(void* net) -> void*;
auto lyra_rt_laidout_resolved_net_reports_to(void* net) -> void*;
auto lyra_rt_laidout_unresolved_net_reports_to(void* net) -> void*;
// A reference to what a net shows, built in `out`: the member it shows it
// through.
auto lyra_rt_bit8_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_bit16_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_bit32_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_bit64_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_bit_wide_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_logic8_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_logic16_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_logic32_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_logic64_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_logic_wide_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_laidout_resolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_string_unresolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_real_unresolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_shortreal_unresolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_managedref_unresolved_net_refer(void* net, void* out) -> void*;
auto lyra_rt_laidout_unresolved_net_refer(void* net, void* out) -> void*;
// The whole of what a write in progress was opened on, designated within it and
// built in `out`.
auto lyra_rt_designate_whole(void* write, void* out) -> void*;
// A step within a write in progress, taken on a place designated within it and
// answering with the part it reaches, designated within the same write, built
// in `out`. An element step tells the write what forming the element did (LRM
// 7.8.7, 7.10.1, 7.4.5); a component is formed by nothing. An array laid out
// by its type states nothing of what its elements are, so a step into one is
// told the array's type, each kind its own: a fixed-size one's, a dynamic
// one's and a queue's, the last two finding the element by their type's own
// body, a queue's appending one where the position is one past its last (LRM
// 7.10.1) and told where the write was written.
auto lyra_rt_laidout_designate_element(
    const void* designation, const void* position, const void* array_type,
    void* out) -> void*;
auto lyra_rt_laidout_dynamic_array_designate_element(
    const void* designation, const void* position, const void* array_type,
    void* out) -> void*;
auto lyra_rt_laidout_queue_designate_element(
    const void* designation, const void* position, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_assoc_designate_element(
    const void* designation, const void* index, const void* location,
    const void* array_type, void* out) -> void*;
auto lyra_rt_laidout_designate_component(
    const void* designation, std::int64_t index, const void* tuple_type,
    void* out) -> void*;
// A member of the union a write designates (LRM 7.3), laid out by
// `union_type`. Every member lies at the union's own start, so the part is
// where the union lies whichever member it is, and it takes no position; no
// step of a path stands for one, so the path the write reports stops at the
// union, which is the part an interval keeps the original of.
auto lyra_rt_laidout_designate_member(
    const void* designation, const void* union_type, void* out) -> void*;
// Where a write in progress lands to change the part a designation names, or to
// read it before that, other than by giving it a value: the write keeps the
// part's value from before where anything will ask whether the write changed
// what it was opened on (LRM 4.3). Answers with where the part lies, which is
// what is then read or written. A value laid out by its type is kept by that
// type, which the landing is told.
auto lyra_rt_string_land(const void* designation) noexcept -> void*;
auto lyra_rt_laidout_land(
    const void* designation, const void* value_type) noexcept -> void*;
// Where the part a write designates lies, of `value_type`, a run of whose
// `count` elements from the position at `first` is then written. What that
// write may change is kept first: the whole of a value whose size changes,
// since the write may move its elements, and of a fixed-size array each
// element the run reaches (LRM 7.6, 7.10.1). Then the write told the positions
// that run write changed, from the first at `begin` to one past the last at
// `end`, the same position twice where none changed.
auto lyra_rt_laidout_designated(
    const void* designation, const void* first, std::int64_t count,
    const void* value_type) noexcept -> void*;
void lyra_rt_laidout_moved(
    const void* designation, const void* begin, const void* end) noexcept;
// The part a write in progress designates given a value, which whoever waits on
// what the write was opened on is told of where the part did not hold it
// already (LRM 4.3).
void lyra_rt_string_designation_set(const void* designation, const void* value);
void lyra_rt_bitvec_designation_set(const void* designation, const void* value);
void lyra_rt_real_designation_set(const void* designation, const void* value);
void lyra_rt_shortreal_designation_set(
    const void* designation, const void* value);
void lyra_rt_unmanagedref_designation_set(
    const void* designation, const void* value);
void lyra_rt_laidout_designation_set(
    const void* designation, const void* value, const void* value_type);
void lyra_rt_managedref_designation_set(
    const void* designation, const void* value);

// A value written into storage that already holds one of its domain -- an
// element, a member, the contents a write opened -- which takes it where it
// lies rather than being replaced by a new object (LRM 7.6).
void lyra_rt_string_assign(void* storage, const void* value);
void lyra_rt_bitvec_assign(void* storage, const void* value);
void lyra_rt_managedref_assign(void* storage, const void* value);
void lyra_rt_weak_reference_assign(void* storage, const void* value);

// LRM 7.4.5: what an index naming no element of an array answers, which is a
// fact of the array's element type alone: a read returns the type's default
// (Table 7-1), where it lies, and a write lands in storage no read reaches.
auto lyra_rt_element_default(const void* element_type) noexcept -> const void*;
auto lyra_rt_discarded_write(const void* element_type) noexcept -> void*;

// Ending an object a generated body built in its own storage, and the two ways
// a value reaches further storage: a copy of one the body only reads, and a
// relocation of one it owns into storage that takes it over -- a slot of its
// own, or what its caller gave for its answer. The storage a relocation leaves
// is owed nothing, so the body ends nothing there. An object whose storage
// going away is the whole of its end has none of these entries, since the body
// copies and moves its bytes.
void lyra_rt_string_destroy(void* object);
void lyra_rt_bitvec_destroy(void* object);
void lyra_rt_byte_string_destroy(void* object);
void lyra_rt_managedref_destroy(void* object);
void lyra_rt_hierarchy_segment_destroy(void* object);
void lyra_rt_trigger_destroy(void* object);
void lyra_rt_observation_destroy(void* object);
void lyra_rt_access_report_destroy(void* object);
void lyra_rt_delay_wait_destroy(void* object);
void lyra_rt_named_region_wait_destroy(void* object);
void lyra_rt_join_wait_destroy(void* object);
void lyra_rt_wait_fork_wait_destroy(void* object);
void lyra_rt_standing_wait_destroy(void* object);
void lyra_rt_standing_condition_wait_destroy(void* object);
void lyra_rt_per_interval_wait_destroy(void* object);
void lyra_rt_continuous_wait_destroy(void* object);
void lyra_rt_recollecting_event_wait_destroy(void* object);
void lyra_rt_recollecting_condition_wait_destroy(void* object);
void lyra_rt_event_order_wait_destroy(void* object);
void lyra_rt_process_termination_wait_destroy(void* object);
void lyra_rt_foreign_task_call_wait_destroy(void* object);
void lyra_rt_property_evaluation_wait_destroy(void* object);
void lyra_rt_dpi_open_array_destroy(void* object);
void lyra_rt_memory_words_destroy(void* object);
void lyra_rt_source_location_scope_destroy(void* object);
void lyra_rt_cancellable_call_destroy(void* object);
void lyra_rt_channel_cancellation_destroy(void* object);
void lyra_rt_shared_pointer_destroy(void* object);
void lyra_rt_weak_reference_destroy(void* object);
void lyra_rt_open_write_destroy(void* object);
void lyra_rt_object_write_destroy(void* object);
void lyra_rt_leased_reference_destroy(void* object);
auto lyra_rt_string_copy(const void* value, void* out) -> void*;
auto lyra_rt_bitvec_copy(const void* value, void* out) -> void*;
auto lyra_rt_byte_string_copy(const void* value, void* out) -> void*;
auto lyra_rt_managedref_copy(const void* value, void* out) -> void*;
auto lyra_rt_shared_pointer_copy(const void* value, void* out) -> void*;
auto lyra_rt_leased_reference_copy(const void* value, void* out) -> void*;
auto lyra_rt_hierarchy_segment_copy(const void* value, void* out) -> void*;
auto lyra_rt_trigger_copy(const void* value, void* out) -> void*;
auto lyra_rt_observation_copy(const void* value, void* out) -> void*;
auto lyra_rt_dpi_open_array_copy(const void* value, void* out) -> void*;
auto lyra_rt_channel_cancellation_copy(const void* value, void* out) -> void*;
auto lyra_rt_weak_reference_copy(const void* value, void* out) -> void*;
auto lyra_rt_string_relocate(void* value, void* out) -> void*;
auto lyra_rt_bitvec_relocate(void* value, void* out) -> void*;
auto lyra_rt_byte_string_relocate(void* value, void* out) -> void*;
auto lyra_rt_managedref_relocate(void* value, void* out) -> void*;
auto lyra_rt_shared_pointer_relocate(void* value, void* out) -> void*;
auto lyra_rt_hierarchy_segment_relocate(void* value, void* out) -> void*;
auto lyra_rt_trigger_relocate(void* value, void* out) -> void*;
auto lyra_rt_observation_relocate(void* value, void* out) -> void*;
auto lyra_rt_access_report_relocate(void* value, void* out) -> void*;
auto lyra_rt_dpi_open_array_relocate(void* value, void* out) -> void*;
auto lyra_rt_channel_cancellation_relocate(void* value, void* out) -> void*;
auto lyra_rt_weak_reference_relocate(void* value, void* out) -> void*;

// One member's storage, built in place where its owner was laid out and ended
// there: `lyra_rt_<domain>_<kind>_construct` / `_destroy` for storage over a
// value domain, `lyra_rt_<kind>_construct` / `_destroy` for storage of a kind
// naming no domain. A value held inline is built by copying the value in, so
// it has no entry here; a counted hold on a cell and a channel's cancellation
// view end through their own entries, and a borrowed handle, a reference and a
// driver have nothing to end. A driver is copied as its bytes, so it is built
// here unattached and has no other entry of the kind.
void lyra_rt_borrowed_handle_construct(void* storage);
void lyra_rt_ref_construct(void* storage);
void lyra_rt_any_reference_construct(void* storage);
void lyra_rt_part_net_driver_construct(void* storage);
void lyra_rt_whole_net_driver_construct(void* storage);
void lyra_rt_three_state_net_driver_construct(void* storage);
void lyra_rt_unresolved_net_driver_construct(void* storage);
void lyra_rt_weak_reference_construct(void* storage);
void lyra_rt_string_cell_construct(void* storage);
void lyra_rt_bitvec_cell_construct(void* storage);
void lyra_rt_real_cell_construct(void* storage);
void lyra_rt_shortreal_cell_construct(void* storage);
void lyra_rt_unmanagedref_cell_construct(void* storage);
void lyra_rt_laidout_cell_construct(const void* held_type, void* storage);
void lyra_rt_managedref_cell_construct(void* storage);
void lyra_rt_string_value_cell_construct(void* storage);
void lyra_rt_bitvec_value_cell_construct(void* storage);
void lyra_rt_real_value_cell_construct(void* storage);
void lyra_rt_shortreal_value_cell_construct(void* storage);
void lyra_rt_unmanagedref_value_cell_construct(void* storage);
void lyra_rt_laidout_value_cell_construct(const void* held_type, void* storage);
void lyra_rt_managedref_value_cell_construct(void* storage);
void lyra_rt_laidout_resolved_net_construct(
    const void* held_type, const void* held_net_witnesses, void* storage);
void lyra_rt_laidout_unresolved_net_construct(
    const void* held_type, void* storage);
void lyra_rt_string_unresolved_net_construct(void* storage);
void lyra_rt_real_unresolved_net_construct(void* storage);
void lyra_rt_shortreal_unresolved_net_construct(void* storage);
void lyra_rt_managedref_unresolved_net_construct(void* storage);
void lyra_rt_string_sampled_history_construct(void* storage);
void lyra_rt_real_sampled_history_construct(void* storage);
void lyra_rt_shortreal_sampled_history_construct(void* storage);
void lyra_rt_unmanagedref_sampled_history_construct(void* storage);
void lyra_rt_laidout_sampled_history_construct(void* storage);
void lyra_rt_managedref_sampled_history_construct(void* storage);
void lyra_rt_cancellation_target_construct(void* storage);
void lyra_rt_cancellable_body_construct(void* storage);
void lyra_rt_cancellable_activation_construct(void* storage);
void lyra_rt_evaluation_table_construct(void* storage);
void lyra_rt_assertion_control_construct(void* storage);
void lyra_rt_timer_construct(void* storage);
void lyra_rt_sampled_histories_construct(void* storage);
void lyra_rt_loop_blocks_construct(void* storage);
void lyra_rt_channel_cancellation_construct(void* storage);
void lyra_rt_no_thread_context_construct(void* storage);
void lyra_rt_shared_pointer_construct(void* storage);
void lyra_rt_string_cell_destroy(void* storage);
void lyra_rt_bitvec_cell_destroy(void* storage);
void lyra_rt_real_cell_destroy(void* storage);
void lyra_rt_shortreal_cell_destroy(void* storage);
void lyra_rt_unmanagedref_cell_destroy(void* storage);
void lyra_rt_laidout_cell_destroy(void* storage);
void lyra_rt_managedref_cell_destroy(void* storage);
void lyra_rt_string_value_cell_destroy(void* storage);
void lyra_rt_bitvec_value_cell_destroy(void* storage);
void lyra_rt_laidout_value_cell_destroy(void* storage);
void lyra_rt_managedref_value_cell_destroy(void* storage);
void lyra_rt_laidout_resolved_net_destroy(void* storage);
void lyra_rt_laidout_unresolved_net_destroy(void* storage);
void lyra_rt_string_unresolved_net_destroy(void* storage);
void lyra_rt_real_unresolved_net_destroy(void* storage);
void lyra_rt_shortreal_unresolved_net_destroy(void* storage);
void lyra_rt_managedref_unresolved_net_destroy(void* storage);
void lyra_rt_string_sampled_history_destroy(void* storage);
void lyra_rt_real_sampled_history_destroy(void* storage);
void lyra_rt_shortreal_sampled_history_destroy(void* storage);
void lyra_rt_unmanagedref_sampled_history_destroy(void* storage);
void lyra_rt_laidout_sampled_history_destroy(void* storage);
void lyra_rt_managedref_sampled_history_destroy(void* storage);
void lyra_rt_cancellation_target_destroy(void* storage);
void lyra_rt_cancellable_body_destroy(void* storage);
void lyra_rt_cancellable_activation_destroy(void* storage);
void lyra_rt_evaluation_table_destroy(void* storage);
void lyra_rt_assertion_control_destroy(void* storage);
void lyra_rt_timer_destroy(void* storage);
void lyra_rt_sampled_histories_destroy(void* storage);
void lyra_rt_loop_blocks_destroy(void* storage);

// The holders over each layout an integral value no wider than a word has: the
// storage unit one plane takes -- 8, 16, 32 or 64 bits -- and whether an
// unknown plane follows it. `bit` names the layouts of two-state types and
// `logic` those of four-state ones. What holds a value stores it, copies it,
// compares its bits for a change and folds one net contribution into another,
// and none of that reads how many of the unit's bits the type declares or how
// they are read as a number: every position above the width is clear in both
// planes. So one holder serves every integral type of a layout, and a value
// crosses to it and back as its own bytes.
//
// Each entry is the one of the same name over any other domain. A read of what
// a cell, a net or a member's own storage holds has no entry: the value lies in
// the holder at an offset the library states, and is read there.
//
// Two things a holder cannot read off a value's bytes are arguments instead.
// A net is built told how many positions its declared type has, since the net
// resolves that many and the layout only has room for them; its install fills
// them from the scalar the net type states. A write into some bits of a
// designated value is told the declared width, which bounds the bits it may
// reach (LRM 11.5.1), the parts the bits are reached through and where they
// start, each as a value of the type positions are computed in, and how many
// bits it writes and whether they hold x or z; it takes the bits themselves,
// writes them where they lie, and tells the write which of the bits it
// reached moved.
//
// Every layout has a net and a driver, since an input port written with no
// port kind is a net of whatever integral type it is written with (LRM
// 23.2.2.3). The net joined to may be of any integral domain, the positions
// two nets share being held one way whatever type either gives its own value.
void lyra_rt_bit8_cell_construct(void* storage);
void lyra_rt_bit8_cell_destroy(void* storage);
void lyra_rt_bit8_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_bit8_cell_set(void* cell, const void* value);
void lyra_rt_bit8_cell_arm_sampling(void* cell);
auto lyra_rt_bit8_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_bit8_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit8_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit8_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit8_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit8_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_bit8_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit8_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_bit8_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_bit8_shared_cell_make(void* out) -> void*;
auto lyra_rt_bit8_ref_get(void* reference) -> const void*;
void lyra_rt_bit8_ref_set(void* reference, const void* value);
void lyra_rt_bit8_ref_arm_sampling(void* reference);
auto lyra_rt_bit8_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_bit8_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_bit8_value_cell_construct(void* storage);
void lyra_rt_bit8_sampled_history_construct(void* storage);
void lyra_rt_bit8_sampled_history_destroy(void* storage);
void lyra_rt_bit8_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_bit8_sampled_history_push(void* history, const void* value);
auto lyra_rt_bit8_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_bit8_land(const void* designation) noexcept -> void*;
void lyra_rt_bit8_designation_set(const void* designation, const void* value);
void lyra_rt_bit8_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_bit8_resolved_net_destroy(void* storage);
void lyra_rt_bit8_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit8_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit8_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit8_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_bit8_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit8_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit8_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_bit8_resolved_net_arm_sampling(void* net);
auto lyra_rt_bit8_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_bit8_part_net_driver_set(void* driver, const void* value);
void lyra_rt_bit8_whole_net_driver_set(void* driver, const void* value);

void lyra_rt_bit16_cell_construct(void* storage);
void lyra_rt_bit16_cell_destroy(void* storage);
void lyra_rt_bit16_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_bit16_cell_set(void* cell, const void* value);
void lyra_rt_bit16_cell_arm_sampling(void* cell);
auto lyra_rt_bit16_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_bit16_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit16_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit16_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit16_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit16_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_bit16_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit16_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_bit16_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_bit16_shared_cell_make(void* out) -> void*;
auto lyra_rt_bit16_ref_get(void* reference) -> const void*;
void lyra_rt_bit16_ref_set(void* reference, const void* value);
void lyra_rt_bit16_ref_arm_sampling(void* reference);
auto lyra_rt_bit16_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_bit16_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_bit16_value_cell_construct(void* storage);
void lyra_rt_bit16_sampled_history_construct(void* storage);
void lyra_rt_bit16_sampled_history_destroy(void* storage);
void lyra_rt_bit16_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_bit16_sampled_history_push(void* history, const void* value);
auto lyra_rt_bit16_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_bit16_land(const void* designation) noexcept -> void*;
void lyra_rt_bit16_designation_set(const void* designation, const void* value);
void lyra_rt_bit16_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_bit16_resolved_net_destroy(void* storage);
void lyra_rt_bit16_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit16_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit16_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit16_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_bit16_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit16_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit16_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_bit16_resolved_net_arm_sampling(void* net);
auto lyra_rt_bit16_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_bit16_part_net_driver_set(void* driver, const void* value);
void lyra_rt_bit16_whole_net_driver_set(void* driver, const void* value);

void lyra_rt_bit32_cell_construct(void* storage);
void lyra_rt_bit32_cell_destroy(void* storage);
void lyra_rt_bit32_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_bit32_cell_set(void* cell, const void* value);
void lyra_rt_bit32_cell_arm_sampling(void* cell);
auto lyra_rt_bit32_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_bit32_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit32_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit32_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit32_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit32_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_bit32_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit32_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_bit32_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_bit32_shared_cell_make(void* out) -> void*;
auto lyra_rt_bit32_ref_get(void* reference) -> const void*;
void lyra_rt_bit32_ref_set(void* reference, const void* value);
void lyra_rt_bit32_ref_arm_sampling(void* reference);
auto lyra_rt_bit32_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_bit32_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_bit32_value_cell_construct(void* storage);
void lyra_rt_bit32_sampled_history_construct(void* storage);
void lyra_rt_bit32_sampled_history_destroy(void* storage);
void lyra_rt_bit32_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_bit32_sampled_history_push(void* history, const void* value);
auto lyra_rt_bit32_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_bit32_land(const void* designation) noexcept -> void*;
void lyra_rt_bit32_designation_set(const void* designation, const void* value);
void lyra_rt_bit32_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_bit32_resolved_net_destroy(void* storage);
void lyra_rt_bit32_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit32_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit32_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit32_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_bit32_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit32_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit32_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_bit32_resolved_net_arm_sampling(void* net);
auto lyra_rt_bit32_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_bit32_part_net_driver_set(void* driver, const void* value);
void lyra_rt_bit32_whole_net_driver_set(void* driver, const void* value);

void lyra_rt_bit64_cell_construct(void* storage);
void lyra_rt_bit64_cell_destroy(void* storage);
void lyra_rt_bit64_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_bit64_cell_set(void* cell, const void* value);
void lyra_rt_bit64_cell_arm_sampling(void* cell);
auto lyra_rt_bit64_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_bit64_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit64_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit64_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit64_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit64_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_bit64_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit64_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_bit64_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_bit64_shared_cell_make(void* out) -> void*;
auto lyra_rt_bit64_ref_get(void* reference) -> const void*;
void lyra_rt_bit64_ref_set(void* reference, const void* value);
void lyra_rt_bit64_ref_arm_sampling(void* reference);
auto lyra_rt_bit64_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_bit64_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_bit64_value_cell_construct(void* storage);
void lyra_rt_bit64_sampled_history_construct(void* storage);
void lyra_rt_bit64_sampled_history_destroy(void* storage);
void lyra_rt_bit64_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_bit64_sampled_history_push(void* history, const void* value);
auto lyra_rt_bit64_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_bit64_land(const void* designation) noexcept -> void*;
void lyra_rt_bit64_designation_set(const void* designation, const void* value);
void lyra_rt_bit64_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_bit64_resolved_net_destroy(void* storage);
void lyra_rt_bit64_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit64_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit64_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit64_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_bit64_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit64_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit64_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_bit64_resolved_net_arm_sampling(void* net);
auto lyra_rt_bit64_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_bit64_part_net_driver_set(void* driver, const void* value);
void lyra_rt_bit64_whole_net_driver_set(void* driver, const void* value);

void lyra_rt_logic8_cell_construct(void* storage);
void lyra_rt_logic8_cell_destroy(void* storage);
void lyra_rt_logic8_cell_initialize(void* cell, const void* prototype) noexcept;
void lyra_rt_logic8_cell_set(void* cell, const void* value);
void lyra_rt_logic8_cell_arm_sampling(void* cell);
auto lyra_rt_logic8_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_logic8_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic8_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic8_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic8_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic8_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_logic8_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic8_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_logic8_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_logic8_shared_cell_make(void* out) -> void*;
auto lyra_rt_logic8_ref_get(void* reference) -> const void*;
void lyra_rt_logic8_ref_set(void* reference, const void* value);
void lyra_rt_logic8_ref_arm_sampling(void* reference);
auto lyra_rt_logic8_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_logic8_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_logic8_value_cell_construct(void* storage);
void lyra_rt_logic8_sampled_history_construct(void* storage);
void lyra_rt_logic8_sampled_history_destroy(void* storage);
void lyra_rt_logic8_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_logic8_sampled_history_push(void* history, const void* value);
auto lyra_rt_logic8_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_logic8_land(const void* designation) noexcept -> void*;
void lyra_rt_logic8_designation_set(const void* designation, const void* value);
void lyra_rt_logic8_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_logic8_resolved_net_destroy(void* storage);
void lyra_rt_logic8_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic8_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic8_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic8_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_logic8_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic8_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic8_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_logic8_resolved_net_arm_sampling(void* net);
auto lyra_rt_logic8_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_logic8_part_net_driver_set(void* driver, const void* value);
void lyra_rt_logic8_whole_net_driver_set(void* driver, const void* value);
void lyra_rt_logic8_three_state_net_driver_set_with_enable(
    void* driver, const void* value, const void* enable);

void lyra_rt_logic16_cell_construct(void* storage);
void lyra_rt_logic16_cell_destroy(void* storage);
void lyra_rt_logic16_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_logic16_cell_set(void* cell, const void* value);
void lyra_rt_logic16_cell_arm_sampling(void* cell);
auto lyra_rt_logic16_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_logic16_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic16_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic16_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic16_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic16_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_logic16_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic16_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_logic16_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_logic16_shared_cell_make(void* out) -> void*;
auto lyra_rt_logic16_ref_get(void* reference) -> const void*;
void lyra_rt_logic16_ref_set(void* reference, const void* value);
void lyra_rt_logic16_ref_arm_sampling(void* reference);
auto lyra_rt_logic16_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_logic16_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_logic16_value_cell_construct(void* storage);
void lyra_rt_logic16_sampled_history_construct(void* storage);
void lyra_rt_logic16_sampled_history_destroy(void* storage);
void lyra_rt_logic16_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_logic16_sampled_history_push(void* history, const void* value);
auto lyra_rt_logic16_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_logic16_land(const void* designation) noexcept -> void*;
void lyra_rt_logic16_designation_set(
    const void* designation, const void* value);
void lyra_rt_logic16_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_logic16_resolved_net_destroy(void* storage);
void lyra_rt_logic16_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic16_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic16_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic16_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_logic16_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic16_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic16_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_logic16_resolved_net_arm_sampling(void* net);
auto lyra_rt_logic16_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_logic16_part_net_driver_set(void* driver, const void* value);
void lyra_rt_logic16_whole_net_driver_set(void* driver, const void* value);
void lyra_rt_logic16_three_state_net_driver_set_with_enable(
    void* driver, const void* value, const void* enable);

void lyra_rt_logic32_cell_construct(void* storage);
void lyra_rt_logic32_cell_destroy(void* storage);
void lyra_rt_logic32_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_logic32_cell_set(void* cell, const void* value);
void lyra_rt_logic32_cell_arm_sampling(void* cell);
auto lyra_rt_logic32_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_logic32_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic32_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic32_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic32_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic32_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_logic32_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic32_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_logic32_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_logic32_shared_cell_make(void* out) -> void*;
auto lyra_rt_logic32_ref_get(void* reference) -> const void*;
void lyra_rt_logic32_ref_set(void* reference, const void* value);
void lyra_rt_logic32_ref_arm_sampling(void* reference);
auto lyra_rt_logic32_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_logic32_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_logic32_value_cell_construct(void* storage);
void lyra_rt_logic32_sampled_history_construct(void* storage);
void lyra_rt_logic32_sampled_history_destroy(void* storage);
void lyra_rt_logic32_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_logic32_sampled_history_push(void* history, const void* value);
auto lyra_rt_logic32_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_logic32_land(const void* designation) noexcept -> void*;
void lyra_rt_logic32_designation_set(
    const void* designation, const void* value);
void lyra_rt_logic32_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_logic32_resolved_net_destroy(void* storage);
void lyra_rt_logic32_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic32_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic32_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic32_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_logic32_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic32_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic32_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_logic32_resolved_net_arm_sampling(void* net);
auto lyra_rt_logic32_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_logic32_part_net_driver_set(void* driver, const void* value);
void lyra_rt_logic32_whole_net_driver_set(void* driver, const void* value);
void lyra_rt_logic32_three_state_net_driver_set_with_enable(
    void* driver, const void* value, const void* enable);

void lyra_rt_logic64_cell_construct(void* storage);
void lyra_rt_logic64_cell_destroy(void* storage);
void lyra_rt_logic64_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_logic64_cell_set(void* cell, const void* value);
void lyra_rt_logic64_cell_arm_sampling(void* cell);
auto lyra_rt_logic64_cell_sampled_get(void* cell, const void* location) -> const
    void*;
auto lyra_rt_logic64_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic64_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic64_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic64_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic64_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_logic64_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic64_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_logic64_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_logic64_shared_cell_make(void* out) -> void*;
auto lyra_rt_logic64_ref_get(void* reference) -> const void*;
void lyra_rt_logic64_ref_set(void* reference, const void* value);
void lyra_rt_logic64_ref_arm_sampling(void* reference);
auto lyra_rt_logic64_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_logic64_ref_open_for_write(void* reference, void* out) -> void*;
void lyra_rt_logic64_value_cell_construct(void* storage);
void lyra_rt_logic64_sampled_history_construct(void* storage);
void lyra_rt_logic64_sampled_history_destroy(void* storage);
void lyra_rt_logic64_sampled_history_install(
    void* history, const void* default_value, std::int64_t depth);
void lyra_rt_logic64_sampled_history_push(void* history, const void* value);
auto lyra_rt_logic64_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_logic64_land(const void* designation) noexcept -> void*;
void lyra_rt_logic64_designation_set(
    const void* designation, const void* value);
void lyra_rt_logic64_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_logic64_resolved_net_destroy(void* storage);
void lyra_rt_logic64_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic64_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic64_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic64_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_logic64_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic64_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic64_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_logic64_resolved_net_arm_sampling(void* net);
auto lyra_rt_logic64_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_logic64_part_net_driver_set(void* driver, const void* value);
void lyra_rt_logic64_whole_net_driver_set(void* driver, const void* value);
void lyra_rt_logic64_three_state_net_driver_set_with_enable(
    void* driver, const void* value, const void* enable);

// The holders over an integral value wider than a word, which is the words of
// its planes: `bit_wide` where it has a value plane alone and `logic_wide`
// where an unknown plane follows it. How many words that is follows from the
// value's width, which no holder was compiled knowing, so each is told it once:
// a cell, a net and a value cell where it is built, since each keeps the words
// at its tail and so has their place from then on, and a history's `install`
// beside what it already takes. Every entry after that takes the bytes of a
// value that wide and nothing else, compares them with the words the holder
// has to know whether a write changed anything, and takes them there.
//
// A reference and a designation hold nothing: each names bytes lying in
// something else -- a cell, a component of a structure, an element of a
// container -- so an access through one that copies or compares the value is
// told how wide it is, after the reference or the designation. A change such
// an access reports names bit positions of that width. A driver holds nothing
// of its value either, naming only which contribution of a net it gives, so a
// value given through one of part of a net is told how wide it is, after the
// driver. One of a whole net gives a value of the net's own type, which the net
// was built knowing, so it is told nothing.
//
// What a cell, a net and a value cell hold is read where the words lie, through
// the address each keeps at an offset the library states, so none has an entry
// reading it; a reference is read through `get`, and a driver is only given to.
// Each other entry is the one of the same name over a layout no wider than a
// word.
void lyra_rt_bit_wide_cell_construct(std::int64_t width, void* storage);
void lyra_rt_bit_wide_cell_destroy(void* storage);
void lyra_rt_bit_wide_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_bit_wide_cell_set(void* cell, const void* value);
void lyra_rt_bit_wide_cell_arm_sampling(void* cell);
auto lyra_rt_bit_wide_cell_sampled_get(void* cell, const void* location)
    -> const void*;
auto lyra_rt_bit_wide_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit_wide_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit_wide_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit_wide_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit_wide_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_bit_wide_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_bit_wide_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_bit_wide_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_bit_wide_shared_cell_make(std::int64_t width, void* out) -> void*;
auto lyra_rt_bit_wide_ref_get(void* reference) -> const void*;
void lyra_rt_bit_wide_ref_set(
    void* reference, std::int64_t width, const void* value);
void lyra_rt_bit_wide_ref_arm_sampling(void* reference);
auto lyra_rt_bit_wide_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_bit_wide_ref_open_for_write(
    void* reference, std::int64_t width, void* out) -> void*;
void lyra_rt_bit_wide_value_cell_construct(std::int64_t width, void* storage);
void lyra_rt_bit_wide_value_cell_destroy(void* storage);
void lyra_rt_bit_wide_sampled_history_construct(void* storage);
void lyra_rt_bit_wide_sampled_history_destroy(void* storage);
void lyra_rt_bit_wide_sampled_history_install(
    void* history, const void* default_value, std::int64_t width,
    std::int64_t depth);
void lyra_rt_bit_wide_sampled_history_push(void* history, const void* value);
auto lyra_rt_bit_wide_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_bit_wide_land(const void* designation, std::int64_t width) noexcept
    -> void*;
void lyra_rt_bit_wide_designation_set(
    const void* designation, std::int64_t width, const void* value);
void lyra_rt_bit_wide_insert_designated_bits(
    const void* designation, std::int64_t width, void* outer_runs,
    std::uint64_t outer_runs_count, const void* start, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state);
void lyra_rt_bit_wide_resolved_net_construct(std::int64_t width, void* storage);
void lyra_rt_bit_wide_resolved_net_destroy(void* storage);
void lyra_rt_bit_wide_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit_wide_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit_wide_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_bit_wide_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_bit_wide_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_bit_wide_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_bit_wide_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_bit_wide_resolved_net_arm_sampling(void* net);
auto lyra_rt_bit_wide_resolved_net_sampled_get(void* net, const void* location)
    -> const void*;
void lyra_rt_bit_wide_part_net_driver_set(
    void* driver, std::int64_t width, const void* value);
void lyra_rt_bit_wide_whole_net_driver_set(void* driver, const void* value);

void lyra_rt_logic_wide_cell_construct(std::int64_t width, void* storage);
void lyra_rt_logic_wide_cell_destroy(void* storage);
void lyra_rt_logic_wide_cell_initialize(
    void* cell, const void* prototype) noexcept;
void lyra_rt_logic_wide_cell_set(void* cell, const void* value);
void lyra_rt_logic_wide_cell_arm_sampling(void* cell);
auto lyra_rt_logic_wide_cell_sampled_get(void* cell, const void* location)
    -> const void*;
auto lyra_rt_logic_wide_cell_begin_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic_wide_cell_drive_takeover(
    void* cell, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic_wide_cell_end_takeover(
    void* cell, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic_wide_ref_begin_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic_wide_ref_drive_takeover(
    void* reference, std::int64_t level, std::int64_t generation,
    const void* value, const void* location) -> bool;
void lyra_rt_logic_wide_ref_end_takeover(
    void* reference, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
auto lyra_rt_logic_wide_cell_refer(void* cell, void* out) -> void*;
auto lyra_rt_logic_wide_cell_open_for_write(void* cell, void* out) -> void*;
auto lyra_rt_logic_wide_shared_cell_make(std::int64_t width, void* out)
    -> void*;
auto lyra_rt_logic_wide_ref_get(void* reference) -> const void*;
void lyra_rt_logic_wide_ref_set(
    void* reference, std::int64_t width, const void* value);
void lyra_rt_logic_wide_ref_arm_sampling(void* reference);
auto lyra_rt_logic_wide_ref_sampled_get(void* reference, const void* location)
    -> const void*;
auto lyra_rt_logic_wide_ref_open_for_write(
    void* reference, std::int64_t width, void* out) -> void*;
void lyra_rt_logic_wide_value_cell_construct(std::int64_t width, void* storage);
void lyra_rt_logic_wide_value_cell_destroy(void* storage);
void lyra_rt_logic_wide_sampled_history_construct(void* storage);
void lyra_rt_logic_wide_sampled_history_destroy(void* storage);
void lyra_rt_logic_wide_sampled_history_install(
    void* history, const void* default_value, std::int64_t width,
    std::int64_t depth);
void lyra_rt_logic_wide_sampled_history_push(void* history, const void* value);
auto lyra_rt_logic_wide_sampled_history_at(
    const void* history, std::int64_t ticks_back) -> const void*;
auto lyra_rt_logic_wide_land(
    const void* designation, std::int64_t width) noexcept -> void*;
void lyra_rt_logic_wide_designation_set(
    const void* designation, std::int64_t width, const void* value);
void lyra_rt_logic_wide_insert_designated_bits(
    const void* designation, std::int64_t width, void* outer_runs,
    std::uint64_t outer_runs_count, const void* start, const void* bits,
    std::int64_t bits_width, bool bits_are_four_state);
void lyra_rt_logic_wide_resolved_net_construct(
    std::int64_t width, void* storage);
void lyra_rt_logic_wide_resolved_net_destroy(void* storage);
void lyra_rt_logic_wide_net_initialize_tri_state(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic_wide_net_initialize_wired_and(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic_wide_net_initialize_wired_or(
    void* net, std::int64_t fill, std::int64_t strength);
void lyra_rt_logic_wide_net_initialize_retaining(
    void* net, std::int64_t fill, std::int64_t strength);
auto lyra_rt_logic_wide_resolved_net_begin_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location) -> std::int64_t;
auto lyra_rt_logic_wide_resolved_net_drive_takeover(
    void* net, std::int64_t level, std::int64_t generation, const void* value,
    const void* location) -> bool;
void lyra_rt_logic_wide_resolved_net_end_takeover(
    void* net, std::int64_t level, std::int64_t first, std::int64_t count,
    const void* location);
void lyra_rt_logic_wide_resolved_net_arm_sampling(void* net);
auto lyra_rt_logic_wide_resolved_net_sampled_get(
    void* net, const void* location) -> const void*;
void lyra_rt_logic_wide_part_net_driver_set(
    void* driver, std::int64_t width, const void* value);
void lyra_rt_logic_wide_whole_net_driver_set(void* driver, const void* value);
void lyra_rt_logic_wide_three_state_net_driver_set_with_enable(
    void* driver, std::int64_t width, const void* value, const void* enable);
}
