#include "lyra/program/program_sink.hpp"

#include <cstdint>
#include <expected>
#include <filesystem>
#include <format>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <system_error>
#include <utility>
#include <vector>

#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/Type.h>
#include <llvm/Passes/OptimizationLevel.h>

#include "lyra/backend/llvm/emit.hpp"
#include "lyra/backend/llvm/machine_signature.hpp"
#include "lyra/backend/llvm/object_file.hpp"
#include "lyra/backend/llvm/runtime_entry.hpp"
#include "lyra/backend/llvm/type_operation_collector.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/compiler/unit_pipeline.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/dpi/abi_header.hpp"
#include "lyra/driver/action_cache.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/runtime/runtime_abi.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/statistics/statistics.hpp"
#include "lyra/status/status.hpp"
#include "lyra/support/machine_signature.hpp"

namespace lyra::program {

namespace {

// What the engine publishes: the services a design runs against -- the host it
// runs in, its files and its output, its processes and their scheduling, the
// object tree and the names resolved through it -- and, per value domain, the
// shared cell a local outliving its block lives in (LRM 6.21).
void BindEngineEntries(const auto& add) {
  add("lyra_rt_current_runtime", &lyra_rt_current_runtime);
  add("lyra_rt_files", &lyra_rt_files);
  add("lyra_rt_time_format", &lyra_rt_time_format);
  add("lyra_rt_set_time_format", &lyra_rt_set_time_format);
  add("lyra_rt_reset_time_format", &lyra_rt_reset_time_format);
  add("lyra_rt_file_open", &lyra_rt_file_open);
  add("lyra_rt_file_open_mode", &lyra_rt_file_open_mode);
  add("lyra_rt_file_close", &lyra_rt_file_close);
  add("lyra_rt_file_getc", &lyra_rt_file_getc);
  add("lyra_rt_file_gets", &lyra_rt_file_gets);
  add("lyra_rt_file_scan", &lyra_rt_file_scan);
  add("lyra_rt_file_error", &lyra_rt_file_error);
  add("lyra_rt_describe_file_error", &lyra_rt_describe_file_error);
  add("lyra_rt_file_read", &lyra_rt_file_read);
  add("lyra_rt_file_read_words", &lyra_rt_file_read_words);
  add("lyra_rt_file_ungetc", &lyra_rt_file_ungetc);
  add("lyra_rt_file_seek", &lyra_rt_file_seek);
  add("lyra_rt_file_rewind", &lyra_rt_file_rewind);
  add("lyra_rt_file_tell", &lyra_rt_file_tell);
  add("lyra_rt_file_eof", &lyra_rt_file_eof);
  add("lyra_rt_file_flush", &lyra_rt_file_flush);
  add("lyra_rt_file_flush_all", &lyra_rt_file_flush_all);
  add("lyra_rt_string_from_text", &lyra_rt_string_from_text);
  add("lyra_rt_string_default", &lyra_rt_string_default);
  add("lyra_rt_byte_string_from_text", &lyra_rt_byte_string_from_text);
  add("lyra_rt_text_print_item_make", &lyra_rt_text_print_item_make);
  add("lyra_rt_format", &lyra_rt_format);
  add("lyra_rt_format_as_string", &lyra_rt_format_as_string);
  add("lyra_rt_writeln", &lyra_rt_writeln);
  add("lyra_rt_write", &lyra_rt_write);
  add("lyra_rt_diagnostic", &lyra_rt_diagnostic);
  add("lyra_rt_emit_info", &lyra_rt_emit_info);
  add("lyra_rt_emit_warning", &lyra_rt_emit_warning);
  add("lyra_rt_emit_error", &lyra_rt_emit_error);
  add("lyra_rt_emit_fatal", &lyra_rt_emit_fatal);
  add("lyra_rt_report_info", &lyra_rt_report_info);
  add("lyra_rt_report_warning", &lyra_rt_report_warning);
  add("lyra_rt_report_error", &lyra_rt_report_error);
  add("lyra_rt_report_fatal", &lyra_rt_report_fatal);
  add("lyra_rt_promise_construct", &lyra_rt_promise_construct);
  add("lyra_rt_promise_destroy", &lyra_rt_promise_destroy);
  add("lyra_rt_promise_return_void", &lyra_rt_promise_return_void);
  add("lyra_rt_promise_final_suspend", &lyra_rt_promise_final_suspend);
  add("lyra_rt_await_suspend", &lyra_rt_await_suspend);
  add("lyra_rt_await_resume", &lyra_rt_await_resume);
  add("lyra_rt_park_coroutine", &lyra_rt_park_coroutine);
  add("lyra_rt_reaction_waits_on", &lyra_rt_reaction_waits_on);
  add("lyra_rt_reaction_waits_per_change_on_implicit_list",
      &lyra_rt_reaction_waits_per_change_on_implicit_list);
  add("lyra_rt_reaction_waits_per_interval_on_implicit_list",
      &lyra_rt_reaction_waits_per_interval_on_implicit_list);
  add("lyra_rt_reaction_waits_continuously_on",
      &lyra_rt_reaction_waits_continuously_on);
  add("lyra_rt_register_coroutine", &lyra_rt_register_coroutine);
  add("lyra_rt_register_reaction", &lyra_rt_register_reaction);
  add("lyra_rt_seed_carried_driver", &lyra_rt_seed_carried_driver);
  add("lyra_rt_register_final", &lyra_rt_register_final);
  add("lyra_rt_start_assertion_action", &lyra_rt_start_assertion_action);
  add("lyra_rt_call_assertion_action", &lyra_rt_call_assertion_action);
  add("lyra_rt_enter_scope_static_init", &lyra_rt_enter_scope_static_init);
  add("lyra_rt_enter_namespace_static_init",
      &lyra_rt_enter_namespace_static_init);
  add("lyra_rt_leave_static_init", &lyra_rt_leave_static_init);
  add("lyra_rt_enter_dpi_scope", &lyra_rt_enter_dpi_scope);
  add("lyra_rt_enter_namespace_dpi_scope", &lyra_rt_enter_namespace_dpi_scope);
  add("lyra_rt_leave_dpi_scope", &lyra_rt_leave_dpi_scope);
  add("lyra_rt_exported_task_return_value",
      &lyra_rt_exported_task_return_value);
  add("lyra_rt_import_task_returned", &lyra_rt_import_task_returned);
  add("lyra_rt_context_import_task_returned",
      &lyra_rt_context_import_task_returned);
  add("lyra_rt_context_import_function_returned",
      &lyra_rt_context_import_function_returned);
  add("lyra_rt_check_export_reachable", &lyra_rt_check_export_reachable);
  add("lyra_rt_before_foreign_code_runs", &lyra_rt_before_foreign_code_runs);
  add("lyra_rt_hand_string_to_foreign_caller",
      &lyra_rt_hand_string_to_foreign_caller);
  add("lyra_rt_claim_namespace_initialize",
      &lyra_rt_claim_namespace_initialize);
  add("lyra_rt_register_namespace", &lyra_rt_register_namespace);
  add("lyra_rt_design_root", &lyra_rt_design_root);
  add("lyra_rt_current_export_scope", &lyra_rt_current_export_scope);
  add("lyra_rt_find_export_entry", &lyra_rt_find_export_entry);
  add("lyra_rt_foreign_task_call", &lyra_rt_foreign_task_call);
  add("lyra_rt_run_exported_task_to_completion",
      &lyra_rt_run_exported_task_to_completion);
  add("lyra_rt_spawn_all", &lyra_rt_spawn_all);
  add("lyra_rt_fork_wait_all", &lyra_rt_fork_wait_all);
  add("lyra_rt_fork_wait_first", &lyra_rt_fork_wait_first);
  add("lyra_rt_wait_fork", &lyra_rt_wait_fork);
  add("lyra_rt_disable_fork", &lyra_rt_disable_fork);
  add("lyra_rt_require_caller_may_schedule_after_return",
      &lyra_rt_require_caller_may_schedule_after_return);
  add("lyra_rt_take_no_thread_context", &lyra_rt_take_no_thread_context);
  add("lyra_rt_enter_no_thread", &lyra_rt_enter_no_thread);
  add("lyra_rt_cancellation_for", &lyra_rt_cancellation_for);
  add("lyra_rt_is_cancelled", &lyra_rt_is_cancelled);
  add("lyra_rt_closure_box_end", &lyra_rt_closure_box_end);
  add("lyra_rt_object_adopt", &lyra_rt_object_adopt);
  add("lyra_rt_string_shared_cell_make", &lyra_rt_string_shared_cell_make);
  add("lyra_rt_real_shared_cell_make", &lyra_rt_real_shared_cell_make);
  add("lyra_rt_shortreal_shared_cell_make",
      &lyra_rt_shortreal_shared_cell_make);
  add("lyra_rt_unmanagedref_shared_cell_make",
      &lyra_rt_unmanagedref_shared_cell_make);
  add("lyra_rt_managedref_shared_cell_make",
      &lyra_rt_managedref_shared_cell_make);
  add("lyra_rt_laidout_shared_cell_make", &lyra_rt_laidout_shared_cell_make);
  add("lyra_rt_shared_pointer_deref", &lyra_rt_shared_pointer_deref);
  add("lyra_rt_object_of", &lyra_rt_object_of);
  add("lyra_rt_self_handle", &lyra_rt_self_handle);
  add("lyra_rt_create_object_of_resolved_definition",
      &lyra_rt_create_object_of_resolved_definition);
  add("lyra_rt_dynamic_cast_to_resolved_definition",
      &lyra_rt_dynamic_cast_to_resolved_definition);
  add("lyra_rt_dynamic_cast", &lyra_rt_dynamic_cast);
  add("lyra_rt_dynamic_cast_to_run_time_class",
      &lyra_rt_dynamic_cast_to_run_time_class);
  add("lyra_rt_load_run_time_class", &lyra_rt_load_run_time_class);
  add("lyra_rt_run_time_class_resolved_static",
      &lyra_rt_run_time_class_resolved_static);
  add("lyra_rt_initialize_resolved_static",
      &lyra_rt_initialize_resolved_static);
  add("lyra_rt_initialize_resolved_definition",
      &lyra_rt_initialize_resolved_definition);
  add("lyra_rt_link_run_time_class", &lyra_rt_link_run_time_class);
  add("lyra_rt_register_run_time_class", &lyra_rt_register_run_time_class);
  add("lyra_rt_activate_run_time_classes", &lyra_rt_activate_run_time_classes);
  add("lyra_rt_keep_run_time_class_statics",
      &lyra_rt_keep_run_time_class_statics);
  add("lyra_rt_initialize_run_time_class", &lyra_rt_initialize_run_time_class);
  add("lyra_rt_initialize_run_time_classes",
      &lyra_rt_initialize_run_time_classes);
  add("lyra_rt_interface_table", &lyra_rt_interface_table);
  add("lyra_rt_begin_library_part", &lyra_rt_begin_library_part);
  add("lyra_rt_end_library_part", &lyra_rt_end_library_part);
  add("lyra_rt_object_event_source", &lyra_rt_object_event_source);
  add("lyra_rt_open_object_write", &lyra_rt_open_object_write);
  add("lyra_rt_written_object", &lyra_rt_written_object);
  add("lyra_rt_enumeration_has", &lyra_rt_enumeration_has);
  add("lyra_rt_enumeration_name", &lyra_rt_enumeration_name);
  add("lyra_rt_enumeration_next", &lyra_rt_enumeration_next);
  add("lyra_rt_enumeration_prev", &lyra_rt_enumeration_prev);
  add("lyra_rt_nba_effects", &lyra_rt_nba_effects);
  add("lyra_rt_nba_effects_after", &lyra_rt_nba_effects_after);
  add("lyra_rt_nba_effects_after_real", &lyra_rt_nba_effects_after_real);
  add("lyra_rt_region_effects_after", &lyra_rt_region_effects_after);
  add("lyra_rt_region_effects_after_real", &lyra_rt_region_effects_after_real);
  add("lyra_rt_pass_end_effects", &lyra_rt_pass_end_effects);
  add("lyra_rt_run_detached", &lyra_rt_run_detached);
  add("lyra_rt_submit_nba_once_due", &lyra_rt_submit_nba_once_due);
  add("lyra_rt_run_observing", &lyra_rt_run_observing);
  add("lyra_rt_resume_in_region_after", &lyra_rt_resume_in_region_after);
  add("lyra_rt_resume_in_region_after_real",
      &lyra_rt_resume_in_region_after_real);
  add("lyra_rt_postponed_effects", &lyra_rt_postponed_effects);
  add("lyra_rt_submit_at_run_end", &lyra_rt_submit_at_run_end);
  add("lyra_rt_submit_at_trace_end", &lyra_rt_submit_at_trace_end);
  add("lyra_rt_observed_effects", &lyra_rt_observed_effects);
  add("lyra_rt_reactive_effects", &lyra_rt_reactive_effects);
  add("lyra_rt_next_observed_effects", &lyra_rt_next_observed_effects);
  add("lyra_rt_now", &lyra_rt_now);
  add("lyra_rt_simulation_started", &lyra_rt_simulation_started);
  add("lyra_rt_deferred_effects_allocate", &lyra_rt_deferred_effects_allocate);
  add("lyra_rt_deferred_effects_commit", &lyra_rt_deferred_effects_commit);
  add("lyra_rt_assertion_control_allocate",
      &lyra_rt_assertion_control_allocate);
  add("lyra_rt_assertion_control_commit", &lyra_rt_assertion_control_commit);
  add("lyra_rt_assertion_control_describe",
      &lyra_rt_assertion_control_describe);
  add("lyra_rt_assertion_control_register_in",
      &lyra_rt_assertion_control_register_in);
  add("lyra_rt_assertion_control_register",
      &lyra_rt_assertion_control_register);
  add("lyra_rt_assertion_control_register_within",
      &lyra_rt_assertion_control_register_within);
  add("lyra_rt_assertion_control_allowed", &lyra_rt_assertion_control_allowed);
  add("lyra_rt_assertion_control_generation",
      &lyra_rt_assertion_control_generation);
  add("lyra_rt_assertion_control_submit_observed",
      &lyra_rt_assertion_control_submit_observed);
  add("lyra_rt_assertion_control_submit_final",
      &lyra_rt_assertion_control_submit_final);
  add("lyra_rt_assertion_control_record_coverage",
      &lyra_rt_assertion_control_record_coverage);
  add("lyra_rt_assert_control_of_design", &lyra_rt_assert_control_of_design);
  add("lyra_rt_assert_control_of_scope", &lyra_rt_assert_control_of_scope);
  add("lyra_rt_assert_control_of_block", &lyra_rt_assert_control_of_block);
  add("lyra_rt_assert_control_of_loop", &lyra_rt_assert_control_of_loop);
  add("lyra_rt_delay", &lyra_rt_delay);
  add("lyra_rt_delay_real", &lyra_rt_delay_real);
  add("lyra_rt_delay_ticks", &lyra_rt_delay_ticks);
  add("lyra_rt_delay_ticks_real", &lyra_rt_delay_ticks_real);
  add("lyra_rt_scalar_propagation_delay", &lyra_rt_scalar_propagation_delay);
  add("lyra_rt_vector_propagation_delay", &lyra_rt_vector_propagation_delay);
  add("lyra_rt_timer_bind", &lyra_rt_timer_bind);
  add("lyra_rt_timer_arm", &lyra_rt_timer_arm);
  add("lyra_rt_sampled_histories_install", &lyra_rt_sampled_histories_install);
  add("lyra_rt_sampled_histories_install_through",
      &lyra_rt_sampled_histories_install_through);
  add("lyra_rt_sampled_histories_keep", &lyra_rt_sampled_histories_keep);
  add("lyra_rt_sampled_histories_push", &lyra_rt_sampled_histories_push);
  add("lyra_rt_sampled_histories_at", &lyra_rt_sampled_histories_at);
  add("lyra_rt_keep_sampled_property", &lyra_rt_keep_sampled_property);
  add("lyra_rt_trigger_make", &lyra_rt_trigger_make);
  add("lyra_rt_observation_on_reaching", &lyra_rt_observation_on_reaching);
  add("lyra_rt_observation_of_watch", &lyra_rt_observation_of_watch);
  add("lyra_rt_observation_of_watch_qualified",
      &lyra_rt_observation_of_watch_qualified);
  add("lyra_rt_observation_of_qualifier", &lyra_rt_observation_of_qualifier);
  add("lyra_rt_observation_of_part", &lyra_rt_observation_of_part);
  add("lyra_rt_observation_fires", &lyra_rt_observation_fires);
  add("lyra_rt_wait_recollecting_event", &lyra_rt_wait_recollecting_event);
  add("lyra_rt_wait_recollecting_event_watch",
      &lyra_rt_wait_recollecting_event_watch);
  add("lyra_rt_wait_recollecting_condition",
      &lyra_rt_wait_recollecting_condition);
  add("lyra_rt_wait_recollecting_condition_watch",
      &lyra_rt_wait_recollecting_condition_watch);
  add("lyra_rt_wait_on", &lyra_rt_wait_on);
  add("lyra_rt_wait_until", &lyra_rt_wait_until);
  add("lyra_rt_wait_per_change_on_implicit_list",
      &lyra_rt_wait_per_change_on_implicit_list);
  add("lyra_rt_wait_per_interval_on_implicit_list",
      &lyra_rt_wait_per_interval_on_implicit_list);
  add("lyra_rt_wait_continuously_on", &lyra_rt_wait_continuously_on);
  add("lyra_rt_wait_on_event_order", &lyra_rt_wait_on_event_order);
  add("lyra_rt_event_order_succeeded", &lyra_rt_event_order_succeeded);
  add("lyra_rt_wait_on_property_evaluation",
      &lyra_rt_wait_on_property_evaluation);
  add("lyra_rt_property_evaluation_table", &lyra_rt_property_evaluation_table);
  add("lyra_rt_property_evaluation_bind_step",
      &lyra_rt_property_evaluation_bind_step);
  add("lyra_rt_property_evaluation_bind_test",
      &lyra_rt_property_evaluation_bind_test);
  add("lyra_rt_property_evaluation_watch", &lyra_rt_property_evaluation_watch);
  add("lyra_rt_property_evaluation_take_tick",
      &lyra_rt_property_evaluation_take_tick);
  add("lyra_rt_property_evaluation_step_in_this_slot",
      &lyra_rt_property_evaluation_step_in_this_slot);
  add("lyra_rt_property_evaluation_step_at_next_slot",
      &lyra_rt_property_evaluation_step_at_next_slot);
  add("lyra_rt_property_evaluation_answer",
      &lyra_rt_property_evaluation_answer);
  add("lyra_rt_property_evaluation_abandon",
      &lyra_rt_property_evaluation_abandon);
  add("lyra_rt_access_report_for_waited_evaluation",
      &lyra_rt_access_report_for_waited_evaluation);
  add("lyra_rt_access_report_for_implicit_list",
      &lyra_rt_access_report_for_implicit_list);
  add("lyra_rt_access_report_for_constant_evaluation",
      &lyra_rt_access_report_for_constant_evaluation);
  add("lyra_rt_access_report_add", &lyra_rt_access_report_add);
  add("lyra_rt_access_report_add_object", &lyra_rt_access_report_add_object);
  add("lyra_rt_access_report_report_accesses",
      &lyra_rt_access_report_report_accesses);
  add("lyra_rt_access_report_report_cells_read",
      &lyra_rt_access_report_report_cells_read);
  add("lyra_rt_access_report_settle_as_implicit_list",
      &lyra_rt_access_report_settle_as_implicit_list);
  add("lyra_rt_access_report_evaluates_as_constant",
      &lyra_rt_access_report_evaluates_as_constant);
  add("lyra_rt_access_report_begin_evaluation",
      &lyra_rt_access_report_begin_evaluation);
  add("lyra_rt_access_report_end_evaluation",
      &lyra_rt_access_report_end_evaluation);
  add("lyra_rt_access_report_clear", &lyra_rt_access_report_clear);
  add("lyra_rt_evaluation_in_progress", &lyra_rt_evaluation_in_progress);
  add("lyra_rt_store_observation", &lyra_rt_store_observation);
  add("lyra_rt_event_new", &lyra_rt_event_new);
  add("lyra_rt_triggered", &lyra_rt_triggered);
  add("lyra_rt_trigger", &lyra_rt_trigger);
  add("lyra_rt_event_occurrences", &lyra_rt_event_occurrences);
  add("lyra_rt_event_reports_to", &lyra_rt_event_reports_to);
  add("lyra_rt_cancellation_target_place", &lyra_rt_cancellation_target_place);
  add("lyra_rt_cancellable_activation_enroll",
      &lyra_rt_cancellable_activation_enroll);
  add("lyra_rt_cancellable_call_make", &lyra_rt_cancellable_call_make);
  add("lyra_rt_disable", &lyra_rt_disable);
  add("lyra_rt_disable_enclosing", &lyra_rt_disable_enclosing);
  add("lyra_rt_disable_in_call", &lyra_rt_disable_in_call);
  add("lyra_rt_region_lands_effect", &lyra_rt_region_lands_effect);
  add("lyra_rt_receive_departure", &lyra_rt_receive_departure);
  add("lyra_rt_decline_departure", &lyra_rt_decline_departure);
  add("lyra_rt_settle_departure", &lyra_rt_settle_departure);
  add("lyra_rt_take_departure_if_due", &lyra_rt_take_departure_if_due);
  add("lyra_rt_sim_time", &lyra_rt_sim_time);
  add("lyra_rt_stime", &lyra_rt_stime);
  add("lyra_rt_realtime", &lyra_rt_realtime);
  add("lyra_rt_finish", &lyra_rt_finish);
  add("lyra_rt_stop", &lyra_rt_stop);
  add("lyra_rt_exit", &lyra_rt_exit);
  add("lyra_rt_run_host_command", &lyra_rt_run_host_command);
  add("lyra_rt_run_null_host_command", &lyra_rt_run_null_host_command);
  add("lyra_rt_stacktrace", &lyra_rt_stacktrace);
  add("lyra_rt_test_plusargs", &lyra_rt_test_plusargs);
  add("lyra_rt_dump_file", &lyra_rt_dump_file);
  add("lyra_rt_dump_vars_levels", &lyra_rt_dump_vars_levels);
  add("lyra_rt_dump_vars_of", &lyra_rt_dump_vars_of);
  add("lyra_rt_dump_vars_of_variable", &lyra_rt_dump_vars_of_variable);
  add("lyra_rt_dump_off", &lyra_rt_dump_off);
  add("lyra_rt_dump_on", &lyra_rt_dump_on);
  add("lyra_rt_dump_all", &lyra_rt_dump_all);
  add("lyra_rt_dump_limit", &lyra_rt_dump_limit);
  add("lyra_rt_dump_flush", &lyra_rt_dump_flush);
  add("lyra_rt_dump_ports_of", &lyra_rt_dump_ports_of);
  add("lyra_rt_dump_ports_off", &lyra_rt_dump_ports_off);
  add("lyra_rt_dump_ports_on", &lyra_rt_dump_ports_on);
  add("lyra_rt_dump_ports_all", &lyra_rt_dump_ports_all);
  add("lyra_rt_dump_ports_limit", &lyra_rt_dump_ports_limit);
  add("lyra_rt_dump_ports_flush", &lyra_rt_dump_ports_flush);
  add("lyra_rt_value_serializer_bits", &lyra_rt_value_serializer_bits);
  add("lyra_rt_real_value_serializer_real",
      &lyra_rt_real_value_serializer_real);
  add("lyra_rt_shortreal_value_serializer_real",
      &lyra_rt_shortreal_value_serializer_real);
  add("lyra_rt_value_serializer_text", &lyra_rt_value_serializer_text);
  add("lyra_rt_value_serializer_object", &lyra_rt_value_serializer_object);
  add("lyra_rt_value_serializer_size", &lyra_rt_value_serializer_size);
  add("lyra_rt_value_serializer_key", &lyra_rt_value_serializer_key);
  add("lyra_rt_subscriber_subscribe", &lyra_rt_subscriber_subscribe);
  add("lyra_rt_selection_depth", &lyra_rt_selection_depth);
  add("lyra_rt_selection_number", &lyra_rt_selection_number);
  add("lyra_rt_selection_key", &lyra_rt_selection_key);
  add("lyra_rt_selection_settler_settle_key",
      &lyra_rt_selection_settler_settle_key);
  add("lyra_rt_selection_settler_settle_positions",
      &lyra_rt_selection_settler_settle_positions);
  add("lyra_rt_selection_settler_settle_unfixed",
      &lyra_rt_selection_settler_settle_unfixed);
  add("lyra_rt_selection_settler_settle_watched_step",
      &lyra_rt_selection_settler_settle_watched_step);
  add("lyra_rt_selection_settler_settle_unwatched",
      &lyra_rt_selection_settler_settle_unwatched);
  add("lyra_rt_selection_settler_fixed", &lyra_rt_selection_settler_fixed);
  add("lyra_rt_selection_settler_positions",
      &lyra_rt_selection_settler_positions);
  add("lyra_rt_value_deserializer_bits", &lyra_rt_value_deserializer_bits);
  add("lyra_rt_value_deserializer_real", &lyra_rt_value_deserializer_real);
  add("lyra_rt_value_deserializer_text", &lyra_rt_value_deserializer_text);
  add("lyra_rt_value_plusargs", &lyra_rt_value_plusargs);
  add("lyra_rt_urandom", &lyra_rt_urandom);
  add("lyra_rt_urandom_seeded", &lyra_rt_urandom_seeded);
  add("lyra_rt_urandom_range", &lyra_rt_urandom_range);
  add("lyra_rt_shuffle_positions", &lyra_rt_shuffle_positions);
  add("lyra_rt_random", &lyra_rt_random);
  add("lyra_rt_dist_uniform", &lyra_rt_dist_uniform);
  add("lyra_rt_dist_normal", &lyra_rt_dist_normal);
  add("lyra_rt_dist_exponential", &lyra_rt_dist_exponential);
  add("lyra_rt_dist_poisson", &lyra_rt_dist_poisson);
  add("lyra_rt_dist_chi_square", &lyra_rt_dist_chi_square);
  add("lyra_rt_dist_t", &lyra_rt_dist_t);
  add("lyra_rt_dist_erlang", &lyra_rt_dist_erlang);
  add("lyra_rt_job_queue_initialize", &lyra_rt_job_queue_initialize);
  add("lyra_rt_job_queue_add", &lyra_rt_job_queue_add);
  add("lyra_rt_job_queue_remove", &lyra_rt_job_queue_remove);
  add("lyra_rt_job_queue_full", &lyra_rt_job_queue_full);
  add("lyra_rt_job_queue_examine", &lyra_rt_job_queue_examine);
  add("lyra_rt_hierarchy_segment_make", &lyra_rt_hierarchy_segment_make);
  add("lyra_rt_hierarchical_path_of", &lyra_rt_hierarchical_path_of);
  add("lyra_rt_name_below_run_time_class", &lyra_rt_name_below_run_time_class);
  add("lyra_rt_set_scope_place", &lyra_rt_set_scope_place);
  add("lyra_rt_attach_scope", &lyra_rt_attach_scope);
  add("lyra_rt_instantiation_entry", &lyra_rt_instantiation_entry);
  add("lyra_rt_instantiation_table", &lyra_rt_instantiation_table);
  add("lyra_rt_block_entry", &lyra_rt_block_entry);
  add("lyra_rt_block_table", &lyra_rt_block_table);
  add("lyra_rt_elaboration_constant", &lyra_rt_elaboration_constant);
  add("lyra_rt_supplied_positions", &lyra_rt_supplied_positions);
  add("lyra_rt_sequence_make", &lyra_rt_sequence_make);
  add("lyra_rt_sequence_empty", &lyra_rt_sequence_empty);
  add("lyra_rt_sequence_push", &lyra_rt_sequence_push);
  add("lyra_rt_sequence_at", &lyra_rt_sequence_at);
  add("lyra_rt_enclosing_scope", &lyra_rt_enclosing_scope);
  add("lyra_rt_with_port_bound", &lyra_rt_with_port_bound);
  add("lyra_rt_claim_port_connection", &lyra_rt_claim_port_connection);
  add("lyra_rt_scopes_of_class_count", &lyra_rt_scopes_of_class_count);
  add("lyra_rt_scope_of_class_at", &lyra_rt_scope_of_class_at);
  add("lyra_rt_loop_blocks_add", &lyra_rt_loop_blocks_add);
  add("lyra_rt_loop_blocks_at", &lyra_rt_loop_blocks_at);
  add("lyra_rt_extract_bits", &lyra_rt_extract_bits);
  add("lyra_rt_insert_bits", &lyra_rt_insert_bits);
  add("lyra_rt_run_program", &lyra_rt_run_program);
}

// What a write in progress publishes: opening one on each wrapper that takes
// one, the steps taken within it, and what is done to the part they reach (LRM
// 11.5.1, 4.3).
void BindWriteEntries(const auto& add) {
  add("lyra_rt_string_cell_open_for_write",
      &lyra_rt_string_cell_open_for_write);
  add("lyra_rt_bitvec_cell_open_for_write",
      &lyra_rt_bitvec_cell_open_for_write);
  add("lyra_rt_real_cell_open_for_write", &lyra_rt_real_cell_open_for_write);
  add("lyra_rt_shortreal_cell_open_for_write",
      &lyra_rt_shortreal_cell_open_for_write);
  add("lyra_rt_unmanagedref_cell_open_for_write",
      &lyra_rt_unmanagedref_cell_open_for_write);
  add("lyra_rt_managedref_cell_open_for_write",
      &lyra_rt_managedref_cell_open_for_write);
  add("lyra_rt_laidout_cell_open_for_write",
      &lyra_rt_laidout_cell_open_for_write);
  add("lyra_rt_string_ref_open_for_write", &lyra_rt_string_ref_open_for_write);
  add("lyra_rt_real_ref_open_for_write", &lyra_rt_real_ref_open_for_write);
  add("lyra_rt_shortreal_ref_open_for_write",
      &lyra_rt_shortreal_ref_open_for_write);
  add("lyra_rt_unmanagedref_ref_open_for_write",
      &lyra_rt_unmanagedref_ref_open_for_write);
  add("lyra_rt_managedref_ref_open_for_write",
      &lyra_rt_managedref_ref_open_for_write);
  add("lyra_rt_laidout_ref_open_for_write",
      &lyra_rt_laidout_ref_open_for_write);
  add("lyra_rt_laidout_unresolved_net_driver_open_for_write",
      &lyra_rt_laidout_unresolved_net_driver_open_for_write);
  add("lyra_rt_string_unresolved_net_driver_open_for_write",
      &lyra_rt_string_unresolved_net_driver_open_for_write);
  add("lyra_rt_real_unresolved_net_driver_open_for_write",
      &lyra_rt_real_unresolved_net_driver_open_for_write);
  add("lyra_rt_shortreal_unresolved_net_driver_open_for_write",
      &lyra_rt_shortreal_unresolved_net_driver_open_for_write);
  add("lyra_rt_managedref_unresolved_net_driver_open_for_write",
      &lyra_rt_managedref_unresolved_net_driver_open_for_write);
  add("lyra_rt_bit8_resolved_net_drive_from_cell",
      &lyra_rt_bit8_resolved_net_drive_from_cell);
  add("lyra_rt_bit16_resolved_net_drive_from_cell",
      &lyra_rt_bit16_resolved_net_drive_from_cell);
  add("lyra_rt_bit32_resolved_net_drive_from_cell",
      &lyra_rt_bit32_resolved_net_drive_from_cell);
  add("lyra_rt_bit64_resolved_net_drive_from_cell",
      &lyra_rt_bit64_resolved_net_drive_from_cell);
  add("lyra_rt_bit_wide_resolved_net_drive_from_cell",
      &lyra_rt_bit_wide_resolved_net_drive_from_cell);
  add("lyra_rt_logic8_resolved_net_drive_from_cell",
      &lyra_rt_logic8_resolved_net_drive_from_cell);
  add("lyra_rt_logic16_resolved_net_drive_from_cell",
      &lyra_rt_logic16_resolved_net_drive_from_cell);
  add("lyra_rt_logic32_resolved_net_drive_from_cell",
      &lyra_rt_logic32_resolved_net_drive_from_cell);
  add("lyra_rt_logic64_resolved_net_drive_from_cell",
      &lyra_rt_logic64_resolved_net_drive_from_cell);
  add("lyra_rt_logic_wide_resolved_net_drive_from_cell",
      &lyra_rt_logic_wide_resolved_net_drive_from_cell);
  add("lyra_rt_string_unresolved_net_drive_from_cell",
      &lyra_rt_string_unresolved_net_drive_from_cell);
  add("lyra_rt_real_unresolved_net_drive_from_cell",
      &lyra_rt_real_unresolved_net_drive_from_cell);
  add("lyra_rt_shortreal_unresolved_net_drive_from_cell",
      &lyra_rt_shortreal_unresolved_net_drive_from_cell);
  add("lyra_rt_managedref_unresolved_net_drive_from_cell",
      &lyra_rt_managedref_unresolved_net_drive_from_cell);
  add("lyra_rt_laidout_resolved_net_drive_from_cell",
      &lyra_rt_laidout_resolved_net_drive_from_cell);
  add("lyra_rt_laidout_unresolved_net_drive_from_cell",
      &lyra_rt_laidout_unresolved_net_drive_from_cell);
  add("lyra_rt_bit8_resolved_net_drive_from_resolved_net",
      &lyra_rt_bit8_resolved_net_drive_from_resolved_net);
  add("lyra_rt_bit16_resolved_net_drive_from_resolved_net",
      &lyra_rt_bit16_resolved_net_drive_from_resolved_net);
  add("lyra_rt_bit32_resolved_net_drive_from_resolved_net",
      &lyra_rt_bit32_resolved_net_drive_from_resolved_net);
  add("lyra_rt_bit64_resolved_net_drive_from_resolved_net",
      &lyra_rt_bit64_resolved_net_drive_from_resolved_net);
  add("lyra_rt_bit_wide_resolved_net_drive_from_resolved_net",
      &lyra_rt_bit_wide_resolved_net_drive_from_resolved_net);
  add("lyra_rt_logic8_resolved_net_drive_from_resolved_net",
      &lyra_rt_logic8_resolved_net_drive_from_resolved_net);
  add("lyra_rt_logic16_resolved_net_drive_from_resolved_net",
      &lyra_rt_logic16_resolved_net_drive_from_resolved_net);
  add("lyra_rt_logic32_resolved_net_drive_from_resolved_net",
      &lyra_rt_logic32_resolved_net_drive_from_resolved_net);
  add("lyra_rt_logic64_resolved_net_drive_from_resolved_net",
      &lyra_rt_logic64_resolved_net_drive_from_resolved_net);
  add("lyra_rt_logic_wide_resolved_net_drive_from_resolved_net",
      &lyra_rt_logic_wide_resolved_net_drive_from_resolved_net);
  add("lyra_rt_string_unresolved_net_drive_from_unresolved_net",
      &lyra_rt_string_unresolved_net_drive_from_unresolved_net);
  add("lyra_rt_real_unresolved_net_drive_from_unresolved_net",
      &lyra_rt_real_unresolved_net_drive_from_unresolved_net);
  add("lyra_rt_shortreal_unresolved_net_drive_from_unresolved_net",
      &lyra_rt_shortreal_unresolved_net_drive_from_unresolved_net);
  add("lyra_rt_managedref_unresolved_net_drive_from_unresolved_net",
      &lyra_rt_managedref_unresolved_net_drive_from_unresolved_net);
  add("lyra_rt_laidout_resolved_net_drive_from_resolved_net",
      &lyra_rt_laidout_resolved_net_drive_from_resolved_net);
  add("lyra_rt_laidout_unresolved_net_drive_from_unresolved_net",
      &lyra_rt_laidout_unresolved_net_drive_from_unresolved_net);
  add("lyra_rt_bit8_resolved_net_drive_from_ref",
      &lyra_rt_bit8_resolved_net_drive_from_ref);
  add("lyra_rt_bit16_resolved_net_drive_from_ref",
      &lyra_rt_bit16_resolved_net_drive_from_ref);
  add("lyra_rt_bit32_resolved_net_drive_from_ref",
      &lyra_rt_bit32_resolved_net_drive_from_ref);
  add("lyra_rt_bit64_resolved_net_drive_from_ref",
      &lyra_rt_bit64_resolved_net_drive_from_ref);
  add("lyra_rt_bit_wide_resolved_net_drive_from_ref",
      &lyra_rt_bit_wide_resolved_net_drive_from_ref);
  add("lyra_rt_logic8_resolved_net_drive_from_ref",
      &lyra_rt_logic8_resolved_net_drive_from_ref);
  add("lyra_rt_logic16_resolved_net_drive_from_ref",
      &lyra_rt_logic16_resolved_net_drive_from_ref);
  add("lyra_rt_logic32_resolved_net_drive_from_ref",
      &lyra_rt_logic32_resolved_net_drive_from_ref);
  add("lyra_rt_logic64_resolved_net_drive_from_ref",
      &lyra_rt_logic64_resolved_net_drive_from_ref);
  add("lyra_rt_logic_wide_resolved_net_drive_from_ref",
      &lyra_rt_logic_wide_resolved_net_drive_from_ref);
  add("lyra_rt_string_unresolved_net_drive_from_ref",
      &lyra_rt_string_unresolved_net_drive_from_ref);
  add("lyra_rt_real_unresolved_net_drive_from_ref",
      &lyra_rt_real_unresolved_net_drive_from_ref);
  add("lyra_rt_shortreal_unresolved_net_drive_from_ref",
      &lyra_rt_shortreal_unresolved_net_drive_from_ref);
  add("lyra_rt_managedref_unresolved_net_drive_from_ref",
      &lyra_rt_managedref_unresolved_net_drive_from_ref);
  add("lyra_rt_laidout_resolved_net_drive_from_ref",
      &lyra_rt_laidout_resolved_net_drive_from_ref);
  add("lyra_rt_laidout_unresolved_net_drive_from_ref",
      &lyra_rt_laidout_unresolved_net_drive_from_ref);
  add("lyra_rt_bit8_ref_drive_from_cell", &lyra_rt_bit8_ref_drive_from_cell);
  add("lyra_rt_bit16_ref_drive_from_cell", &lyra_rt_bit16_ref_drive_from_cell);
  add("lyra_rt_bit32_ref_drive_from_cell", &lyra_rt_bit32_ref_drive_from_cell);
  add("lyra_rt_bit64_ref_drive_from_cell", &lyra_rt_bit64_ref_drive_from_cell);
  add("lyra_rt_bit_wide_ref_drive_from_cell",
      &lyra_rt_bit_wide_ref_drive_from_cell);
  add("lyra_rt_logic8_ref_drive_from_cell",
      &lyra_rt_logic8_ref_drive_from_cell);
  add("lyra_rt_logic16_ref_drive_from_cell",
      &lyra_rt_logic16_ref_drive_from_cell);
  add("lyra_rt_logic32_ref_drive_from_cell",
      &lyra_rt_logic32_ref_drive_from_cell);
  add("lyra_rt_logic64_ref_drive_from_cell",
      &lyra_rt_logic64_ref_drive_from_cell);
  add("lyra_rt_logic_wide_ref_drive_from_cell",
      &lyra_rt_logic_wide_ref_drive_from_cell);
  add("lyra_rt_real_ref_drive_from_cell", &lyra_rt_real_ref_drive_from_cell);
  add("lyra_rt_shortreal_ref_drive_from_cell",
      &lyra_rt_shortreal_ref_drive_from_cell);
  add("lyra_rt_string_ref_drive_from_cell",
      &lyra_rt_string_ref_drive_from_cell);
  add("lyra_rt_managedref_ref_drive_from_cell",
      &lyra_rt_managedref_ref_drive_from_cell);
  add("lyra_rt_laidout_ref_drive_from_cell",
      &lyra_rt_laidout_ref_drive_from_cell);
  add("lyra_rt_bit8_ref_drive_from_resolved_net",
      &lyra_rt_bit8_ref_drive_from_resolved_net);
  add("lyra_rt_bit16_ref_drive_from_resolved_net",
      &lyra_rt_bit16_ref_drive_from_resolved_net);
  add("lyra_rt_bit32_ref_drive_from_resolved_net",
      &lyra_rt_bit32_ref_drive_from_resolved_net);
  add("lyra_rt_bit64_ref_drive_from_resolved_net",
      &lyra_rt_bit64_ref_drive_from_resolved_net);
  add("lyra_rt_bit_wide_ref_drive_from_resolved_net",
      &lyra_rt_bit_wide_ref_drive_from_resolved_net);
  add("lyra_rt_logic8_ref_drive_from_resolved_net",
      &lyra_rt_logic8_ref_drive_from_resolved_net);
  add("lyra_rt_logic16_ref_drive_from_resolved_net",
      &lyra_rt_logic16_ref_drive_from_resolved_net);
  add("lyra_rt_logic32_ref_drive_from_resolved_net",
      &lyra_rt_logic32_ref_drive_from_resolved_net);
  add("lyra_rt_logic64_ref_drive_from_resolved_net",
      &lyra_rt_logic64_ref_drive_from_resolved_net);
  add("lyra_rt_logic_wide_ref_drive_from_resolved_net",
      &lyra_rt_logic_wide_ref_drive_from_resolved_net);
  add("lyra_rt_laidout_ref_drive_from_resolved_net",
      &lyra_rt_laidout_ref_drive_from_resolved_net);
  add("lyra_rt_real_ref_drive_from_unresolved_net",
      &lyra_rt_real_ref_drive_from_unresolved_net);
  add("lyra_rt_shortreal_ref_drive_from_unresolved_net",
      &lyra_rt_shortreal_ref_drive_from_unresolved_net);
  add("lyra_rt_string_ref_drive_from_unresolved_net",
      &lyra_rt_string_ref_drive_from_unresolved_net);
  add("lyra_rt_managedref_ref_drive_from_unresolved_net",
      &lyra_rt_managedref_ref_drive_from_unresolved_net);
  add("lyra_rt_laidout_ref_drive_from_unresolved_net",
      &lyra_rt_laidout_ref_drive_from_unresolved_net);
  add("lyra_rt_bit8_ref_drive_from_ref", &lyra_rt_bit8_ref_drive_from_ref);
  add("lyra_rt_bit16_ref_drive_from_ref", &lyra_rt_bit16_ref_drive_from_ref);
  add("lyra_rt_bit32_ref_drive_from_ref", &lyra_rt_bit32_ref_drive_from_ref);
  add("lyra_rt_bit64_ref_drive_from_ref", &lyra_rt_bit64_ref_drive_from_ref);
  add("lyra_rt_bit_wide_ref_drive_from_ref",
      &lyra_rt_bit_wide_ref_drive_from_ref);
  add("lyra_rt_logic8_ref_drive_from_ref", &lyra_rt_logic8_ref_drive_from_ref);
  add("lyra_rt_logic16_ref_drive_from_ref",
      &lyra_rt_logic16_ref_drive_from_ref);
  add("lyra_rt_logic32_ref_drive_from_ref",
      &lyra_rt_logic32_ref_drive_from_ref);
  add("lyra_rt_logic64_ref_drive_from_ref",
      &lyra_rt_logic64_ref_drive_from_ref);
  add("lyra_rt_logic_wide_ref_drive_from_ref",
      &lyra_rt_logic_wide_ref_drive_from_ref);
  add("lyra_rt_real_ref_drive_from_ref", &lyra_rt_real_ref_drive_from_ref);
  add("lyra_rt_shortreal_ref_drive_from_ref",
      &lyra_rt_shortreal_ref_drive_from_ref);
  add("lyra_rt_string_ref_drive_from_ref", &lyra_rt_string_ref_drive_from_ref);
  add("lyra_rt_managedref_ref_drive_from_ref",
      &lyra_rt_managedref_ref_drive_from_ref);
  add("lyra_rt_laidout_ref_drive_from_ref",
      &lyra_rt_laidout_ref_drive_from_ref);
  add("lyra_rt_bit8_cell_reports_to", &lyra_rt_bit8_cell_reports_to);
  add("lyra_rt_bit16_cell_reports_to", &lyra_rt_bit16_cell_reports_to);
  add("lyra_rt_bit32_cell_reports_to", &lyra_rt_bit32_cell_reports_to);
  add("lyra_rt_bit64_cell_reports_to", &lyra_rt_bit64_cell_reports_to);
  add("lyra_rt_bit_wide_cell_reports_to", &lyra_rt_bit_wide_cell_reports_to);
  add("lyra_rt_logic8_cell_reports_to", &lyra_rt_logic8_cell_reports_to);
  add("lyra_rt_logic16_cell_reports_to", &lyra_rt_logic16_cell_reports_to);
  add("lyra_rt_logic32_cell_reports_to", &lyra_rt_logic32_cell_reports_to);
  add("lyra_rt_logic64_cell_reports_to", &lyra_rt_logic64_cell_reports_to);
  add("lyra_rt_logic_wide_cell_reports_to",
      &lyra_rt_logic_wide_cell_reports_to);
  add("lyra_rt_string_cell_reports_to", &lyra_rt_string_cell_reports_to);
  add("lyra_rt_real_cell_reports_to", &lyra_rt_real_cell_reports_to);
  add("lyra_rt_shortreal_cell_reports_to", &lyra_rt_shortreal_cell_reports_to);
  add("lyra_rt_unmanagedref_cell_reports_to",
      &lyra_rt_unmanagedref_cell_reports_to);
  add("lyra_rt_managedref_cell_reports_to",
      &lyra_rt_managedref_cell_reports_to);
  add("lyra_rt_laidout_cell_reports_to", &lyra_rt_laidout_cell_reports_to);
  add("lyra_rt_any_cell_reports_to", &lyra_rt_any_cell_reports_to);
  add("lyra_rt_bit8_ref_reports_to", &lyra_rt_bit8_ref_reports_to);
  add("lyra_rt_bit16_ref_reports_to", &lyra_rt_bit16_ref_reports_to);
  add("lyra_rt_bit32_ref_reports_to", &lyra_rt_bit32_ref_reports_to);
  add("lyra_rt_bit64_ref_reports_to", &lyra_rt_bit64_ref_reports_to);
  add("lyra_rt_bit_wide_ref_reports_to", &lyra_rt_bit_wide_ref_reports_to);
  add("lyra_rt_logic8_ref_reports_to", &lyra_rt_logic8_ref_reports_to);
  add("lyra_rt_logic16_ref_reports_to", &lyra_rt_logic16_ref_reports_to);
  add("lyra_rt_logic32_ref_reports_to", &lyra_rt_logic32_ref_reports_to);
  add("lyra_rt_logic64_ref_reports_to", &lyra_rt_logic64_ref_reports_to);
  add("lyra_rt_logic_wide_ref_reports_to", &lyra_rt_logic_wide_ref_reports_to);
  add("lyra_rt_string_ref_reports_to", &lyra_rt_string_ref_reports_to);
  add("lyra_rt_real_ref_reports_to", &lyra_rt_real_ref_reports_to);
  add("lyra_rt_shortreal_ref_reports_to", &lyra_rt_shortreal_ref_reports_to);
  add("lyra_rt_unmanagedref_ref_reports_to",
      &lyra_rt_unmanagedref_ref_reports_to);
  add("lyra_rt_managedref_ref_reports_to", &lyra_rt_managedref_ref_reports_to);
  add("lyra_rt_laidout_ref_reports_to", &lyra_rt_laidout_ref_reports_to);
  add("lyra_rt_any_ref_reports_to", &lyra_rt_any_ref_reports_to);
  add("lyra_rt_bit8_resolved_net_reports_to",
      &lyra_rt_bit8_resolved_net_reports_to);
  add("lyra_rt_bit16_resolved_net_reports_to",
      &lyra_rt_bit16_resolved_net_reports_to);
  add("lyra_rt_bit32_resolved_net_reports_to",
      &lyra_rt_bit32_resolved_net_reports_to);
  add("lyra_rt_bit64_resolved_net_reports_to",
      &lyra_rt_bit64_resolved_net_reports_to);
  add("lyra_rt_bit_wide_resolved_net_reports_to",
      &lyra_rt_bit_wide_resolved_net_reports_to);
  add("lyra_rt_logic8_resolved_net_reports_to",
      &lyra_rt_logic8_resolved_net_reports_to);
  add("lyra_rt_logic16_resolved_net_reports_to",
      &lyra_rt_logic16_resolved_net_reports_to);
  add("lyra_rt_logic32_resolved_net_reports_to",
      &lyra_rt_logic32_resolved_net_reports_to);
  add("lyra_rt_logic64_resolved_net_reports_to",
      &lyra_rt_logic64_resolved_net_reports_to);
  add("lyra_rt_logic_wide_resolved_net_reports_to",
      &lyra_rt_logic_wide_resolved_net_reports_to);
  add("lyra_rt_string_unresolved_net_reports_to",
      &lyra_rt_string_unresolved_net_reports_to);
  add("lyra_rt_real_unresolved_net_reports_to",
      &lyra_rt_real_unresolved_net_reports_to);
  add("lyra_rt_shortreal_unresolved_net_reports_to",
      &lyra_rt_shortreal_unresolved_net_reports_to);
  add("lyra_rt_managedref_unresolved_net_reports_to",
      &lyra_rt_managedref_unresolved_net_reports_to);
  add("lyra_rt_laidout_resolved_net_reports_to",
      &lyra_rt_laidout_resolved_net_reports_to);
  add("lyra_rt_laidout_unresolved_net_reports_to",
      &lyra_rt_laidout_unresolved_net_reports_to);
  add("lyra_rt_bit8_resolved_net_refer", &lyra_rt_bit8_resolved_net_refer);
  add("lyra_rt_bit16_resolved_net_refer", &lyra_rt_bit16_resolved_net_refer);
  add("lyra_rt_bit32_resolved_net_refer", &lyra_rt_bit32_resolved_net_refer);
  add("lyra_rt_bit64_resolved_net_refer", &lyra_rt_bit64_resolved_net_refer);
  add("lyra_rt_bit_wide_resolved_net_refer",
      &lyra_rt_bit_wide_resolved_net_refer);
  add("lyra_rt_logic8_resolved_net_refer", &lyra_rt_logic8_resolved_net_refer);
  add("lyra_rt_logic16_resolved_net_refer",
      &lyra_rt_logic16_resolved_net_refer);
  add("lyra_rt_logic32_resolved_net_refer",
      &lyra_rt_logic32_resolved_net_refer);
  add("lyra_rt_logic64_resolved_net_refer",
      &lyra_rt_logic64_resolved_net_refer);
  add("lyra_rt_logic_wide_resolved_net_refer",
      &lyra_rt_logic_wide_resolved_net_refer);
  add("lyra_rt_laidout_resolved_net_refer",
      &lyra_rt_laidout_resolved_net_refer);
  add("lyra_rt_string_unresolved_net_refer",
      &lyra_rt_string_unresolved_net_refer);
  add("lyra_rt_real_unresolved_net_refer", &lyra_rt_real_unresolved_net_refer);
  add("lyra_rt_shortreal_unresolved_net_refer",
      &lyra_rt_shortreal_unresolved_net_refer);
  add("lyra_rt_managedref_unresolved_net_refer",
      &lyra_rt_managedref_unresolved_net_refer);
  add("lyra_rt_laidout_unresolved_net_refer",
      &lyra_rt_laidout_unresolved_net_refer);
  add("lyra_rt_designate_whole", &lyra_rt_designate_whole);
  add("lyra_rt_laidout_designate_element", &lyra_rt_laidout_designate_element);
  add("lyra_rt_laidout_dynamic_array_designate_element",
      &lyra_rt_laidout_dynamic_array_designate_element);
  add("lyra_rt_laidout_queue_designate_element",
      &lyra_rt_laidout_queue_designate_element);
  add("lyra_rt_laidout_assoc_designate_element",
      &lyra_rt_laidout_assoc_designate_element);
  add("lyra_rt_laidout_designate_component",
      &lyra_rt_laidout_designate_component);
  add("lyra_rt_laidout_designate_member", &lyra_rt_laidout_designate_member);
  add("lyra_rt_string_land", &lyra_rt_string_land);
  add("lyra_rt_laidout_land", &lyra_rt_laidout_land);
  add("lyra_rt_laidout_designated", &lyra_rt_laidout_designated);
  add("lyra_rt_laidout_moved", &lyra_rt_laidout_moved);
  add("lyra_rt_string_designation_set", &lyra_rt_string_designation_set);
  add("lyra_rt_bitvec_designation_set", &lyra_rt_bitvec_designation_set);
  add("lyra_rt_real_designation_set", &lyra_rt_real_designation_set);
  add("lyra_rt_shortreal_designation_set", &lyra_rt_shortreal_designation_set);
  add("lyra_rt_unmanagedref_designation_set",
      &lyra_rt_unmanagedref_designation_set);
  add("lyra_rt_laidout_designation_set", &lyra_rt_laidout_designation_set);
  add("lyra_rt_managedref_designation_set",
      &lyra_rt_managedref_designation_set);
}

// What a value publishes: entries named for a value domain, which are the
// storage a value of it lives in and the operations the language defines over
// it. An entry here names its domain, so gaining a domain adds entries rather
// than changing any.
void BindValueEntries(const auto& add) {
  add("lyra_rt_refer_storage", &lyra_rt_refer_storage);
  add("lyra_rt_refer_property", &lyra_rt_refer_property);
  add("lyra_rt_lease_object", &lyra_rt_lease_object);
  add("lyra_rt_leased_reference", &lyra_rt_leased_reference);
  add("lyra_rt_bind_own_value", &lyra_rt_bind_own_value);
  add("lyra_rt_unshare", &lyra_rt_unshare);
  add("lyra_rt_pin", &lyra_rt_pin);
  add("lyra_rt_bind_alias", &lyra_rt_bind_alias);
  add("lyra_rt_bind_reference", &lyra_rt_bind_reference);
  add("lyra_rt_drives_continuously", &lyra_rt_drives_continuously);
  add("lyra_rt_unwatched_contents", &lyra_rt_unwatched_contents);
  add("lyra_rt_unoverridden_contents", &lyra_rt_unoverridden_contents);
  add("lyra_rt_may_merge_writes", &lyra_rt_may_merge_writes);
  add("lyra_rt_cell_replace_part", &lyra_rt_cell_replace_part);
  add("lyra_rt_ref_replace_part", &lyra_rt_ref_replace_part);
  add("lyra_rt_bit8_cell_replace_bits", &lyra_rt_bit8_cell_replace_bits);
  add("lyra_rt_bit16_cell_replace_bits", &lyra_rt_bit16_cell_replace_bits);
  add("lyra_rt_bit32_cell_replace_bits", &lyra_rt_bit32_cell_replace_bits);
  add("lyra_rt_bit64_cell_replace_bits", &lyra_rt_bit64_cell_replace_bits);
  add("lyra_rt_bit_wide_cell_replace_bits",
      &lyra_rt_bit_wide_cell_replace_bits);
  add("lyra_rt_logic8_cell_replace_bits", &lyra_rt_logic8_cell_replace_bits);
  add("lyra_rt_logic16_cell_replace_bits", &lyra_rt_logic16_cell_replace_bits);
  add("lyra_rt_logic32_cell_replace_bits", &lyra_rt_logic32_cell_replace_bits);
  add("lyra_rt_logic64_cell_replace_bits", &lyra_rt_logic64_cell_replace_bits);
  add("lyra_rt_logic_wide_cell_replace_bits",
      &lyra_rt_logic_wide_cell_replace_bits);
  add("lyra_rt_bit8_ref_replace_bits", &lyra_rt_bit8_ref_replace_bits);
  add("lyra_rt_bit16_ref_replace_bits", &lyra_rt_bit16_ref_replace_bits);
  add("lyra_rt_bit32_ref_replace_bits", &lyra_rt_bit32_ref_replace_bits);
  add("lyra_rt_bit64_ref_replace_bits", &lyra_rt_bit64_ref_replace_bits);
  add("lyra_rt_bit_wide_ref_replace_bits", &lyra_rt_bit_wide_ref_replace_bits);
  add("lyra_rt_logic8_ref_replace_bits", &lyra_rt_logic8_ref_replace_bits);
  add("lyra_rt_logic16_ref_replace_bits", &lyra_rt_logic16_ref_replace_bits);
  add("lyra_rt_logic32_ref_replace_bits", &lyra_rt_logic32_ref_replace_bits);
  add("lyra_rt_logic64_ref_replace_bits", &lyra_rt_logic64_ref_replace_bits);
  add("lyra_rt_logic_wide_ref_replace_bits",
      &lyra_rt_logic_wide_ref_replace_bits);
  add("lyra_rt_string_cell_refer", &lyra_rt_string_cell_refer);
  add("lyra_rt_real_cell_refer", &lyra_rt_real_cell_refer);
  add("lyra_rt_shortreal_cell_refer", &lyra_rt_shortreal_cell_refer);
  add("lyra_rt_unmanagedref_cell_refer", &lyra_rt_unmanagedref_cell_refer);
  add("lyra_rt_managedref_cell_refer", &lyra_rt_managedref_cell_refer);
  add("lyra_rt_laidout_cell_refer", &lyra_rt_laidout_cell_refer);
  add("lyra_rt_laidout_refer_element", &lyra_rt_laidout_refer_element);
  add("lyra_rt_laidout_dynamic_array_refer_element",
      &lyra_rt_laidout_dynamic_array_refer_element);
  add("lyra_rt_laidout_queue_refer_element",
      &lyra_rt_laidout_queue_refer_element);
  add("lyra_rt_laidout_assoc_refer_element",
      &lyra_rt_laidout_assoc_refer_element);
  add("lyra_rt_laidout_dynamic_array_refer_element_leased",
      &lyra_rt_laidout_dynamic_array_refer_element_leased);
  add("lyra_rt_laidout_queue_refer_element_leased",
      &lyra_rt_laidout_queue_refer_element_leased);
  add("lyra_rt_laidout_assoc_refer_element_leased",
      &lyra_rt_laidout_assoc_refer_element_leased);
  add("lyra_rt_laidout_refer_component", &lyra_rt_laidout_refer_component);
  add("lyra_rt_string_ref_get", &lyra_rt_string_ref_get);
  add("lyra_rt_string_ref_set", &lyra_rt_string_ref_set);
  add("lyra_rt_string_ref_arm_sampling", &lyra_rt_string_ref_arm_sampling);
  add("lyra_rt_string_ref_sampled_get", &lyra_rt_string_ref_sampled_get);
  add("lyra_rt_real_ref_get", &lyra_rt_real_ref_get);
  add("lyra_rt_real_ref_set", &lyra_rt_real_ref_set);
  add("lyra_rt_real_ref_arm_sampling", &lyra_rt_real_ref_arm_sampling);
  add("lyra_rt_real_ref_sampled_get", &lyra_rt_real_ref_sampled_get);
  add("lyra_rt_shortreal_ref_get", &lyra_rt_shortreal_ref_get);
  add("lyra_rt_shortreal_ref_set", &lyra_rt_shortreal_ref_set);
  add("lyra_rt_shortreal_ref_arm_sampling",
      &lyra_rt_shortreal_ref_arm_sampling);
  add("lyra_rt_shortreal_ref_sampled_get", &lyra_rt_shortreal_ref_sampled_get);
  add("lyra_rt_unmanagedref_ref_get", &lyra_rt_unmanagedref_ref_get);
  add("lyra_rt_unmanagedref_ref_set", &lyra_rt_unmanagedref_ref_set);
  add("lyra_rt_unmanagedref_ref_arm_sampling",
      &lyra_rt_unmanagedref_ref_arm_sampling);
  add("lyra_rt_unmanagedref_ref_sampled_get",
      &lyra_rt_unmanagedref_ref_sampled_get);
  add("lyra_rt_managedref_ref_get", &lyra_rt_managedref_ref_get);
  add("lyra_rt_managedref_ref_set", &lyra_rt_managedref_ref_set);
  add("lyra_rt_managedref_ref_arm_sampling",
      &lyra_rt_managedref_ref_arm_sampling);
  add("lyra_rt_managedref_ref_sampled_get",
      &lyra_rt_managedref_ref_sampled_get);
  add("lyra_rt_laidout_ref_get", &lyra_rt_laidout_ref_get);
  add("lyra_rt_laidout_ref_set", &lyra_rt_laidout_ref_set);
  add("lyra_rt_laidout_ref_arm_sampling", &lyra_rt_laidout_ref_arm_sampling);
  add("lyra_rt_laidout_ref_begin_takeover",
      &lyra_rt_laidout_ref_begin_takeover);
  add("lyra_rt_laidout_ref_drive_takeover",
      &lyra_rt_laidout_ref_drive_takeover);
  add("lyra_rt_laidout_ref_end_takeover", &lyra_rt_laidout_ref_end_takeover);
  add("lyra_rt_laidout_ref_sampled_get", &lyra_rt_laidout_ref_sampled_get);
  add("lyra_rt_string_cell_get", &lyra_rt_string_cell_get);
  add("lyra_rt_string_cell_initialize", &lyra_rt_string_cell_initialize);
  add("lyra_rt_string_cell_set", &lyra_rt_string_cell_set);
  add("lyra_rt_bitvec_cell_get", &lyra_rt_bitvec_cell_get);
  add("lyra_rt_bitvec_cell_initialize", &lyra_rt_bitvec_cell_initialize);
  add("lyra_rt_bitvec_cell_set", &lyra_rt_bitvec_cell_set);
  add("lyra_rt_string_cell_arm_sampling", &lyra_rt_string_cell_arm_sampling);
  add("lyra_rt_string_cell_sampled_get", &lyra_rt_string_cell_sampled_get);
  add("lyra_rt_real_cell_get", &lyra_rt_real_cell_get);
  add("lyra_rt_real_cell_initialize", &lyra_rt_real_cell_initialize);
  add("lyra_rt_real_cell_set", &lyra_rt_real_cell_set);
  add("lyra_rt_real_cell_arm_sampling", &lyra_rt_real_cell_arm_sampling);
  add("lyra_rt_real_cell_sampled_get", &lyra_rt_real_cell_sampled_get);
  add("lyra_rt_shortreal_cell_get", &lyra_rt_shortreal_cell_get);
  add("lyra_rt_shortreal_cell_initialize", &lyra_rt_shortreal_cell_initialize);
  add("lyra_rt_shortreal_cell_set", &lyra_rt_shortreal_cell_set);
  add("lyra_rt_shortreal_cell_arm_sampling",
      &lyra_rt_shortreal_cell_arm_sampling);
  add("lyra_rt_shortreal_cell_sampled_get",
      &lyra_rt_shortreal_cell_sampled_get);
  add("lyra_rt_string_cell_begin_takeover",
      &lyra_rt_string_cell_begin_takeover);
  add("lyra_rt_string_cell_drive_takeover",
      &lyra_rt_string_cell_drive_takeover);
  add("lyra_rt_string_cell_end_takeover", &lyra_rt_string_cell_end_takeover);
  add("lyra_rt_string_ref_begin_takeover", &lyra_rt_string_ref_begin_takeover);
  add("lyra_rt_string_ref_drive_takeover", &lyra_rt_string_ref_drive_takeover);
  add("lyra_rt_string_ref_end_takeover", &lyra_rt_string_ref_end_takeover);
  add("lyra_rt_real_cell_begin_takeover", &lyra_rt_real_cell_begin_takeover);
  add("lyra_rt_real_cell_drive_takeover", &lyra_rt_real_cell_drive_takeover);
  add("lyra_rt_real_cell_end_takeover", &lyra_rt_real_cell_end_takeover);
  add("lyra_rt_real_ref_begin_takeover", &lyra_rt_real_ref_begin_takeover);
  add("lyra_rt_real_ref_drive_takeover", &lyra_rt_real_ref_drive_takeover);
  add("lyra_rt_real_ref_end_takeover", &lyra_rt_real_ref_end_takeover);
  add("lyra_rt_shortreal_cell_begin_takeover",
      &lyra_rt_shortreal_cell_begin_takeover);
  add("lyra_rt_shortreal_cell_drive_takeover",
      &lyra_rt_shortreal_cell_drive_takeover);
  add("lyra_rt_shortreal_cell_end_takeover",
      &lyra_rt_shortreal_cell_end_takeover);
  add("lyra_rt_shortreal_ref_begin_takeover",
      &lyra_rt_shortreal_ref_begin_takeover);
  add("lyra_rt_shortreal_ref_drive_takeover",
      &lyra_rt_shortreal_ref_drive_takeover);
  add("lyra_rt_shortreal_ref_end_takeover",
      &lyra_rt_shortreal_ref_end_takeover);
  add("lyra_rt_string_sampled_history_install",
      &lyra_rt_string_sampled_history_install);
  add("lyra_rt_string_sampled_history_push",
      &lyra_rt_string_sampled_history_push);
  add("lyra_rt_string_sampled_history_at", &lyra_rt_string_sampled_history_at);
  add("lyra_rt_real_sampled_history_install",
      &lyra_rt_real_sampled_history_install);
  add("lyra_rt_real_sampled_history_push", &lyra_rt_real_sampled_history_push);
  add("lyra_rt_real_sampled_history_at", &lyra_rt_real_sampled_history_at);
  add("lyra_rt_shortreal_sampled_history_install",
      &lyra_rt_shortreal_sampled_history_install);
  add("lyra_rt_shortreal_sampled_history_push",
      &lyra_rt_shortreal_sampled_history_push);
  add("lyra_rt_shortreal_sampled_history_at",
      &lyra_rt_shortreal_sampled_history_at);
  add("lyra_rt_laidout_sampled_history_install",
      &lyra_rt_laidout_sampled_history_install);
  add("lyra_rt_laidout_sampled_history_push",
      &lyra_rt_laidout_sampled_history_push);
  add("lyra_rt_laidout_sampled_history_at",
      &lyra_rt_laidout_sampled_history_at);
  add("lyra_rt_managedref_sampled_history_install",
      &lyra_rt_managedref_sampled_history_install);
  add("lyra_rt_managedref_sampled_history_push",
      &lyra_rt_managedref_sampled_history_push);
  add("lyra_rt_managedref_sampled_history_at",
      &lyra_rt_managedref_sampled_history_at);
  add("lyra_rt_unmanagedref_sampled_history_install",
      &lyra_rt_unmanagedref_sampled_history_install);
  add("lyra_rt_unmanagedref_sampled_history_push",
      &lyra_rt_unmanagedref_sampled_history_push);
  add("lyra_rt_unmanagedref_sampled_history_at",
      &lyra_rt_unmanagedref_sampled_history_at);
  add("lyra_rt_evaluation_table_install", &lyra_rt_evaluation_table_install);
  add("lyra_rt_evaluation_table_inner", &lyra_rt_evaluation_table_inner);
  add("lyra_rt_evaluation_table_keep_values",
      &lyra_rt_evaluation_table_keep_values);
  add("lyra_rt_evaluation_row_number", &lyra_rt_evaluation_row_number);
  add("lyra_rt_evaluation_table_lacks_room",
      &lyra_rt_evaluation_table_lacks_room);
  add("lyra_rt_evaluation_table_make_room",
      &lyra_rt_evaluation_table_make_room);
  add("lyra_rt_evaluation_table_standing_as",
      &lyra_rt_evaluation_table_standing_as);
  add("lyra_rt_evaluation_table_share", &lyra_rt_evaluation_table_share);
  add("lyra_rt_evaluation_table_blocks", &lyra_rt_evaluation_table_blocks);
  add("lyra_rt_evaluation_table_ask", &lyra_rt_evaluation_table_ask);
  add("lyra_rt_evaluation_table_begun_for",
      &lyra_rt_evaluation_table_begun_for);
  add("lyra_rt_evaluation_table_join", &lyra_rt_evaluation_table_join);
  add("lyra_rt_evaluation_table_begin", &lyra_rt_evaluation_table_begin);
  add("lyra_rt_evaluation_table_next_begun",
      &lyra_rt_evaluation_table_next_begun);
  add("lyra_rt_evaluation_table_run_for", &lyra_rt_evaluation_table_run_for);
  add("lyra_rt_evaluation_table_attempts_yet_to_run",
      &lyra_rt_evaluation_table_attempts_yet_to_run);
  add("lyra_rt_evaluation_table_askers", &lyra_rt_evaluation_table_askers);
  add("lyra_rt_evaluation_table_need", &lyra_rt_evaluation_table_need);
  add("lyra_rt_evaluation_table_need_from",
      &lyra_rt_evaluation_table_need_from);
  add("lyra_rt_evaluation_table_stand_under",
      &lyra_rt_evaluation_table_stand_under);
  add("lyra_rt_evaluation_table_standing_under",
      &lyra_rt_evaluation_table_standing_under);
  add("lyra_rt_evaluation_table_end_under",
      &lyra_rt_evaluation_table_end_under);
  add("lyra_rt_evaluation_table_begun_to_need",
      &lyra_rt_evaluation_table_begun_to_need);
  add("lyra_rt_evaluation_table_resolve", &lyra_rt_evaluation_table_resolve);
  add("lyra_rt_evaluation_table_resolve_as_it_stands",
      &lyra_rt_evaluation_table_resolve_as_it_stands);
  add("lyra_rt_evaluation_table_answer", &lyra_rt_evaluation_table_answer);
  add("lyra_rt_evaluation_table_begin_tick",
      &lyra_rt_evaluation_table_begin_tick);
  add("lyra_rt_evaluation_table_stand", &lyra_rt_evaluation_table_stand);
  add("lyra_rt_evaluation_table_begin_standing",
      &lyra_rt_evaluation_table_begin_standing);
  add("lyra_rt_evaluation_table_block", &lyra_rt_evaluation_table_block);
  add("lyra_rt_evaluation_table_wait", &lyra_rt_evaluation_table_wait);
  add("lyra_rt_evaluation_table_release", &lyra_rt_evaluation_table_release);
  add("lyra_rt_evaluation_table_waiting", &lyra_rt_evaluation_table_waiting);
  add("lyra_rt_evaluation_table_withdraw", &lyra_rt_evaluation_table_withdraw);
  add("lyra_rt_evaluation_table_evaluations",
      &lyra_rt_evaluation_table_evaluations);
  add("lyra_rt_evaluation_table_settle", &lyra_rt_evaluation_table_settle);
  add("lyra_rt_evaluation_table_asked", &lyra_rt_evaluation_table_asked);
  add("lyra_rt_evaluation_table_remaining",
      &lyra_rt_evaluation_table_remaining);
  add("lyra_rt_evaluation_table_sets", &lyra_rt_evaluation_table_sets);
  add("lyra_rt_tick_sets_clear", &lyra_rt_tick_sets_clear);
  add("lyra_rt_tick_sets_between", &lyra_rt_tick_sets_between);
  add("lyra_rt_tick_sets_union", &lyra_rt_tick_sets_union);
  add("lyra_rt_tick_sets_sum", &lyra_rt_tick_sets_sum);
  add("lyra_rt_tick_sets_repeated", &lyra_rt_tick_sets_repeated);
  add("lyra_rt_tick_sets_shared", &lyra_rt_tick_sets_shared);
  add("lyra_rt_tick_sets_later", &lyra_rt_tick_sets_later);
  add("lyra_rt_tick_sets_share_any", &lyra_rt_tick_sets_share_any);
  add("lyra_rt_string_value_cell_store", &lyra_rt_string_value_cell_store);
  add("lyra_rt_string_value_cell_load", &lyra_rt_string_value_cell_load);
  add("lyra_rt_assert", &lyra_rt_assert);
  add("lyra_rt_string_from_bits", &lyra_rt_string_from_bits);
  add("lyra_rt_string_from_literal_text", &lyra_rt_string_from_literal_text);
  add("lyra_rt_string_as_text", &lyra_rt_string_as_text);
  add("lyra_rt_string_count_bits", &lyra_rt_string_count_bits);
  add("lyra_rt_string_view", &lyra_rt_string_view);
  add("lyra_rt_string_cstr", &lyra_rt_string_cstr);
  add("lyra_rt_string_len", &lyra_rt_string_len);
  add("lyra_rt_string_getc", &lyra_rt_string_getc);
  add("lyra_rt_string_toupper", &lyra_rt_string_toupper);
  add("lyra_rt_string_tolower", &lyra_rt_string_tolower);
  add("lyra_rt_string_compare", &lyra_rt_string_compare);
  add("lyra_rt_string_icompare", &lyra_rt_string_icompare);
  add("lyra_rt_string_substr", &lyra_rt_string_substr);
  add("lyra_rt_string_atoi", &lyra_rt_string_atoi);
  add("lyra_rt_string_atohex", &lyra_rt_string_atohex);
  add("lyra_rt_string_atooct", &lyra_rt_string_atooct);
  add("lyra_rt_string_atobin", &lyra_rt_string_atobin);
  add("lyra_rt_string_atoreal", &lyra_rt_string_atoreal);
  add("lyra_rt_string_putc", &lyra_rt_string_putc);
  add("lyra_rt_string_itoa", &lyra_rt_string_itoa);
  add("lyra_rt_string_hextoa", &lyra_rt_string_hextoa);
  add("lyra_rt_string_octtoa", &lyra_rt_string_octtoa);
  add("lyra_rt_string_bintoa", &lyra_rt_string_bintoa);
  add("lyra_rt_string_realtoa", &lyra_rt_string_realtoa);
  add("lyra_rt_scan_string", &lyra_rt_scan_string);
  add("lyra_rt_byte_string_of_characters", &lyra_rt_byte_string_of_characters);
  add("lyra_rt_byte_string_to_bit_vec", &lyra_rt_byte_string_to_bit_vec);
  add("lyra_rt_byte_string_len", &lyra_rt_byte_string_len);
  add("lyra_rt_string_add", &lyra_rt_string_add);
  add("lyra_rt_replicate_string", &lyra_rt_replicate_string);
  add("lyra_rt_string_concat", &lyra_rt_string_concat);
  add("lyra_rt_string_eq", &lyra_rt_string_eq);
  add("lyra_rt_string_case_equal", &lyra_rt_string_case_equal);
  add("lyra_rt_string_ne", &lyra_rt_string_ne);
  add("lyra_rt_string_lt", &lyra_rt_string_lt);
  add("lyra_rt_string_le", &lyra_rt_string_le);
  add("lyra_rt_string_gt", &lyra_rt_string_gt);
  add("lyra_rt_string_ge", &lyra_rt_string_ge);
  add("lyra_rt_format_spec_make", &lyra_rt_format_spec_make);
  add("lyra_rt_integral_print_item_make", &lyra_rt_integral_print_item_make);
  add("lyra_rt_string_print_item_make", &lyra_rt_string_print_item_make);
  add("lyra_rt_bitvec_print_item_make", &lyra_rt_bitvec_print_item_make);
  add("lyra_rt_wildcard_index_print_item_make",
      &lyra_rt_wildcard_index_print_item_make);
  add("lyra_rt_unmanagedref_print_item_make",
      &lyra_rt_unmanagedref_print_item_make);
  add("lyra_rt_managedref_print_item_make",
      &lyra_rt_managedref_print_item_make);
  add("lyra_rt_format_runtime", &lyra_rt_format_runtime);
  add("lyra_rt_format_runtime_as_string", &lyra_rt_format_runtime_as_string);
  add("lyra_rt_integral_format_arg_make", &lyra_rt_integral_format_arg_make);
  add("lyra_rt_string_format_arg_make", &lyra_rt_string_format_arg_make);
  add("lyra_rt_patterned_format_arg_make", &lyra_rt_patterned_format_arg_make);
  add("lyra_rt_net_format_arg_make", &lyra_rt_net_format_arg_make);
  add("lyra_rt_rendered_format_arg_make", &lyra_rt_rendered_format_arg_make);
  add("lyra_rt_characters_format_arg_make",
      &lyra_rt_characters_format_arg_make);
  add("lyra_rt_record_format_arg_make", &lyra_rt_record_format_arg_make);
  add("lyra_rt_empty_format_arg_make", &lyra_rt_empty_format_arg_make);
  add("lyra_rt_unmanagedref_format_arg_make",
      &lyra_rt_unmanagedref_format_arg_make);
  add("lyra_rt_managedref_format_arg_make",
      &lyra_rt_managedref_format_arg_make);
  add("lyra_rt_write_canonical_bit_vec", &lyra_rt_write_canonical_bit_vec);
  add("lyra_rt_write_canonical_logic_vec", &lyra_rt_write_canonical_logic_vec);
  add("lyra_rt_to_sv_logic", &lyra_rt_to_sv_logic);
  add("lyra_rt_dpi_open_array_make", &lyra_rt_dpi_open_array_make);
  add("lyra_rt_dpi_open_array_append_subarray",
      &lyra_rt_dpi_open_array_append_subarray);
  add("lyra_rt_dpi_open_array_allocate", &lyra_rt_dpi_open_array_allocate);
  add("lyra_rt_dpi_open_array_handle", &lyra_rt_dpi_open_array_handle);
  add("lyra_rt_source_location_scope_make",
      &lyra_rt_source_location_scope_make);
  add("lyra_rt_string_destroy", &lyra_rt_string_destroy);
  add("lyra_rt_bitvec_destroy", &lyra_rt_bitvec_destroy);
  add("lyra_rt_byte_string_destroy", &lyra_rt_byte_string_destroy);
  add("lyra_rt_managedref_destroy", &lyra_rt_managedref_destroy);
  add("lyra_rt_hierarchy_segment_destroy", &lyra_rt_hierarchy_segment_destroy);
  add("lyra_rt_trigger_destroy", &lyra_rt_trigger_destroy);
  add("lyra_rt_observation_destroy", &lyra_rt_observation_destroy);
  add("lyra_rt_access_report_destroy", &lyra_rt_access_report_destroy);
  add("lyra_rt_delay_wait_destroy", &lyra_rt_delay_wait_destroy);
  add("lyra_rt_named_region_wait_destroy", &lyra_rt_named_region_wait_destroy);
  add("lyra_rt_join_wait_destroy", &lyra_rt_join_wait_destroy);
  add("lyra_rt_wait_fork_wait_destroy", &lyra_rt_wait_fork_wait_destroy);
  add("lyra_rt_standing_wait_destroy", &lyra_rt_standing_wait_destroy);
  add("lyra_rt_standing_condition_wait_destroy",
      &lyra_rt_standing_condition_wait_destroy);
  add("lyra_rt_per_interval_wait_destroy", &lyra_rt_per_interval_wait_destroy);
  add("lyra_rt_continuous_wait_destroy", &lyra_rt_continuous_wait_destroy);
  add("lyra_rt_recollecting_event_wait_destroy",
      &lyra_rt_recollecting_event_wait_destroy);
  add("lyra_rt_recollecting_condition_wait_destroy",
      &lyra_rt_recollecting_condition_wait_destroy);
  add("lyra_rt_event_order_wait_destroy", &lyra_rt_event_order_wait_destroy);
  add("lyra_rt_process_termination_wait_destroy",
      &lyra_rt_process_termination_wait_destroy);
  add("lyra_rt_foreign_task_call_wait_destroy",
      &lyra_rt_foreign_task_call_wait_destroy);
  add("lyra_rt_property_evaluation_wait_destroy",
      &lyra_rt_property_evaluation_wait_destroy);
  add("lyra_rt_dpi_open_array_destroy", &lyra_rt_dpi_open_array_destroy);
  add("lyra_rt_memory_words_destroy", &lyra_rt_memory_words_destroy);
  add("lyra_rt_source_location_scope_destroy",
      &lyra_rt_source_location_scope_destroy);
  add("lyra_rt_cancellable_call_destroy", &lyra_rt_cancellable_call_destroy);
  add("lyra_rt_channel_cancellation_destroy",
      &lyra_rt_channel_cancellation_destroy);
  add("lyra_rt_shared_pointer_destroy", &lyra_rt_shared_pointer_destroy);
  add("lyra_rt_weak_reference_destroy", &lyra_rt_weak_reference_destroy);
  add("lyra_rt_open_write_destroy", &lyra_rt_open_write_destroy);
  add("lyra_rt_object_write_destroy", &lyra_rt_object_write_destroy);
  add("lyra_rt_leased_reference_destroy", &lyra_rt_leased_reference_destroy);
  add("lyra_rt_string_assign", &lyra_rt_string_assign);
  add("lyra_rt_bitvec_assign", &lyra_rt_bitvec_assign);
  add("lyra_rt_managedref_assign", &lyra_rt_managedref_assign);
  add("lyra_rt_weak_reference_assign", &lyra_rt_weak_reference_assign);
  add("lyra_rt_element_default", &lyra_rt_element_default);
  add("lyra_rt_discarded_write", &lyra_rt_discarded_write);
  add("lyra_rt_string_copy", &lyra_rt_string_copy);
  add("lyra_rt_bitvec_copy", &lyra_rt_bitvec_copy);
  add("lyra_rt_byte_string_copy", &lyra_rt_byte_string_copy);
  add("lyra_rt_managedref_copy", &lyra_rt_managedref_copy);
  add("lyra_rt_shared_pointer_copy", &lyra_rt_shared_pointer_copy);
  add("lyra_rt_leased_reference_copy", &lyra_rt_leased_reference_copy);
  add("lyra_rt_hierarchy_segment_copy", &lyra_rt_hierarchy_segment_copy);
  add("lyra_rt_trigger_copy", &lyra_rt_trigger_copy);
  add("lyra_rt_observation_copy", &lyra_rt_observation_copy);
  add("lyra_rt_dpi_open_array_copy", &lyra_rt_dpi_open_array_copy);
  add("lyra_rt_channel_cancellation_copy", &lyra_rt_channel_cancellation_copy);
  add("lyra_rt_weak_reference_copy", &lyra_rt_weak_reference_copy);
  add("lyra_rt_string_relocate", &lyra_rt_string_relocate);
  add("lyra_rt_bitvec_relocate", &lyra_rt_bitvec_relocate);
  add("lyra_rt_byte_string_relocate", &lyra_rt_byte_string_relocate);
  add("lyra_rt_managedref_relocate", &lyra_rt_managedref_relocate);
  add("lyra_rt_shared_pointer_relocate", &lyra_rt_shared_pointer_relocate);
  add("lyra_rt_hierarchy_segment_relocate",
      &lyra_rt_hierarchy_segment_relocate);
  add("lyra_rt_trigger_relocate", &lyra_rt_trigger_relocate);
  add("lyra_rt_observation_relocate", &lyra_rt_observation_relocate);
  add("lyra_rt_access_report_relocate", &lyra_rt_access_report_relocate);
  add("lyra_rt_dpi_open_array_relocate", &lyra_rt_dpi_open_array_relocate);
  add("lyra_rt_channel_cancellation_relocate",
      &lyra_rt_channel_cancellation_relocate);
  add("lyra_rt_weak_reference_relocate", &lyra_rt_weak_reference_relocate);
  add("lyra_rt_real_case_equal", &lyra_rt_real_case_equal);
  add("lyra_rt_real_pow", &lyra_rt_real_pow);
  add("lyra_rt_real_to_integral", &lyra_rt_real_to_integral);
  add("lyra_rt_real_truncate", &lyra_rt_real_truncate);
  add("lyra_rt_real_to_bits", &lyra_rt_real_to_bits);
  add("lyra_rt_real_from_bits", &lyra_rt_real_from_bits);
  add("lyra_rt_real_ln", &lyra_rt_real_ln);
  add("lyra_rt_real_log10", &lyra_rt_real_log10);
  add("lyra_rt_real_exp", &lyra_rt_real_exp);
  add("lyra_rt_real_sqrt", &lyra_rt_real_sqrt);
  add("lyra_rt_real_floor", &lyra_rt_real_floor);
  add("lyra_rt_real_ceil", &lyra_rt_real_ceil);
  add("lyra_rt_real_sin", &lyra_rt_real_sin);
  add("lyra_rt_real_cos", &lyra_rt_real_cos);
  add("lyra_rt_real_tan", &lyra_rt_real_tan);
  add("lyra_rt_real_asin", &lyra_rt_real_asin);
  add("lyra_rt_real_acos", &lyra_rt_real_acos);
  add("lyra_rt_real_atan", &lyra_rt_real_atan);
  add("lyra_rt_real_atan2", &lyra_rt_real_atan2);
  add("lyra_rt_real_hypot", &lyra_rt_real_hypot);
  add("lyra_rt_real_sinh", &lyra_rt_real_sinh);
  add("lyra_rt_real_cosh", &lyra_rt_real_cosh);
  add("lyra_rt_real_tanh", &lyra_rt_real_tanh);
  add("lyra_rt_real_asinh", &lyra_rt_real_asinh);
  add("lyra_rt_real_acosh", &lyra_rt_real_acosh);
  add("lyra_rt_real_atanh", &lyra_rt_real_atanh);
  add("lyra_rt_real_from_integral", &lyra_rt_real_from_integral);
  add("lyra_rt_real_convert_from_shortreal",
      &lyra_rt_real_convert_from_shortreal);
  add("lyra_rt_real_convert_from_real", &lyra_rt_real_convert_from_real);
  add("lyra_rt_real_value_cell_store", &lyra_rt_real_value_cell_store);
  add("lyra_rt_real_value_cell_load", &lyra_rt_real_value_cell_load);
  add("lyra_rt_real_print_item_make", &lyra_rt_real_print_item_make);
  add("lyra_rt_real_format_arg_make", &lyra_rt_real_format_arg_make);
  add("lyra_rt_shortreal_case_equal", &lyra_rt_shortreal_case_equal);
  add("lyra_rt_shortreal_pow", &lyra_rt_shortreal_pow);
  add("lyra_rt_shortreal_to_integral", &lyra_rt_shortreal_to_integral);
  add("lyra_rt_shortreal_to_bits", &lyra_rt_shortreal_to_bits);
  add("lyra_rt_shortreal_from_bits", &lyra_rt_shortreal_from_bits);
  add("lyra_rt_shortreal_from_integral", &lyra_rt_shortreal_from_integral);
  add("lyra_rt_shortreal_convert_from_real",
      &lyra_rt_shortreal_convert_from_real);
  add("lyra_rt_shortreal_value_cell_store",
      &lyra_rt_shortreal_value_cell_store);
  add("lyra_rt_shortreal_value_cell_load", &lyra_rt_shortreal_value_cell_load);
  add("lyra_rt_shortreal_print_item_make", &lyra_rt_shortreal_print_item_make);
  add("lyra_rt_shortreal_format_arg_make", &lyra_rt_shortreal_format_arg_make);
  add("lyra_rt_unmanagedref_case_equal", &lyra_rt_unmanagedref_case_equal);
  add("lyra_rt_unmanagedref_value_cell_store",
      &lyra_rt_unmanagedref_value_cell_store);
  add("lyra_rt_unmanagedref_value_cell_load",
      &lyra_rt_unmanagedref_value_cell_load);
  add("lyra_rt_unmanagedref_cell_get", &lyra_rt_unmanagedref_cell_get);
  add("lyra_rt_unmanagedref_cell_initialize",
      &lyra_rt_unmanagedref_cell_initialize);
  add("lyra_rt_unmanagedref_cell_set", &lyra_rt_unmanagedref_cell_set);
  add("lyra_rt_unmanagedref_cell_arm_sampling",
      &lyra_rt_unmanagedref_cell_arm_sampling);
  add("lyra_rt_unmanagedref_cell_sampled_get",
      &lyra_rt_unmanagedref_cell_sampled_get);
  add("lyra_rt_managedref_value_cell_store",
      &lyra_rt_managedref_value_cell_store);
  add("lyra_rt_managedref_value_cell_load",
      &lyra_rt_managedref_value_cell_load);
  add("lyra_rt_managedref_cell_get", &lyra_rt_managedref_cell_get);
  add("lyra_rt_managedref_cell_initialize",
      &lyra_rt_managedref_cell_initialize);
  add("lyra_rt_managedref_cell_set", &lyra_rt_managedref_cell_set);
  add("lyra_rt_managedref_cell_arm_sampling",
      &lyra_rt_managedref_cell_arm_sampling);
  add("lyra_rt_managedref_cell_sampled_get",
      &lyra_rt_managedref_cell_sampled_get);
  add("lyra_rt_managedref_cell_begin_takeover",
      &lyra_rt_managedref_cell_begin_takeover);
  add("lyra_rt_managedref_cell_drive_takeover",
      &lyra_rt_managedref_cell_drive_takeover);
  add("lyra_rt_managedref_cell_end_takeover",
      &lyra_rt_managedref_cell_end_takeover);
  add("lyra_rt_managedref_ref_begin_takeover",
      &lyra_rt_managedref_ref_begin_takeover);
  add("lyra_rt_managedref_ref_drive_takeover",
      &lyra_rt_managedref_ref_drive_takeover);
  add("lyra_rt_managedref_ref_end_takeover",
      &lyra_rt_managedref_ref_end_takeover);
  add("lyra_rt_managedref_eq", &lyra_rt_managedref_eq);
  add("lyra_rt_managedref_ne", &lyra_rt_managedref_ne);
  add("lyra_rt_managedref_case_equal", &lyra_rt_managedref_case_equal);
  add("lyra_rt_managedref_to_bool", &lyra_rt_managedref_to_bool);
  add("lyra_rt_process_self", &lyra_rt_process_self);
  add("lyra_rt_process_status", &lyra_rt_process_status);
  add("lyra_rt_process_kill", &lyra_rt_process_kill);
  add("lyra_rt_process_await", &lyra_rt_process_await);
  add("lyra_rt_process_suspend", &lyra_rt_process_suspend);
  add("lyra_rt_process_resume", &lyra_rt_process_resume);
  add("lyra_rt_object_srandom", &lyra_rt_object_srandom);
  add("lyra_rt_object_get_randstate", &lyra_rt_object_get_randstate);
  add("lyra_rt_object_set_randstate", &lyra_rt_object_set_randstate);
  add("lyra_rt_clone_object", &lyra_rt_clone_object);
  add("lyra_rt_builtin_pre_randomize", &lyra_rt_builtin_pre_randomize);
  add("lyra_rt_builtin_post_randomize", &lyra_rt_builtin_post_randomize);
  add("lyra_rt_object_pre_randomize", &lyra_rt_object_pre_randomize);
  add("lyra_rt_object_post_randomize", &lyra_rt_object_post_randomize);
  add("lyra_rt_weak_downgrade", &lyra_rt_weak_downgrade);
  add("lyra_rt_weak_upgrade", &lyra_rt_weak_upgrade);
  add("lyra_rt_weak_refers_to", &lyra_rt_weak_refers_to);
  add("lyra_rt_object_identity", &lyra_rt_object_identity);
  add("lyra_rt_randomize_object", &lyra_rt_randomize_object);
  add("lyra_rt_randomize_object_listed", &lyra_rt_randomize_object_listed);
  add("lyra_rt_randomize_scope", &lyra_rt_randomize_scope);
  add("lyra_rt_randomize_list_part", &lyra_rt_randomize_list_part);
  add("lyra_rt_randomize_list_bits", &lyra_rt_randomize_list_bits);
  add("lyra_rt_randomize_list_bits_randc", &lyra_rt_randomize_list_bits_randc);
  add("lyra_rt_randomize_reach_objects", &lyra_rt_randomize_reach_objects);
  add("lyra_rt_randomize_constrain", &lyra_rt_randomize_constrain);
  add("lyra_rt_randomize_finish", &lyra_rt_randomize_finish);
  add("lyra_rt_constraint_members", &lyra_rt_constraint_members);
  add("lyra_rt_constraint_rand", &lyra_rt_constraint_rand);
  add("lyra_rt_constraint_randc", &lyra_rt_constraint_randc);
  add("lyra_rt_random_walk_mode", &lyra_rt_random_walk_mode);
  add("lyra_rt_random_walk_array", &lyra_rt_random_walk_array);
  add("lyra_rt_random_walk_resizable_array",
      &lyra_rt_random_walk_resizable_array);
  add("lyra_rt_random_walk_enter", &lyra_rt_random_walk_enter);
  add("lyra_rt_random_walk_enter_entry", &lyra_rt_random_walk_enter_entry);
  add("lyra_rt_random_walk_enter_member", &lyra_rt_random_walk_enter_member);
  add("lyra_rt_random_walk_members", &lyra_rt_random_walk_members);
  add("lyra_rt_random_walk_visits_values", &lyra_rt_random_walk_visits_values);
  add("lyra_rt_random_walk_leave", &lyra_rt_random_walk_leave);
  add("lyra_rt_random_walk_leaf", &lyra_rt_random_walk_leaf);
  add("lyra_rt_random_walk_end", &lyra_rt_random_walk_end);
  add("lyra_rt_constraint_variable", &lyra_rt_constraint_variable);
  add("lyra_rt_constraint_constant", &lyra_rt_constraint_constant);
  add("lyra_rt_randomize_nested", &lyra_rt_randomize_nested);
  add("lyra_rt_constraint_block_enabled", &lyra_rt_constraint_block_enabled);
  add("lyra_rt_static_constraint_block_enabled",
      &lyra_rt_static_constraint_block_enabled);
  add("lyra_rt_constraint_negate", &lyra_rt_constraint_negate);
  add("lyra_rt_constraint_bitwise_not", &lyra_rt_constraint_bitwise_not);
  add("lyra_rt_constraint_reduce_and", &lyra_rt_constraint_reduce_and);
  add("lyra_rt_constraint_reduce_or", &lyra_rt_constraint_reduce_or);
  add("lyra_rt_constraint_reduce_xor", &lyra_rt_constraint_reduce_xor);
  add("lyra_rt_constraint_count_ones", &lyra_rt_constraint_count_ones);
  add("lyra_rt_constraint_ceiling_log2", &lyra_rt_constraint_ceiling_log2);
  add("lyra_rt_constraint_logical_not", &lyra_rt_constraint_logical_not);
  add("lyra_rt_constraint_add", &lyra_rt_constraint_add);
  add("lyra_rt_constraint_subtract", &lyra_rt_constraint_subtract);
  add("lyra_rt_constraint_multiply", &lyra_rt_constraint_multiply);
  add("lyra_rt_constraint_divide", &lyra_rt_constraint_divide);
  add("lyra_rt_constraint_remainder", &lyra_rt_constraint_remainder);
  add("lyra_rt_constraint_bitwise_and", &lyra_rt_constraint_bitwise_and);
  add("lyra_rt_constraint_bitwise_or", &lyra_rt_constraint_bitwise_or);
  add("lyra_rt_constraint_bitwise_xor", &lyra_rt_constraint_bitwise_xor);
  add("lyra_rt_constraint_shift_left", &lyra_rt_constraint_shift_left);
  add("lyra_rt_constraint_shift_right", &lyra_rt_constraint_shift_right);
  add("lyra_rt_constraint_equal", &lyra_rt_constraint_equal);
  add("lyra_rt_constraint_less", &lyra_rt_constraint_less);
  add("lyra_rt_constraint_logical_and", &lyra_rt_constraint_logical_and);
  add("lyra_rt_constraint_logical_or", &lyra_rt_constraint_logical_or);
  add("lyra_rt_constraint_concatenate", &lyra_rt_constraint_concatenate);
  add("lyra_rt_constraint_select", &lyra_rt_constraint_select);
  add("lyra_rt_constraint_resize", &lyra_rt_constraint_resize);
  add("lyra_rt_constraint_slice", &lyra_rt_constraint_slice);
  add("lyra_rt_constraint_reverse_blocks", &lyra_rt_constraint_reverse_blocks);
  add("lyra_rt_constraint_membership", &lyra_rt_constraint_membership);
  add("lyra_rt_constraint_membership_value",
      &lyra_rt_constraint_membership_value);
  add("lyra_rt_constraint_membership_holds",
      &lyra_rt_constraint_membership_holds);
  add("lyra_rt_constraint_chooses", &lyra_rt_constraint_chooses);
  add("lyra_rt_constraint_held_value", &lyra_rt_constraint_held_value);
  add("lyra_rt_constraint_primary_bits", &lyra_rt_constraint_primary_bits);
  add("lyra_rt_constraint_primary_size", &lyra_rt_constraint_primary_size);
  add("lyra_rt_constraint_primary_elements",
      &lyra_rt_constraint_primary_elements);
  add("lyra_rt_constraint_primary_every_part",
      &lyra_rt_constraint_primary_every_part);
  add("lyra_rt_constraint_primary_no_part",
      &lyra_rt_constraint_primary_no_part);
  add("lyra_rt_constraint_primary_placed_by",
      &lyra_rt_constraint_primary_placed_by);
  add("lyra_rt_constraint_primary_may_be", &lyra_rt_constraint_primary_may_be);
  add("lyra_rt_constraint_no_object", &lyra_rt_constraint_no_object);
  add("lyra_rt_constraint_no_interface", &lyra_rt_constraint_no_interface);
  add("lyra_rt_constraint_no_element", &lyra_rt_constraint_no_element);
  add("lyra_rt_constraint_wrong_tag", &lyra_rt_constraint_wrong_tag);
  add("lyra_rt_constraint_size_open", &lyra_rt_constraint_size_open);
  add("lyra_rt_constraint_holds", &lyra_rt_constraint_holds);
  add("lyra_rt_constraint_past_storage", &lyra_rt_constraint_past_storage);
  add("lyra_rt_constraint_unknown", &lyra_rt_constraint_unknown);
  add("lyra_rt_constraint_iterate", &lyra_rt_constraint_iterate);
  add("lyra_rt_constraint_enter_iteration",
      &lyra_rt_constraint_enter_iteration);
  add("lyra_rt_constraint_leave_iteration",
      &lyra_rt_constraint_leave_iteration);
  add("lyra_rt_constraint_enter_assumption",
      &lyra_rt_constraint_enter_assumption);
  add("lyra_rt_constraint_leave_assumption",
      &lyra_rt_constraint_leave_assumption);
  add("lyra_rt_constraint_past_end_fails", &lyra_rt_constraint_past_end_fails);
  add("lyra_rt_constraint_admits", &lyra_rt_constraint_admits);
  add("lyra_rt_constraint_held_as", &lyra_rt_constraint_held_as);
  add("lyra_rt_constraint_unselected", &lyra_rt_constraint_unselected);
  add("lyra_rt_constraint_require", &lyra_rt_constraint_require);
  add("lyra_rt_constraint_prefer", &lyra_rt_constraint_prefer);
  add("lyra_rt_constraint_disable_soft", &lyra_rt_constraint_disable_soft);
  add("lyra_rt_constraint_solve_before", &lyra_rt_constraint_solve_before);
  add("lyra_rt_constraint_distribution", &lyra_rt_constraint_distribution);
  add("lyra_rt_constraint_distribution_item",
      &lyra_rt_constraint_distribution_item);
  add("lyra_rt_constraint_distribution_default",
      &lyra_rt_constraint_distribution_default);
  add("lyra_rt_constraint_distribution_require",
      &lyra_rt_constraint_distribution_require);
  add("lyra_rt_constraint_distribution_prefer",
      &lyra_rt_constraint_distribution_prefer);
  add("lyra_rt_constraint_unique_set", &lyra_rt_constraint_unique_set);
  add("lyra_rt_constraint_unique_member", &lyra_rt_constraint_unique_member);
  add("lyra_rt_constraint_unique_require", &lyra_rt_constraint_unique_require);
  add("lyra_rt_constraint_array_size", &lyra_rt_constraint_array_size);
  add("lyra_rt_constraint_computation", &lyra_rt_constraint_computation);
  add("lyra_rt_constraint_computation_reads",
      &lyra_rt_constraint_computation_reads);
  add("lyra_rt_constraint_computation_ready",
      &lyra_rt_constraint_computation_ready);
  add("lyra_rt_constraint_computation_unknown",
      &lyra_rt_constraint_computation_unknown);
  add("lyra_rt_constraint_known", &lyra_rt_constraint_known);
  add("lyra_rt_constraint_unnamed_part", &lyra_rt_constraint_unnamed_part);
  add("lyra_rt_randomize_next_step", &lyra_rt_randomize_next_step);
  add("lyra_rt_rand_mode_begin", &lyra_rt_rand_mode_begin);
  add("lyra_rt_rand_mode_set", &lyra_rt_rand_mode_set);
  add("lyra_rt_rand_mode_get", &lyra_rt_rand_mode_get);
  add("lyra_rt_object_rand_mode_set", &lyra_rt_object_rand_mode_set);
  add("lyra_rt_constraint_mode_set", &lyra_rt_constraint_mode_set);
  add("lyra_rt_constraint_mode_get", &lyra_rt_constraint_mode_get);
  add("lyra_rt_object_constraint_mode_set",
      &lyra_rt_object_constraint_mode_set);
  add("lyra_rt_static_constraint_mode_set",
      &lyra_rt_static_constraint_mode_set);
  add("lyra_rt_static_constraint_mode_get",
      &lyra_rt_static_constraint_mode_get);
  add("lyra_rt_laidout_cell_initialize", &lyra_rt_laidout_cell_initialize);
  add("lyra_rt_laidout_cell_set", &lyra_rt_laidout_cell_set);
  add("lyra_rt_laidout_cell_arm_sampling", &lyra_rt_laidout_cell_arm_sampling);
  add("lyra_rt_laidout_cell_begin_takeover",
      &lyra_rt_laidout_cell_begin_takeover);
  add("lyra_rt_laidout_cell_drive_takeover",
      &lyra_rt_laidout_cell_drive_takeover);
  add("lyra_rt_laidout_cell_end_takeover", &lyra_rt_laidout_cell_end_takeover);
  add("lyra_rt_laidout_cell_sampled_get", &lyra_rt_laidout_cell_sampled_get);
  add("lyra_rt_dynamic_array_construct", &lyra_rt_dynamic_array_construct);
  add("lyra_rt_dynamic_array_generation", &lyra_rt_dynamic_array_generation);
  add("lyra_rt_dynamic_array_adopt", &lyra_rt_dynamic_array_adopt);
  add("lyra_rt_dynamic_array_let_go", &lyra_rt_dynamic_array_let_go);
  add("lyra_rt_dynamic_array_free", &lyra_rt_dynamic_array_free);
  add("lyra_rt_queue_construct", &lyra_rt_queue_construct);
  add("lyra_rt_queue_reserve", &lyra_rt_queue_reserve);
  add("lyra_rt_queue_commit", &lyra_rt_queue_commit);
  add("lyra_rt_queue_free_ring", &lyra_rt_queue_free_ring);
  add("lyra_rt_queue_adopt", &lyra_rt_queue_adopt);
  add("lyra_rt_queue_reverse", &lyra_rt_queue_reverse);
  add("lyra_rt_recycler_allocate", &lyra_rt_recycler_allocate);
  add("lyra_rt_default_placement_new", &lyra_rt_default_placement_new);
  add("lyra_rt_queue_grew_past_its_bound", &lyra_rt_queue_grew_past_its_bound);
  add("lyra_rt_queue_written_at_an_invalid_index",
      &lyra_rt_queue_written_at_an_invalid_index);
  add("lyra_rt_assoc_read_at_an_invalid_index",
      &lyra_rt_assoc_read_at_an_invalid_index);
  add("lyra_rt_assoc_read_at_a_missing_entry",
      &lyra_rt_assoc_read_at_a_missing_entry);
  add("lyra_rt_assoc_written_at_an_invalid_index",
      &lyra_rt_assoc_written_at_an_invalid_index);
  add("lyra_rt_queue_unlink", &lyra_rt_queue_unlink);
  add("lyra_rt_queue_apply_order", &lyra_rt_queue_apply_order);
  add("lyra_rt_laidout_repeat", &lyra_rt_laidout_repeat);
  add("lyra_rt_assoc_construct", &lyra_rt_assoc_construct);
  add("lyra_rt_assoc_find", &lyra_rt_assoc_find);
  add("lyra_rt_assoc_prepare", &lyra_rt_assoc_prepare);
  add("lyra_rt_assoc_index_of", &lyra_rt_assoc_index_of);
  add("lyra_rt_assoc_commit", &lyra_rt_assoc_commit);
  add("lyra_rt_assoc_remove", &lyra_rt_assoc_remove);
  add("lyra_rt_assoc_clear", &lyra_rt_assoc_clear);
  add("lyra_rt_assoc_core_first", &lyra_rt_assoc_core_first);
  add("lyra_rt_assoc_core_last", &lyra_rt_assoc_core_last);
  add("lyra_rt_assoc_core_next", &lyra_rt_assoc_core_next);
  add("lyra_rt_assoc_core_previous", &lyra_rt_assoc_core_previous);
  add("lyra_rt_assoc_after", &lyra_rt_assoc_after);
  add("lyra_rt_assoc_before", &lyra_rt_assoc_before);
  add("lyra_rt_assoc_prepare_default", &lyra_rt_assoc_prepare_default);
  add("lyra_rt_assoc_set_default", &lyra_rt_assoc_set_default);
  add("lyra_rt_assoc_core_stated_default", &lyra_rt_assoc_core_stated_default);
  add("lyra_rt_assoc_end", &lyra_rt_assoc_end);
  add("lyra_rt_assoc_adopt", &lyra_rt_assoc_adopt);
  add("lyra_rt_wildcard_index_has_unknown",
      &lyra_rt_wildcard_index_has_unknown);
  add("lyra_rt_string_bitstream_width", &lyra_rt_string_bitstream_width);
  add("lyra_rt_from_bitstream", &lyra_rt_from_bitstream);
  add("lyra_rt_read_mem", &lyra_rt_read_mem);
  add("lyra_rt_read_enumerated_mem", &lyra_rt_read_enumerated_mem);
  add("lyra_rt_write_mem", &lyra_rt_write_mem);
  add("lyra_rt_memory_words_read_grid", &lyra_rt_memory_words_read_grid);
  add("lyra_rt_memory_words_read_dense", &lyra_rt_memory_words_read_dense);
  add("lyra_rt_memory_words_read_keyed", &lyra_rt_memory_words_read_keyed);
  add("lyra_rt_memory_words_plan_grid", &lyra_rt_memory_words_plan_grid);
  add("lyra_rt_memory_words_plan_dense", &lyra_rt_memory_words_plan_dense);
  add("lyra_rt_memory_words_plan_keyed", &lyra_rt_memory_words_plan_keyed);
  add("lyra_rt_memory_words_count", &lyra_rt_memory_words_count);
  add("lyra_rt_memory_words_ordinal", &lyra_rt_memory_words_ordinal);
  add("lyra_rt_memory_words_key", &lyra_rt_memory_words_key);
  add("lyra_rt_memory_words_bytes_read", &lyra_rt_memory_words_bytes_read);
  add("lyra_rt_memory_words_word", &lyra_rt_memory_words_word);
  add("lyra_rt_memory_words_put", &lyra_rt_memory_words_put);
  add("lyra_rt_memory_words_put_keyed", &lyra_rt_memory_words_put_keyed);
  add("lyra_rt_memory_words_commit", &lyra_rt_memory_words_commit);
  add("lyra_rt_laidout_size", &lyra_rt_laidout_size);
  add("lyra_rt_laidout_net_initialize_tri_state",
      &lyra_rt_laidout_net_initialize_tri_state);
  add("lyra_rt_laidout_net_initialize_wired_and",
      &lyra_rt_laidout_net_initialize_wired_and);
  add("lyra_rt_laidout_net_initialize_wired_or",
      &lyra_rt_laidout_net_initialize_wired_or);
  add("lyra_rt_laidout_net_initialize_retaining",
      &lyra_rt_laidout_net_initialize_retaining);
  add("lyra_rt_laidout_unresolved_net_initialize",
      &lyra_rt_laidout_unresolved_net_initialize);
  add("lyra_rt_laidout_resolved_net_begin_takeover",
      &lyra_rt_laidout_resolved_net_begin_takeover);
  add("lyra_rt_laidout_unresolved_net_begin_takeover",
      &lyra_rt_laidout_unresolved_net_begin_takeover);
  add("lyra_rt_laidout_resolved_net_drive_takeover",
      &lyra_rt_laidout_resolved_net_drive_takeover);
  add("lyra_rt_laidout_unresolved_net_drive_takeover",
      &lyra_rt_laidout_unresolved_net_drive_takeover);
  add("lyra_rt_laidout_resolved_net_end_takeover",
      &lyra_rt_laidout_resolved_net_end_takeover);
  add("lyra_rt_laidout_unresolved_net_end_takeover",
      &lyra_rt_laidout_unresolved_net_end_takeover);
  add("lyra_rt_laidout_resolved_net_arm_sampling",
      &lyra_rt_laidout_resolved_net_arm_sampling);
  add("lyra_rt_laidout_unresolved_net_arm_sampling",
      &lyra_rt_laidout_unresolved_net_arm_sampling);
  add("lyra_rt_laidout_resolved_net_sampled_get",
      &lyra_rt_laidout_resolved_net_sampled_get);
  add("lyra_rt_laidout_unresolved_net_sampled_get",
      &lyra_rt_laidout_unresolved_net_sampled_get);
  add("lyra_rt_attach_part_driver", &lyra_rt_attach_part_driver);
  add("lyra_rt_attach_whole_driver", &lyra_rt_attach_whole_driver);
  add("lyra_rt_attach_three_state_driver", &lyra_rt_attach_three_state_driver);
  add("lyra_rt_net_join", &lyra_rt_net_join);
  add("lyra_rt_net_join_whole", &lyra_rt_net_join_whole);
  add("lyra_rt_net_strength_text", &lyra_rt_net_strength_text);
  add("lyra_rt_laidout_whole_net_driver_set",
      &lyra_rt_laidout_whole_net_driver_set);
  add("lyra_rt_laidout_unresolved_net_attach_driver",
      &lyra_rt_laidout_unresolved_net_attach_driver);
  add("lyra_rt_laidout_unresolved_net_driver_get",
      &lyra_rt_laidout_unresolved_net_driver_get);
  add("lyra_rt_laidout_unresolved_net_driver_set",
      &lyra_rt_laidout_unresolved_net_driver_set);
  add("lyra_rt_string_unresolved_net_initialize",
      &lyra_rt_string_unresolved_net_initialize);
  add("lyra_rt_string_unresolved_net_begin_takeover",
      &lyra_rt_string_unresolved_net_begin_takeover);
  add("lyra_rt_string_unresolved_net_drive_takeover",
      &lyra_rt_string_unresolved_net_drive_takeover);
  add("lyra_rt_string_unresolved_net_end_takeover",
      &lyra_rt_string_unresolved_net_end_takeover);
  add("lyra_rt_string_unresolved_net_arm_sampling",
      &lyra_rt_string_unresolved_net_arm_sampling);
  add("lyra_rt_string_unresolved_net_sampled_get",
      &lyra_rt_string_unresolved_net_sampled_get);
  add("lyra_rt_string_unresolved_net_attach_driver",
      &lyra_rt_string_unresolved_net_attach_driver);
  add("lyra_rt_string_unresolved_net_driver_get",
      &lyra_rt_string_unresolved_net_driver_get);
  add("lyra_rt_string_unresolved_net_driver_set",
      &lyra_rt_string_unresolved_net_driver_set);
  add("lyra_rt_real_unresolved_net_initialize",
      &lyra_rt_real_unresolved_net_initialize);
  add("lyra_rt_real_unresolved_net_begin_takeover",
      &lyra_rt_real_unresolved_net_begin_takeover);
  add("lyra_rt_real_unresolved_net_drive_takeover",
      &lyra_rt_real_unresolved_net_drive_takeover);
  add("lyra_rt_real_unresolved_net_end_takeover",
      &lyra_rt_real_unresolved_net_end_takeover);
  add("lyra_rt_real_unresolved_net_arm_sampling",
      &lyra_rt_real_unresolved_net_arm_sampling);
  add("lyra_rt_real_unresolved_net_sampled_get",
      &lyra_rt_real_unresolved_net_sampled_get);
  add("lyra_rt_real_unresolved_net_attach_driver",
      &lyra_rt_real_unresolved_net_attach_driver);
  add("lyra_rt_real_unresolved_net_driver_get",
      &lyra_rt_real_unresolved_net_driver_get);
  add("lyra_rt_real_unresolved_net_driver_set",
      &lyra_rt_real_unresolved_net_driver_set);
  add("lyra_rt_shortreal_unresolved_net_initialize",
      &lyra_rt_shortreal_unresolved_net_initialize);
  add("lyra_rt_shortreal_unresolved_net_begin_takeover",
      &lyra_rt_shortreal_unresolved_net_begin_takeover);
  add("lyra_rt_shortreal_unresolved_net_drive_takeover",
      &lyra_rt_shortreal_unresolved_net_drive_takeover);
  add("lyra_rt_shortreal_unresolved_net_end_takeover",
      &lyra_rt_shortreal_unresolved_net_end_takeover);
  add("lyra_rt_shortreal_unresolved_net_arm_sampling",
      &lyra_rt_shortreal_unresolved_net_arm_sampling);
  add("lyra_rt_shortreal_unresolved_net_sampled_get",
      &lyra_rt_shortreal_unresolved_net_sampled_get);
  add("lyra_rt_shortreal_unresolved_net_attach_driver",
      &lyra_rt_shortreal_unresolved_net_attach_driver);
  add("lyra_rt_shortreal_unresolved_net_driver_get",
      &lyra_rt_shortreal_unresolved_net_driver_get);
  add("lyra_rt_shortreal_unresolved_net_driver_set",
      &lyra_rt_shortreal_unresolved_net_driver_set);
  add("lyra_rt_managedref_unresolved_net_initialize",
      &lyra_rt_managedref_unresolved_net_initialize);
  add("lyra_rt_managedref_unresolved_net_begin_takeover",
      &lyra_rt_managedref_unresolved_net_begin_takeover);
  add("lyra_rt_managedref_unresolved_net_drive_takeover",
      &lyra_rt_managedref_unresolved_net_drive_takeover);
  add("lyra_rt_managedref_unresolved_net_end_takeover",
      &lyra_rt_managedref_unresolved_net_end_takeover);
  add("lyra_rt_managedref_unresolved_net_arm_sampling",
      &lyra_rt_managedref_unresolved_net_arm_sampling);
  add("lyra_rt_managedref_unresolved_net_sampled_get",
      &lyra_rt_managedref_unresolved_net_sampled_get);
  add("lyra_rt_managedref_unresolved_net_attach_driver",
      &lyra_rt_managedref_unresolved_net_attach_driver);
  add("lyra_rt_managedref_unresolved_net_driver_get",
      &lyra_rt_managedref_unresolved_net_driver_get);
  add("lyra_rt_managedref_unresolved_net_driver_set",
      &lyra_rt_managedref_unresolved_net_driver_set);
}

// The whole-value operations of each domain a structure's own functions apply
// to its members, which are the whole of what the library holds for a
// structure it never sees.
void BindMemberOperationEntries(const auto& add) {
  add("lyra_rt_wildcard_index_default", &lyra_rt_wildcard_index_default);
  add("lyra_rt_wildcard_index_make", &lyra_rt_wildcard_index_make);
  add("lyra_rt_stream_write", &lyra_rt_stream_write);
  add("lyra_rt_positions_write", &lyra_rt_positions_write);
  add("lyra_rt_stream_build", &lyra_rt_stream_build);
  add("lyra_rt_run_write", &lyra_rt_run_write);
  add("lyra_rt_run_build", &lyra_rt_run_build);
  add("lyra_rt_type_lacks_operation", &lyra_rt_type_lacks_operation);
  add("lyra_rt_wildcard_index_copy", &lyra_rt_wildcard_index_copy);
  add("lyra_rt_wildcard_index_relocate", &lyra_rt_wildcard_index_relocate);
  add("lyra_rt_wildcard_index_destroy", &lyra_rt_wildcard_index_destroy);
  add("lyra_rt_wildcard_index_assign", &lyra_rt_wildcard_index_assign);
  add("lyra_rt_any_make", &lyra_rt_any_make);
  add("lyra_rt_see_as_any", &lyra_rt_see_as_any);
  add("lyra_rt_receive_any", &lyra_rt_receive_any);
  add("lyra_rt_any_default", &lyra_rt_any_default);
  add("lyra_rt_any_reference_default", &lyra_rt_any_reference_default);
  add("lyra_rt_variable_reference_default",
      &lyra_rt_variable_reference_default);
  add("lyra_rt_weak_reference_default", &lyra_rt_weak_reference_default);
  add("lyra_rt_any_copy", &lyra_rt_any_copy);
  add("lyra_rt_any_relocate", &lyra_rt_any_relocate);
  add("lyra_rt_any_destroy", &lyra_rt_any_destroy);
  add("lyra_rt_any_assign", &lyra_rt_any_assign);
  add("lyra_rt_any_cell_refer", &lyra_rt_any_cell_refer);
  add("lyra_rt_any_cell_get", &lyra_rt_any_cell_get);
  add("lyra_rt_any_cell_initialize", &lyra_rt_any_cell_initialize);
  add("lyra_rt_any_cell_set", &lyra_rt_any_cell_set);
  add("lyra_rt_any_cell_arm_sampling", &lyra_rt_any_cell_arm_sampling);
  add("lyra_rt_any_cell_sampled_get", &lyra_rt_any_cell_sampled_get);
  add("lyra_rt_any_cell_open_for_write", &lyra_rt_any_cell_open_for_write);
  add("lyra_rt_any_cell_construct", &lyra_rt_any_cell_construct);
  add("lyra_rt_any_cell_destroy", &lyra_rt_any_cell_destroy);
  add("lyra_rt_any_ref_get", &lyra_rt_any_ref_get);
  add("lyra_rt_any_ref_set", &lyra_rt_any_ref_set);
  add("lyra_rt_any_ref_arm_sampling", &lyra_rt_any_ref_arm_sampling);
  add("lyra_rt_any_ref_sampled_get", &lyra_rt_any_ref_sampled_get);
  add("lyra_rt_any_ref_open_for_write", &lyra_rt_any_ref_open_for_write);
  add("lyra_rt_any_value_cell_store", &lyra_rt_any_value_cell_store);
  add("lyra_rt_any_value_cell_load", &lyra_rt_any_value_cell_load);
  add("lyra_rt_any_value_cell_construct", &lyra_rt_any_value_cell_construct);
  add("lyra_rt_any_value_cell_destroy", &lyra_rt_any_value_cell_destroy);
  add("lyra_rt_any_shared_cell_make", &lyra_rt_any_shared_cell_make);
  add("lyra_rt_any_designation_set", &lyra_rt_any_designation_set);
  add("lyra_rt_any_sampled_history_construct",
      &lyra_rt_any_sampled_history_construct);
  add("lyra_rt_string_bit_identical", &lyra_rt_string_bit_identical);
  add("lyra_rt_real_bit_identical", &lyra_rt_real_bit_identical);
  add("lyra_rt_shortreal_bit_identical", &lyra_rt_shortreal_bit_identical);
  add("lyra_rt_unmanagedref_bit_identical",
      &lyra_rt_unmanagedref_bit_identical);
  add("lyra_rt_managedref_bit_identical", &lyra_rt_managedref_bit_identical);
  add("lyra_rt_string_has_unknown", &lyra_rt_string_has_unknown);
  add("lyra_rt_real_has_unknown", &lyra_rt_real_has_unknown);
  add("lyra_rt_shortreal_has_unknown", &lyra_rt_shortreal_has_unknown);
  add("lyra_rt_unmanagedref_has_unknown", &lyra_rt_unmanagedref_has_unknown);
  add("lyra_rt_managedref_has_unknown", &lyra_rt_managedref_has_unknown);
  add("lyra_rt_managedref_bitstream_width",
      &lyra_rt_managedref_bitstream_width);
  add("lyra_rt_managedref_count_bits", &lyra_rt_managedref_count_bits);
  add("lyra_rt_string_to_bitvec", &lyra_rt_string_to_bitvec);
  add("lyra_rt_string_from_bitvec", &lyra_rt_string_from_bitvec);
  add("lyra_rt_bitvec_default", &lyra_rt_bitvec_default);
  add("lyra_rt_bitvec_of", &lyra_rt_bitvec_of);
  add("lyra_rt_bitvec_extend", &lyra_rt_bitvec_extend);
  add("lyra_rt_bitvec_append", &lyra_rt_bitvec_append);
  add("lyra_rt_bitvec_insert_bits", &lyra_rt_bitvec_insert_bits);
  add("lyra_rt_bitvec_reverse_blocks", &lyra_rt_bitvec_reverse_blocks);
  add("lyra_rt_bitvec_len", &lyra_rt_bitvec_len);
  add("lyra_rt_bitvec_extract_bits", &lyra_rt_bitvec_extract_bits);
  add("lyra_rt_bitvec_load", &lyra_rt_bitvec_load);
  add("lyra_rt_bitvec_resized", &lyra_rt_bitvec_resized);
}

// What a declaration's storage publishes: building one member's storage where
// its owner was laid out, and ending it there. An entry here names the storage
// kind, and the value domain where the kind holds values of one.
void BindStorageEntries(const auto& add) {
  add("lyra_rt_borrowed_handle_construct", &lyra_rt_borrowed_handle_construct);
  add("lyra_rt_ref_construct", &lyra_rt_ref_construct);
  add("lyra_rt_any_reference_construct", &lyra_rt_any_reference_construct);
  add("lyra_rt_part_net_driver_construct", &lyra_rt_part_net_driver_construct);
  add("lyra_rt_whole_net_driver_construct",
      &lyra_rt_whole_net_driver_construct);
  add("lyra_rt_three_state_net_driver_construct",
      &lyra_rt_three_state_net_driver_construct);
  add("lyra_rt_unresolved_net_driver_construct",
      &lyra_rt_unresolved_net_driver_construct);
  add("lyra_rt_weak_reference_construct", &lyra_rt_weak_reference_construct);
  add("lyra_rt_string_cell_construct", &lyra_rt_string_cell_construct);
  add("lyra_rt_bitvec_cell_construct", &lyra_rt_bitvec_cell_construct);
  add("lyra_rt_real_cell_construct", &lyra_rt_real_cell_construct);
  add("lyra_rt_shortreal_cell_construct", &lyra_rt_shortreal_cell_construct);
  add("lyra_rt_unmanagedref_cell_construct",
      &lyra_rt_unmanagedref_cell_construct);
  add("lyra_rt_laidout_cell_construct", &lyra_rt_laidout_cell_construct);
  add("lyra_rt_managedref_cell_construct", &lyra_rt_managedref_cell_construct);
  add("lyra_rt_string_value_cell_construct",
      &lyra_rt_string_value_cell_construct);
  add("lyra_rt_bitvec_value_cell_construct",
      &lyra_rt_bitvec_value_cell_construct);
  add("lyra_rt_real_value_cell_construct", &lyra_rt_real_value_cell_construct);
  add("lyra_rt_shortreal_value_cell_construct",
      &lyra_rt_shortreal_value_cell_construct);
  add("lyra_rt_unmanagedref_value_cell_construct",
      &lyra_rt_unmanagedref_value_cell_construct);
  add("lyra_rt_laidout_value_cell_construct",
      &lyra_rt_laidout_value_cell_construct);
  add("lyra_rt_managedref_value_cell_construct",
      &lyra_rt_managedref_value_cell_construct);
  add("lyra_rt_laidout_resolved_net_construct",
      &lyra_rt_laidout_resolved_net_construct);
  add("lyra_rt_laidout_unresolved_net_construct",
      &lyra_rt_laidout_unresolved_net_construct);
  add("lyra_rt_string_unresolved_net_construct",
      &lyra_rt_string_unresolved_net_construct);
  add("lyra_rt_real_unresolved_net_construct",
      &lyra_rt_real_unresolved_net_construct);
  add("lyra_rt_shortreal_unresolved_net_construct",
      &lyra_rt_shortreal_unresolved_net_construct);
  add("lyra_rt_managedref_unresolved_net_construct",
      &lyra_rt_managedref_unresolved_net_construct);
  add("lyra_rt_string_sampled_history_construct",
      &lyra_rt_string_sampled_history_construct);
  add("lyra_rt_real_sampled_history_construct",
      &lyra_rt_real_sampled_history_construct);
  add("lyra_rt_shortreal_sampled_history_construct",
      &lyra_rt_shortreal_sampled_history_construct);
  add("lyra_rt_unmanagedref_sampled_history_construct",
      &lyra_rt_unmanagedref_sampled_history_construct);
  add("lyra_rt_laidout_sampled_history_construct",
      &lyra_rt_laidout_sampled_history_construct);
  add("lyra_rt_managedref_sampled_history_construct",
      &lyra_rt_managedref_sampled_history_construct);
  add("lyra_rt_cancellation_target_construct",
      &lyra_rt_cancellation_target_construct);
  add("lyra_rt_cancellable_body_construct",
      &lyra_rt_cancellable_body_construct);
  add("lyra_rt_cancellable_activation_construct",
      &lyra_rt_cancellable_activation_construct);
  add("lyra_rt_timer_construct", &lyra_rt_timer_construct);
  add("lyra_rt_sampled_histories_construct",
      &lyra_rt_sampled_histories_construct);
  add("lyra_rt_evaluation_table_construct",
      &lyra_rt_evaluation_table_construct);
  add("lyra_rt_assertion_control_construct",
      &lyra_rt_assertion_control_construct);
  add("lyra_rt_loop_blocks_construct", &lyra_rt_loop_blocks_construct);
  add("lyra_rt_channel_cancellation_construct",
      &lyra_rt_channel_cancellation_construct);
  add("lyra_rt_no_thread_context_construct",
      &lyra_rt_no_thread_context_construct);
  add("lyra_rt_shared_pointer_construct", &lyra_rt_shared_pointer_construct);
  add("lyra_rt_string_cell_destroy", &lyra_rt_string_cell_destroy);
  add("lyra_rt_bitvec_cell_destroy", &lyra_rt_bitvec_cell_destroy);
  add("lyra_rt_real_cell_destroy", &lyra_rt_real_cell_destroy);
  add("lyra_rt_shortreal_cell_destroy", &lyra_rt_shortreal_cell_destroy);
  add("lyra_rt_unmanagedref_cell_destroy", &lyra_rt_unmanagedref_cell_destroy);
  add("lyra_rt_laidout_cell_destroy", &lyra_rt_laidout_cell_destroy);
  add("lyra_rt_managedref_cell_destroy", &lyra_rt_managedref_cell_destroy);
  add("lyra_rt_string_value_cell_destroy", &lyra_rt_string_value_cell_destroy);
  add("lyra_rt_bitvec_value_cell_destroy", &lyra_rt_bitvec_value_cell_destroy);
  add("lyra_rt_laidout_value_cell_destroy",
      &lyra_rt_laidout_value_cell_destroy);
  add("lyra_rt_managedref_value_cell_destroy",
      &lyra_rt_managedref_value_cell_destroy);
  add("lyra_rt_laidout_resolved_net_destroy",
      &lyra_rt_laidout_resolved_net_destroy);
  add("lyra_rt_laidout_unresolved_net_destroy",
      &lyra_rt_laidout_unresolved_net_destroy);
  add("lyra_rt_string_unresolved_net_destroy",
      &lyra_rt_string_unresolved_net_destroy);
  add("lyra_rt_real_unresolved_net_destroy",
      &lyra_rt_real_unresolved_net_destroy);
  add("lyra_rt_shortreal_unresolved_net_destroy",
      &lyra_rt_shortreal_unresolved_net_destroy);
  add("lyra_rt_managedref_unresolved_net_destroy",
      &lyra_rt_managedref_unresolved_net_destroy);
  add("lyra_rt_string_sampled_history_destroy",
      &lyra_rt_string_sampled_history_destroy);
  add("lyra_rt_real_sampled_history_destroy",
      &lyra_rt_real_sampled_history_destroy);
  add("lyra_rt_shortreal_sampled_history_destroy",
      &lyra_rt_shortreal_sampled_history_destroy);
  add("lyra_rt_unmanagedref_sampled_history_destroy",
      &lyra_rt_unmanagedref_sampled_history_destroy);
  add("lyra_rt_laidout_sampled_history_destroy",
      &lyra_rt_laidout_sampled_history_destroy);
  add("lyra_rt_managedref_sampled_history_destroy",
      &lyra_rt_managedref_sampled_history_destroy);
  add("lyra_rt_cancellation_target_destroy",
      &lyra_rt_cancellation_target_destroy);
  add("lyra_rt_cancellable_body_destroy", &lyra_rt_cancellable_body_destroy);
  add("lyra_rt_cancellable_activation_destroy",
      &lyra_rt_cancellable_activation_destroy);
  add("lyra_rt_timer_destroy", &lyra_rt_timer_destroy);
  add("lyra_rt_sampled_histories_destroy", &lyra_rt_sampled_histories_destroy);
  add("lyra_rt_evaluation_table_destroy", &lyra_rt_evaluation_table_destroy);
  add("lyra_rt_assertion_control_destroy", &lyra_rt_assertion_control_destroy);
  add("lyra_rt_loop_blocks_destroy", &lyra_rt_loop_blocks_destroy);
}

// The holders over each layout an integral value has: the eight no wider than
// a word, and the two of words.
void BindIntegralLayoutEntries(const auto& add) {
  add("lyra_rt_bit8_cell_construct", &lyra_rt_bit8_cell_construct);
  add("lyra_rt_bit8_cell_destroy", &lyra_rt_bit8_cell_destroy);
  add("lyra_rt_bit8_cell_initialize", &lyra_rt_bit8_cell_initialize);
  add("lyra_rt_bit8_cell_set", &lyra_rt_bit8_cell_set);
  add("lyra_rt_bit8_cell_arm_sampling", &lyra_rt_bit8_cell_arm_sampling);
  add("lyra_rt_bit8_cell_sampled_get", &lyra_rt_bit8_cell_sampled_get);
  add("lyra_rt_bit8_cell_begin_takeover", &lyra_rt_bit8_cell_begin_takeover);
  add("lyra_rt_bit8_cell_drive_takeover", &lyra_rt_bit8_cell_drive_takeover);
  add("lyra_rt_bit8_cell_end_takeover", &lyra_rt_bit8_cell_end_takeover);
  add("lyra_rt_bit8_ref_begin_takeover", &lyra_rt_bit8_ref_begin_takeover);
  add("lyra_rt_bit8_ref_drive_takeover", &lyra_rt_bit8_ref_drive_takeover);
  add("lyra_rt_bit8_ref_end_takeover", &lyra_rt_bit8_ref_end_takeover);
  add("lyra_rt_bit8_cell_refer", &lyra_rt_bit8_cell_refer);
  add("lyra_rt_bit8_cell_open_for_write", &lyra_rt_bit8_cell_open_for_write);
  add("lyra_rt_bit8_shared_cell_make", &lyra_rt_bit8_shared_cell_make);
  add("lyra_rt_bit8_ref_get", &lyra_rt_bit8_ref_get);
  add("lyra_rt_bit8_ref_set", &lyra_rt_bit8_ref_set);
  add("lyra_rt_bit8_ref_arm_sampling", &lyra_rt_bit8_ref_arm_sampling);
  add("lyra_rt_bit8_ref_sampled_get", &lyra_rt_bit8_ref_sampled_get);
  add("lyra_rt_bit8_ref_open_for_write", &lyra_rt_bit8_ref_open_for_write);
  add("lyra_rt_bit8_value_cell_construct", &lyra_rt_bit8_value_cell_construct);
  add("lyra_rt_bit8_sampled_history_construct",
      &lyra_rt_bit8_sampled_history_construct);
  add("lyra_rt_bit8_sampled_history_destroy",
      &lyra_rt_bit8_sampled_history_destroy);
  add("lyra_rt_bit8_sampled_history_install",
      &lyra_rt_bit8_sampled_history_install);
  add("lyra_rt_bit8_sampled_history_push", &lyra_rt_bit8_sampled_history_push);
  add("lyra_rt_bit8_sampled_history_at", &lyra_rt_bit8_sampled_history_at);
  add("lyra_rt_bit8_land", &lyra_rt_bit8_land);
  add("lyra_rt_bit8_designation_set", &lyra_rt_bit8_designation_set);
  add("lyra_rt_bit8_resolved_net_construct",
      &lyra_rt_bit8_resolved_net_construct);
  add("lyra_rt_bit8_resolved_net_destroy", &lyra_rt_bit8_resolved_net_destroy);
  add("lyra_rt_bit8_net_initialize_tri_state",
      &lyra_rt_bit8_net_initialize_tri_state);
  add("lyra_rt_bit8_net_initialize_wired_and",
      &lyra_rt_bit8_net_initialize_wired_and);
  add("lyra_rt_bit8_net_initialize_wired_or",
      &lyra_rt_bit8_net_initialize_wired_or);
  add("lyra_rt_bit8_net_initialize_retaining",
      &lyra_rt_bit8_net_initialize_retaining);
  add("lyra_rt_bit8_resolved_net_begin_takeover",
      &lyra_rt_bit8_resolved_net_begin_takeover);
  add("lyra_rt_bit8_resolved_net_drive_takeover",
      &lyra_rt_bit8_resolved_net_drive_takeover);
  add("lyra_rt_bit8_resolved_net_end_takeover",
      &lyra_rt_bit8_resolved_net_end_takeover);
  add("lyra_rt_bit8_resolved_net_arm_sampling",
      &lyra_rt_bit8_resolved_net_arm_sampling);
  add("lyra_rt_bit8_resolved_net_sampled_get",
      &lyra_rt_bit8_resolved_net_sampled_get);
  add("lyra_rt_bit8_part_net_driver_set", &lyra_rt_bit8_part_net_driver_set);
  add("lyra_rt_bit8_whole_net_driver_set", &lyra_rt_bit8_whole_net_driver_set);
  add("lyra_rt_bit16_cell_construct", &lyra_rt_bit16_cell_construct);
  add("lyra_rt_bit16_cell_destroy", &lyra_rt_bit16_cell_destroy);
  add("lyra_rt_bit16_cell_initialize", &lyra_rt_bit16_cell_initialize);
  add("lyra_rt_bit16_cell_set", &lyra_rt_bit16_cell_set);
  add("lyra_rt_bit16_cell_arm_sampling", &lyra_rt_bit16_cell_arm_sampling);
  add("lyra_rt_bit16_cell_sampled_get", &lyra_rt_bit16_cell_sampled_get);
  add("lyra_rt_bit16_cell_begin_takeover", &lyra_rt_bit16_cell_begin_takeover);
  add("lyra_rt_bit16_cell_drive_takeover", &lyra_rt_bit16_cell_drive_takeover);
  add("lyra_rt_bit16_cell_end_takeover", &lyra_rt_bit16_cell_end_takeover);
  add("lyra_rt_bit16_ref_begin_takeover", &lyra_rt_bit16_ref_begin_takeover);
  add("lyra_rt_bit16_ref_drive_takeover", &lyra_rt_bit16_ref_drive_takeover);
  add("lyra_rt_bit16_ref_end_takeover", &lyra_rt_bit16_ref_end_takeover);
  add("lyra_rt_bit16_cell_refer", &lyra_rt_bit16_cell_refer);
  add("lyra_rt_bit16_cell_open_for_write", &lyra_rt_bit16_cell_open_for_write);
  add("lyra_rt_bit16_shared_cell_make", &lyra_rt_bit16_shared_cell_make);
  add("lyra_rt_bit16_ref_get", &lyra_rt_bit16_ref_get);
  add("lyra_rt_bit16_ref_set", &lyra_rt_bit16_ref_set);
  add("lyra_rt_bit16_ref_arm_sampling", &lyra_rt_bit16_ref_arm_sampling);
  add("lyra_rt_bit16_ref_sampled_get", &lyra_rt_bit16_ref_sampled_get);
  add("lyra_rt_bit16_ref_open_for_write", &lyra_rt_bit16_ref_open_for_write);
  add("lyra_rt_bit16_value_cell_construct",
      &lyra_rt_bit16_value_cell_construct);
  add("lyra_rt_bit16_sampled_history_construct",
      &lyra_rt_bit16_sampled_history_construct);
  add("lyra_rt_bit16_sampled_history_destroy",
      &lyra_rt_bit16_sampled_history_destroy);
  add("lyra_rt_bit16_sampled_history_install",
      &lyra_rt_bit16_sampled_history_install);
  add("lyra_rt_bit16_sampled_history_push",
      &lyra_rt_bit16_sampled_history_push);
  add("lyra_rt_bit16_sampled_history_at", &lyra_rt_bit16_sampled_history_at);
  add("lyra_rt_bit16_land", &lyra_rt_bit16_land);
  add("lyra_rt_bit16_designation_set", &lyra_rt_bit16_designation_set);
  add("lyra_rt_bit16_resolved_net_construct",
      &lyra_rt_bit16_resolved_net_construct);
  add("lyra_rt_bit16_resolved_net_destroy",
      &lyra_rt_bit16_resolved_net_destroy);
  add("lyra_rt_bit16_net_initialize_tri_state",
      &lyra_rt_bit16_net_initialize_tri_state);
  add("lyra_rt_bit16_net_initialize_wired_and",
      &lyra_rt_bit16_net_initialize_wired_and);
  add("lyra_rt_bit16_net_initialize_wired_or",
      &lyra_rt_bit16_net_initialize_wired_or);
  add("lyra_rt_bit16_net_initialize_retaining",
      &lyra_rt_bit16_net_initialize_retaining);
  add("lyra_rt_bit16_resolved_net_begin_takeover",
      &lyra_rt_bit16_resolved_net_begin_takeover);
  add("lyra_rt_bit16_resolved_net_drive_takeover",
      &lyra_rt_bit16_resolved_net_drive_takeover);
  add("lyra_rt_bit16_resolved_net_end_takeover",
      &lyra_rt_bit16_resolved_net_end_takeover);
  add("lyra_rt_bit16_resolved_net_arm_sampling",
      &lyra_rt_bit16_resolved_net_arm_sampling);
  add("lyra_rt_bit16_resolved_net_sampled_get",
      &lyra_rt_bit16_resolved_net_sampled_get);
  add("lyra_rt_bit16_part_net_driver_set", &lyra_rt_bit16_part_net_driver_set);
  add("lyra_rt_bit16_whole_net_driver_set",
      &lyra_rt_bit16_whole_net_driver_set);
  add("lyra_rt_bit32_cell_construct", &lyra_rt_bit32_cell_construct);
  add("lyra_rt_bit32_cell_destroy", &lyra_rt_bit32_cell_destroy);
  add("lyra_rt_bit32_cell_initialize", &lyra_rt_bit32_cell_initialize);
  add("lyra_rt_bit32_cell_set", &lyra_rt_bit32_cell_set);
  add("lyra_rt_bit32_cell_arm_sampling", &lyra_rt_bit32_cell_arm_sampling);
  add("lyra_rt_bit32_cell_sampled_get", &lyra_rt_bit32_cell_sampled_get);
  add("lyra_rt_bit32_cell_begin_takeover", &lyra_rt_bit32_cell_begin_takeover);
  add("lyra_rt_bit32_cell_drive_takeover", &lyra_rt_bit32_cell_drive_takeover);
  add("lyra_rt_bit32_cell_end_takeover", &lyra_rt_bit32_cell_end_takeover);
  add("lyra_rt_bit32_ref_begin_takeover", &lyra_rt_bit32_ref_begin_takeover);
  add("lyra_rt_bit32_ref_drive_takeover", &lyra_rt_bit32_ref_drive_takeover);
  add("lyra_rt_bit32_ref_end_takeover", &lyra_rt_bit32_ref_end_takeover);
  add("lyra_rt_bit32_cell_refer", &lyra_rt_bit32_cell_refer);
  add("lyra_rt_bit32_cell_open_for_write", &lyra_rt_bit32_cell_open_for_write);
  add("lyra_rt_bit32_shared_cell_make", &lyra_rt_bit32_shared_cell_make);
  add("lyra_rt_bit32_ref_get", &lyra_rt_bit32_ref_get);
  add("lyra_rt_bit32_ref_set", &lyra_rt_bit32_ref_set);
  add("lyra_rt_bit32_ref_arm_sampling", &lyra_rt_bit32_ref_arm_sampling);
  add("lyra_rt_bit32_ref_sampled_get", &lyra_rt_bit32_ref_sampled_get);
  add("lyra_rt_bit32_ref_open_for_write", &lyra_rt_bit32_ref_open_for_write);
  add("lyra_rt_bit32_value_cell_construct",
      &lyra_rt_bit32_value_cell_construct);
  add("lyra_rt_bit32_sampled_history_construct",
      &lyra_rt_bit32_sampled_history_construct);
  add("lyra_rt_bit32_sampled_history_destroy",
      &lyra_rt_bit32_sampled_history_destroy);
  add("lyra_rt_bit32_sampled_history_install",
      &lyra_rt_bit32_sampled_history_install);
  add("lyra_rt_bit32_sampled_history_push",
      &lyra_rt_bit32_sampled_history_push);
  add("lyra_rt_bit32_sampled_history_at", &lyra_rt_bit32_sampled_history_at);
  add("lyra_rt_bit32_land", &lyra_rt_bit32_land);
  add("lyra_rt_bit32_designation_set", &lyra_rt_bit32_designation_set);
  add("lyra_rt_bit32_resolved_net_construct",
      &lyra_rt_bit32_resolved_net_construct);
  add("lyra_rt_bit32_resolved_net_destroy",
      &lyra_rt_bit32_resolved_net_destroy);
  add("lyra_rt_bit32_net_initialize_tri_state",
      &lyra_rt_bit32_net_initialize_tri_state);
  add("lyra_rt_bit32_net_initialize_wired_and",
      &lyra_rt_bit32_net_initialize_wired_and);
  add("lyra_rt_bit32_net_initialize_wired_or",
      &lyra_rt_bit32_net_initialize_wired_or);
  add("lyra_rt_bit32_net_initialize_retaining",
      &lyra_rt_bit32_net_initialize_retaining);
  add("lyra_rt_bit32_resolved_net_begin_takeover",
      &lyra_rt_bit32_resolved_net_begin_takeover);
  add("lyra_rt_bit32_resolved_net_drive_takeover",
      &lyra_rt_bit32_resolved_net_drive_takeover);
  add("lyra_rt_bit32_resolved_net_end_takeover",
      &lyra_rt_bit32_resolved_net_end_takeover);
  add("lyra_rt_bit32_resolved_net_arm_sampling",
      &lyra_rt_bit32_resolved_net_arm_sampling);
  add("lyra_rt_bit32_resolved_net_sampled_get",
      &lyra_rt_bit32_resolved_net_sampled_get);
  add("lyra_rt_bit32_part_net_driver_set", &lyra_rt_bit32_part_net_driver_set);
  add("lyra_rt_bit32_whole_net_driver_set",
      &lyra_rt_bit32_whole_net_driver_set);
  add("lyra_rt_bit64_cell_construct", &lyra_rt_bit64_cell_construct);
  add("lyra_rt_bit64_cell_destroy", &lyra_rt_bit64_cell_destroy);
  add("lyra_rt_bit64_cell_initialize", &lyra_rt_bit64_cell_initialize);
  add("lyra_rt_bit64_cell_set", &lyra_rt_bit64_cell_set);
  add("lyra_rt_bit64_cell_arm_sampling", &lyra_rt_bit64_cell_arm_sampling);
  add("lyra_rt_bit64_cell_sampled_get", &lyra_rt_bit64_cell_sampled_get);
  add("lyra_rt_bit64_cell_begin_takeover", &lyra_rt_bit64_cell_begin_takeover);
  add("lyra_rt_bit64_cell_drive_takeover", &lyra_rt_bit64_cell_drive_takeover);
  add("lyra_rt_bit64_cell_end_takeover", &lyra_rt_bit64_cell_end_takeover);
  add("lyra_rt_bit64_ref_begin_takeover", &lyra_rt_bit64_ref_begin_takeover);
  add("lyra_rt_bit64_ref_drive_takeover", &lyra_rt_bit64_ref_drive_takeover);
  add("lyra_rt_bit64_ref_end_takeover", &lyra_rt_bit64_ref_end_takeover);
  add("lyra_rt_bit64_cell_refer", &lyra_rt_bit64_cell_refer);
  add("lyra_rt_bit64_cell_open_for_write", &lyra_rt_bit64_cell_open_for_write);
  add("lyra_rt_bit64_shared_cell_make", &lyra_rt_bit64_shared_cell_make);
  add("lyra_rt_bit64_ref_get", &lyra_rt_bit64_ref_get);
  add("lyra_rt_bit64_ref_set", &lyra_rt_bit64_ref_set);
  add("lyra_rt_bit64_ref_arm_sampling", &lyra_rt_bit64_ref_arm_sampling);
  add("lyra_rt_bit64_ref_sampled_get", &lyra_rt_bit64_ref_sampled_get);
  add("lyra_rt_bit64_ref_open_for_write", &lyra_rt_bit64_ref_open_for_write);
  add("lyra_rt_bit64_value_cell_construct",
      &lyra_rt_bit64_value_cell_construct);
  add("lyra_rt_bit64_sampled_history_construct",
      &lyra_rt_bit64_sampled_history_construct);
  add("lyra_rt_bit64_sampled_history_destroy",
      &lyra_rt_bit64_sampled_history_destroy);
  add("lyra_rt_bit64_sampled_history_install",
      &lyra_rt_bit64_sampled_history_install);
  add("lyra_rt_bit64_sampled_history_push",
      &lyra_rt_bit64_sampled_history_push);
  add("lyra_rt_bit64_sampled_history_at", &lyra_rt_bit64_sampled_history_at);
  add("lyra_rt_bit64_land", &lyra_rt_bit64_land);
  add("lyra_rt_bit64_designation_set", &lyra_rt_bit64_designation_set);
  add("lyra_rt_bit64_resolved_net_construct",
      &lyra_rt_bit64_resolved_net_construct);
  add("lyra_rt_bit64_resolved_net_destroy",
      &lyra_rt_bit64_resolved_net_destroy);
  add("lyra_rt_bit64_net_initialize_tri_state",
      &lyra_rt_bit64_net_initialize_tri_state);
  add("lyra_rt_bit64_net_initialize_wired_and",
      &lyra_rt_bit64_net_initialize_wired_and);
  add("lyra_rt_bit64_net_initialize_wired_or",
      &lyra_rt_bit64_net_initialize_wired_or);
  add("lyra_rt_bit64_net_initialize_retaining",
      &lyra_rt_bit64_net_initialize_retaining);
  add("lyra_rt_bit64_resolved_net_begin_takeover",
      &lyra_rt_bit64_resolved_net_begin_takeover);
  add("lyra_rt_bit64_resolved_net_drive_takeover",
      &lyra_rt_bit64_resolved_net_drive_takeover);
  add("lyra_rt_bit64_resolved_net_end_takeover",
      &lyra_rt_bit64_resolved_net_end_takeover);
  add("lyra_rt_bit64_resolved_net_arm_sampling",
      &lyra_rt_bit64_resolved_net_arm_sampling);
  add("lyra_rt_bit64_resolved_net_sampled_get",
      &lyra_rt_bit64_resolved_net_sampled_get);
  add("lyra_rt_bit64_part_net_driver_set", &lyra_rt_bit64_part_net_driver_set);
  add("lyra_rt_bit64_whole_net_driver_set",
      &lyra_rt_bit64_whole_net_driver_set);
  add("lyra_rt_logic8_cell_construct", &lyra_rt_logic8_cell_construct);
  add("lyra_rt_logic8_cell_destroy", &lyra_rt_logic8_cell_destroy);
  add("lyra_rt_logic8_cell_initialize", &lyra_rt_logic8_cell_initialize);
  add("lyra_rt_logic8_cell_set", &lyra_rt_logic8_cell_set);
  add("lyra_rt_logic8_cell_arm_sampling", &lyra_rt_logic8_cell_arm_sampling);
  add("lyra_rt_logic8_cell_sampled_get", &lyra_rt_logic8_cell_sampled_get);
  add("lyra_rt_logic8_cell_begin_takeover",
      &lyra_rt_logic8_cell_begin_takeover);
  add("lyra_rt_logic8_cell_drive_takeover",
      &lyra_rt_logic8_cell_drive_takeover);
  add("lyra_rt_logic8_cell_end_takeover", &lyra_rt_logic8_cell_end_takeover);
  add("lyra_rt_logic8_ref_begin_takeover", &lyra_rt_logic8_ref_begin_takeover);
  add("lyra_rt_logic8_ref_drive_takeover", &lyra_rt_logic8_ref_drive_takeover);
  add("lyra_rt_logic8_ref_end_takeover", &lyra_rt_logic8_ref_end_takeover);
  add("lyra_rt_logic8_cell_refer", &lyra_rt_logic8_cell_refer);
  add("lyra_rt_logic8_cell_open_for_write",
      &lyra_rt_logic8_cell_open_for_write);
  add("lyra_rt_logic8_shared_cell_make", &lyra_rt_logic8_shared_cell_make);
  add("lyra_rt_logic8_ref_get", &lyra_rt_logic8_ref_get);
  add("lyra_rt_logic8_ref_set", &lyra_rt_logic8_ref_set);
  add("lyra_rt_logic8_ref_arm_sampling", &lyra_rt_logic8_ref_arm_sampling);
  add("lyra_rt_logic8_ref_sampled_get", &lyra_rt_logic8_ref_sampled_get);
  add("lyra_rt_logic8_ref_open_for_write", &lyra_rt_logic8_ref_open_for_write);
  add("lyra_rt_logic8_value_cell_construct",
      &lyra_rt_logic8_value_cell_construct);
  add("lyra_rt_logic8_sampled_history_construct",
      &lyra_rt_logic8_sampled_history_construct);
  add("lyra_rt_logic8_sampled_history_destroy",
      &lyra_rt_logic8_sampled_history_destroy);
  add("lyra_rt_logic8_sampled_history_install",
      &lyra_rt_logic8_sampled_history_install);
  add("lyra_rt_logic8_sampled_history_push",
      &lyra_rt_logic8_sampled_history_push);
  add("lyra_rt_logic8_sampled_history_at", &lyra_rt_logic8_sampled_history_at);
  add("lyra_rt_logic8_land", &lyra_rt_logic8_land);
  add("lyra_rt_logic8_designation_set", &lyra_rt_logic8_designation_set);
  add("lyra_rt_logic8_resolved_net_construct",
      &lyra_rt_logic8_resolved_net_construct);
  add("lyra_rt_logic8_resolved_net_destroy",
      &lyra_rt_logic8_resolved_net_destroy);
  add("lyra_rt_logic8_net_initialize_tri_state",
      &lyra_rt_logic8_net_initialize_tri_state);
  add("lyra_rt_logic8_net_initialize_wired_and",
      &lyra_rt_logic8_net_initialize_wired_and);
  add("lyra_rt_logic8_net_initialize_wired_or",
      &lyra_rt_logic8_net_initialize_wired_or);
  add("lyra_rt_logic8_net_initialize_retaining",
      &lyra_rt_logic8_net_initialize_retaining);
  add("lyra_rt_logic8_resolved_net_begin_takeover",
      &lyra_rt_logic8_resolved_net_begin_takeover);
  add("lyra_rt_logic8_resolved_net_drive_takeover",
      &lyra_rt_logic8_resolved_net_drive_takeover);
  add("lyra_rt_logic8_resolved_net_end_takeover",
      &lyra_rt_logic8_resolved_net_end_takeover);
  add("lyra_rt_logic8_resolved_net_arm_sampling",
      &lyra_rt_logic8_resolved_net_arm_sampling);
  add("lyra_rt_logic8_resolved_net_sampled_get",
      &lyra_rt_logic8_resolved_net_sampled_get);
  add("lyra_rt_logic8_part_net_driver_set",
      &lyra_rt_logic8_part_net_driver_set);
  add("lyra_rt_logic8_whole_net_driver_set",
      &lyra_rt_logic8_whole_net_driver_set);
  add("lyra_rt_logic8_three_state_net_driver_set_with_enable",
      &lyra_rt_logic8_three_state_net_driver_set_with_enable);
  add("lyra_rt_logic16_cell_construct", &lyra_rt_logic16_cell_construct);
  add("lyra_rt_logic16_cell_destroy", &lyra_rt_logic16_cell_destroy);
  add("lyra_rt_logic16_cell_initialize", &lyra_rt_logic16_cell_initialize);
  add("lyra_rt_logic16_cell_set", &lyra_rt_logic16_cell_set);
  add("lyra_rt_logic16_cell_arm_sampling", &lyra_rt_logic16_cell_arm_sampling);
  add("lyra_rt_logic16_cell_sampled_get", &lyra_rt_logic16_cell_sampled_get);
  add("lyra_rt_logic16_cell_begin_takeover",
      &lyra_rt_logic16_cell_begin_takeover);
  add("lyra_rt_logic16_cell_drive_takeover",
      &lyra_rt_logic16_cell_drive_takeover);
  add("lyra_rt_logic16_cell_end_takeover", &lyra_rt_logic16_cell_end_takeover);
  add("lyra_rt_logic16_ref_begin_takeover",
      &lyra_rt_logic16_ref_begin_takeover);
  add("lyra_rt_logic16_ref_drive_takeover",
      &lyra_rt_logic16_ref_drive_takeover);
  add("lyra_rt_logic16_ref_end_takeover", &lyra_rt_logic16_ref_end_takeover);
  add("lyra_rt_logic16_cell_refer", &lyra_rt_logic16_cell_refer);
  add("lyra_rt_logic16_cell_open_for_write",
      &lyra_rt_logic16_cell_open_for_write);
  add("lyra_rt_logic16_shared_cell_make", &lyra_rt_logic16_shared_cell_make);
  add("lyra_rt_logic16_ref_get", &lyra_rt_logic16_ref_get);
  add("lyra_rt_logic16_ref_set", &lyra_rt_logic16_ref_set);
  add("lyra_rt_logic16_ref_arm_sampling", &lyra_rt_logic16_ref_arm_sampling);
  add("lyra_rt_logic16_ref_sampled_get", &lyra_rt_logic16_ref_sampled_get);
  add("lyra_rt_logic16_ref_open_for_write",
      &lyra_rt_logic16_ref_open_for_write);
  add("lyra_rt_logic16_value_cell_construct",
      &lyra_rt_logic16_value_cell_construct);
  add("lyra_rt_logic16_sampled_history_construct",
      &lyra_rt_logic16_sampled_history_construct);
  add("lyra_rt_logic16_sampled_history_destroy",
      &lyra_rt_logic16_sampled_history_destroy);
  add("lyra_rt_logic16_sampled_history_install",
      &lyra_rt_logic16_sampled_history_install);
  add("lyra_rt_logic16_sampled_history_push",
      &lyra_rt_logic16_sampled_history_push);
  add("lyra_rt_logic16_sampled_history_at",
      &lyra_rt_logic16_sampled_history_at);
  add("lyra_rt_logic16_land", &lyra_rt_logic16_land);
  add("lyra_rt_logic16_designation_set", &lyra_rt_logic16_designation_set);
  add("lyra_rt_logic16_resolved_net_construct",
      &lyra_rt_logic16_resolved_net_construct);
  add("lyra_rt_logic16_resolved_net_destroy",
      &lyra_rt_logic16_resolved_net_destroy);
  add("lyra_rt_logic16_net_initialize_tri_state",
      &lyra_rt_logic16_net_initialize_tri_state);
  add("lyra_rt_logic16_net_initialize_wired_and",
      &lyra_rt_logic16_net_initialize_wired_and);
  add("lyra_rt_logic16_net_initialize_wired_or",
      &lyra_rt_logic16_net_initialize_wired_or);
  add("lyra_rt_logic16_net_initialize_retaining",
      &lyra_rt_logic16_net_initialize_retaining);
  add("lyra_rt_logic16_resolved_net_begin_takeover",
      &lyra_rt_logic16_resolved_net_begin_takeover);
  add("lyra_rt_logic16_resolved_net_drive_takeover",
      &lyra_rt_logic16_resolved_net_drive_takeover);
  add("lyra_rt_logic16_resolved_net_end_takeover",
      &lyra_rt_logic16_resolved_net_end_takeover);
  add("lyra_rt_logic16_resolved_net_arm_sampling",
      &lyra_rt_logic16_resolved_net_arm_sampling);
  add("lyra_rt_logic16_resolved_net_sampled_get",
      &lyra_rt_logic16_resolved_net_sampled_get);
  add("lyra_rt_logic16_part_net_driver_set",
      &lyra_rt_logic16_part_net_driver_set);
  add("lyra_rt_logic16_whole_net_driver_set",
      &lyra_rt_logic16_whole_net_driver_set);
  add("lyra_rt_logic16_three_state_net_driver_set_with_enable",
      &lyra_rt_logic16_three_state_net_driver_set_with_enable);
  add("lyra_rt_logic32_cell_construct", &lyra_rt_logic32_cell_construct);
  add("lyra_rt_logic32_cell_destroy", &lyra_rt_logic32_cell_destroy);
  add("lyra_rt_logic32_cell_initialize", &lyra_rt_logic32_cell_initialize);
  add("lyra_rt_logic32_cell_set", &lyra_rt_logic32_cell_set);
  add("lyra_rt_logic32_cell_arm_sampling", &lyra_rt_logic32_cell_arm_sampling);
  add("lyra_rt_logic32_cell_sampled_get", &lyra_rt_logic32_cell_sampled_get);
  add("lyra_rt_logic32_cell_begin_takeover",
      &lyra_rt_logic32_cell_begin_takeover);
  add("lyra_rt_logic32_cell_drive_takeover",
      &lyra_rt_logic32_cell_drive_takeover);
  add("lyra_rt_logic32_cell_end_takeover", &lyra_rt_logic32_cell_end_takeover);
  add("lyra_rt_logic32_ref_begin_takeover",
      &lyra_rt_logic32_ref_begin_takeover);
  add("lyra_rt_logic32_ref_drive_takeover",
      &lyra_rt_logic32_ref_drive_takeover);
  add("lyra_rt_logic32_ref_end_takeover", &lyra_rt_logic32_ref_end_takeover);
  add("lyra_rt_logic32_cell_refer", &lyra_rt_logic32_cell_refer);
  add("lyra_rt_logic32_cell_open_for_write",
      &lyra_rt_logic32_cell_open_for_write);
  add("lyra_rt_logic32_shared_cell_make", &lyra_rt_logic32_shared_cell_make);
  add("lyra_rt_logic32_ref_get", &lyra_rt_logic32_ref_get);
  add("lyra_rt_logic32_ref_set", &lyra_rt_logic32_ref_set);
  add("lyra_rt_logic32_ref_arm_sampling", &lyra_rt_logic32_ref_arm_sampling);
  add("lyra_rt_logic32_ref_sampled_get", &lyra_rt_logic32_ref_sampled_get);
  add("lyra_rt_logic32_ref_open_for_write",
      &lyra_rt_logic32_ref_open_for_write);
  add("lyra_rt_logic32_value_cell_construct",
      &lyra_rt_logic32_value_cell_construct);
  add("lyra_rt_logic32_sampled_history_construct",
      &lyra_rt_logic32_sampled_history_construct);
  add("lyra_rt_logic32_sampled_history_destroy",
      &lyra_rt_logic32_sampled_history_destroy);
  add("lyra_rt_logic32_sampled_history_install",
      &lyra_rt_logic32_sampled_history_install);
  add("lyra_rt_logic32_sampled_history_push",
      &lyra_rt_logic32_sampled_history_push);
  add("lyra_rt_logic32_sampled_history_at",
      &lyra_rt_logic32_sampled_history_at);
  add("lyra_rt_logic32_land", &lyra_rt_logic32_land);
  add("lyra_rt_logic32_designation_set", &lyra_rt_logic32_designation_set);
  add("lyra_rt_logic32_resolved_net_construct",
      &lyra_rt_logic32_resolved_net_construct);
  add("lyra_rt_logic32_resolved_net_destroy",
      &lyra_rt_logic32_resolved_net_destroy);
  add("lyra_rt_logic32_net_initialize_tri_state",
      &lyra_rt_logic32_net_initialize_tri_state);
  add("lyra_rt_logic32_net_initialize_wired_and",
      &lyra_rt_logic32_net_initialize_wired_and);
  add("lyra_rt_logic32_net_initialize_wired_or",
      &lyra_rt_logic32_net_initialize_wired_or);
  add("lyra_rt_logic32_net_initialize_retaining",
      &lyra_rt_logic32_net_initialize_retaining);
  add("lyra_rt_logic32_resolved_net_begin_takeover",
      &lyra_rt_logic32_resolved_net_begin_takeover);
  add("lyra_rt_logic32_resolved_net_drive_takeover",
      &lyra_rt_logic32_resolved_net_drive_takeover);
  add("lyra_rt_logic32_resolved_net_end_takeover",
      &lyra_rt_logic32_resolved_net_end_takeover);
  add("lyra_rt_logic32_resolved_net_arm_sampling",
      &lyra_rt_logic32_resolved_net_arm_sampling);
  add("lyra_rt_logic32_resolved_net_sampled_get",
      &lyra_rt_logic32_resolved_net_sampled_get);
  add("lyra_rt_logic32_part_net_driver_set",
      &lyra_rt_logic32_part_net_driver_set);
  add("lyra_rt_logic32_whole_net_driver_set",
      &lyra_rt_logic32_whole_net_driver_set);
  add("lyra_rt_logic32_three_state_net_driver_set_with_enable",
      &lyra_rt_logic32_three_state_net_driver_set_with_enable);
  add("lyra_rt_logic64_cell_construct", &lyra_rt_logic64_cell_construct);
  add("lyra_rt_logic64_cell_destroy", &lyra_rt_logic64_cell_destroy);
  add("lyra_rt_logic64_cell_initialize", &lyra_rt_logic64_cell_initialize);
  add("lyra_rt_logic64_cell_set", &lyra_rt_logic64_cell_set);
  add("lyra_rt_logic64_cell_arm_sampling", &lyra_rt_logic64_cell_arm_sampling);
  add("lyra_rt_logic64_cell_sampled_get", &lyra_rt_logic64_cell_sampled_get);
  add("lyra_rt_logic64_cell_begin_takeover",
      &lyra_rt_logic64_cell_begin_takeover);
  add("lyra_rt_logic64_cell_drive_takeover",
      &lyra_rt_logic64_cell_drive_takeover);
  add("lyra_rt_logic64_cell_end_takeover", &lyra_rt_logic64_cell_end_takeover);
  add("lyra_rt_logic64_ref_begin_takeover",
      &lyra_rt_logic64_ref_begin_takeover);
  add("lyra_rt_logic64_ref_drive_takeover",
      &lyra_rt_logic64_ref_drive_takeover);
  add("lyra_rt_logic64_ref_end_takeover", &lyra_rt_logic64_ref_end_takeover);
  add("lyra_rt_logic64_cell_refer", &lyra_rt_logic64_cell_refer);
  add("lyra_rt_logic64_cell_open_for_write",
      &lyra_rt_logic64_cell_open_for_write);
  add("lyra_rt_logic64_shared_cell_make", &lyra_rt_logic64_shared_cell_make);
  add("lyra_rt_logic64_ref_get", &lyra_rt_logic64_ref_get);
  add("lyra_rt_logic64_ref_set", &lyra_rt_logic64_ref_set);
  add("lyra_rt_logic64_ref_arm_sampling", &lyra_rt_logic64_ref_arm_sampling);
  add("lyra_rt_logic64_ref_sampled_get", &lyra_rt_logic64_ref_sampled_get);
  add("lyra_rt_logic64_ref_open_for_write",
      &lyra_rt_logic64_ref_open_for_write);
  add("lyra_rt_logic64_value_cell_construct",
      &lyra_rt_logic64_value_cell_construct);
  add("lyra_rt_logic64_sampled_history_construct",
      &lyra_rt_logic64_sampled_history_construct);
  add("lyra_rt_logic64_sampled_history_destroy",
      &lyra_rt_logic64_sampled_history_destroy);
  add("lyra_rt_logic64_sampled_history_install",
      &lyra_rt_logic64_sampled_history_install);
  add("lyra_rt_logic64_sampled_history_push",
      &lyra_rt_logic64_sampled_history_push);
  add("lyra_rt_logic64_sampled_history_at",
      &lyra_rt_logic64_sampled_history_at);
  add("lyra_rt_logic64_land", &lyra_rt_logic64_land);
  add("lyra_rt_logic64_designation_set", &lyra_rt_logic64_designation_set);
  add("lyra_rt_logic64_resolved_net_construct",
      &lyra_rt_logic64_resolved_net_construct);
  add("lyra_rt_logic64_resolved_net_destroy",
      &lyra_rt_logic64_resolved_net_destroy);
  add("lyra_rt_logic64_net_initialize_tri_state",
      &lyra_rt_logic64_net_initialize_tri_state);
  add("lyra_rt_logic64_net_initialize_wired_and",
      &lyra_rt_logic64_net_initialize_wired_and);
  add("lyra_rt_logic64_net_initialize_wired_or",
      &lyra_rt_logic64_net_initialize_wired_or);
  add("lyra_rt_logic64_net_initialize_retaining",
      &lyra_rt_logic64_net_initialize_retaining);
  add("lyra_rt_logic64_resolved_net_begin_takeover",
      &lyra_rt_logic64_resolved_net_begin_takeover);
  add("lyra_rt_logic64_resolved_net_drive_takeover",
      &lyra_rt_logic64_resolved_net_drive_takeover);
  add("lyra_rt_logic64_resolved_net_end_takeover",
      &lyra_rt_logic64_resolved_net_end_takeover);
  add("lyra_rt_logic64_resolved_net_arm_sampling",
      &lyra_rt_logic64_resolved_net_arm_sampling);
  add("lyra_rt_logic64_resolved_net_sampled_get",
      &lyra_rt_logic64_resolved_net_sampled_get);
  add("lyra_rt_logic64_part_net_driver_set",
      &lyra_rt_logic64_part_net_driver_set);
  add("lyra_rt_logic64_whole_net_driver_set",
      &lyra_rt_logic64_whole_net_driver_set);
  add("lyra_rt_logic64_three_state_net_driver_set_with_enable",
      &lyra_rt_logic64_three_state_net_driver_set_with_enable);

  add("lyra_rt_bit_wide_cell_construct", &lyra_rt_bit_wide_cell_construct);
  add("lyra_rt_bit_wide_cell_destroy", &lyra_rt_bit_wide_cell_destroy);
  add("lyra_rt_bit_wide_cell_initialize", &lyra_rt_bit_wide_cell_initialize);
  add("lyra_rt_bit_wide_cell_set", &lyra_rt_bit_wide_cell_set);
  add("lyra_rt_bit_wide_cell_arm_sampling",
      &lyra_rt_bit_wide_cell_arm_sampling);
  add("lyra_rt_bit_wide_cell_sampled_get", &lyra_rt_bit_wide_cell_sampled_get);
  add("lyra_rt_bit_wide_cell_begin_takeover",
      &lyra_rt_bit_wide_cell_begin_takeover);
  add("lyra_rt_bit_wide_cell_drive_takeover",
      &lyra_rt_bit_wide_cell_drive_takeover);
  add("lyra_rt_bit_wide_cell_end_takeover",
      &lyra_rt_bit_wide_cell_end_takeover);
  add("lyra_rt_bit_wide_ref_begin_takeover",
      &lyra_rt_bit_wide_ref_begin_takeover);
  add("lyra_rt_bit_wide_ref_drive_takeover",
      &lyra_rt_bit_wide_ref_drive_takeover);
  add("lyra_rt_bit_wide_ref_end_takeover", &lyra_rt_bit_wide_ref_end_takeover);
  add("lyra_rt_bit_wide_cell_refer", &lyra_rt_bit_wide_cell_refer);
  add("lyra_rt_bit_wide_cell_open_for_write",
      &lyra_rt_bit_wide_cell_open_for_write);
  add("lyra_rt_bit_wide_shared_cell_make", &lyra_rt_bit_wide_shared_cell_make);
  add("lyra_rt_bit_wide_ref_get", &lyra_rt_bit_wide_ref_get);
  add("lyra_rt_bit_wide_ref_set", &lyra_rt_bit_wide_ref_set);
  add("lyra_rt_bit_wide_ref_arm_sampling", &lyra_rt_bit_wide_ref_arm_sampling);
  add("lyra_rt_bit_wide_ref_sampled_get", &lyra_rt_bit_wide_ref_sampled_get);
  add("lyra_rt_bit_wide_ref_open_for_write",
      &lyra_rt_bit_wide_ref_open_for_write);
  add("lyra_rt_bit_wide_value_cell_construct",
      &lyra_rt_bit_wide_value_cell_construct);
  add("lyra_rt_bit_wide_value_cell_destroy",
      &lyra_rt_bit_wide_value_cell_destroy);
  add("lyra_rt_bit_wide_sampled_history_construct",
      &lyra_rt_bit_wide_sampled_history_construct);
  add("lyra_rt_bit_wide_sampled_history_destroy",
      &lyra_rt_bit_wide_sampled_history_destroy);
  add("lyra_rt_bit_wide_sampled_history_install",
      &lyra_rt_bit_wide_sampled_history_install);
  add("lyra_rt_bit_wide_sampled_history_push",
      &lyra_rt_bit_wide_sampled_history_push);
  add("lyra_rt_bit_wide_sampled_history_at",
      &lyra_rt_bit_wide_sampled_history_at);
  add("lyra_rt_bit_wide_land", &lyra_rt_bit_wide_land);
  add("lyra_rt_bit_wide_designation_set", &lyra_rt_bit_wide_designation_set);
  add("lyra_rt_bit_wide_insert_designated_bits",
      &lyra_rt_bit_wide_insert_designated_bits);
  add("lyra_rt_bit_wide_resolved_net_construct",
      &lyra_rt_bit_wide_resolved_net_construct);
  add("lyra_rt_bit_wide_resolved_net_destroy",
      &lyra_rt_bit_wide_resolved_net_destroy);
  add("lyra_rt_bit_wide_net_initialize_tri_state",
      &lyra_rt_bit_wide_net_initialize_tri_state);
  add("lyra_rt_bit_wide_net_initialize_wired_and",
      &lyra_rt_bit_wide_net_initialize_wired_and);
  add("lyra_rt_bit_wide_net_initialize_wired_or",
      &lyra_rt_bit_wide_net_initialize_wired_or);
  add("lyra_rt_bit_wide_net_initialize_retaining",
      &lyra_rt_bit_wide_net_initialize_retaining);
  add("lyra_rt_bit_wide_resolved_net_begin_takeover",
      &lyra_rt_bit_wide_resolved_net_begin_takeover);
  add("lyra_rt_bit_wide_resolved_net_drive_takeover",
      &lyra_rt_bit_wide_resolved_net_drive_takeover);
  add("lyra_rt_bit_wide_resolved_net_end_takeover",
      &lyra_rt_bit_wide_resolved_net_end_takeover);
  add("lyra_rt_bit_wide_resolved_net_arm_sampling",
      &lyra_rt_bit_wide_resolved_net_arm_sampling);
  add("lyra_rt_bit_wide_resolved_net_sampled_get",
      &lyra_rt_bit_wide_resolved_net_sampled_get);
  add("lyra_rt_bit_wide_part_net_driver_set",
      &lyra_rt_bit_wide_part_net_driver_set);
  add("lyra_rt_bit_wide_whole_net_driver_set",
      &lyra_rt_bit_wide_whole_net_driver_set);

  add("lyra_rt_logic_wide_cell_construct", &lyra_rt_logic_wide_cell_construct);
  add("lyra_rt_logic_wide_cell_destroy", &lyra_rt_logic_wide_cell_destroy);
  add("lyra_rt_logic_wide_cell_initialize",
      &lyra_rt_logic_wide_cell_initialize);
  add("lyra_rt_logic_wide_cell_set", &lyra_rt_logic_wide_cell_set);
  add("lyra_rt_logic_wide_cell_arm_sampling",
      &lyra_rt_logic_wide_cell_arm_sampling);
  add("lyra_rt_logic_wide_cell_sampled_get",
      &lyra_rt_logic_wide_cell_sampled_get);
  add("lyra_rt_logic_wide_cell_begin_takeover",
      &lyra_rt_logic_wide_cell_begin_takeover);
  add("lyra_rt_logic_wide_cell_drive_takeover",
      &lyra_rt_logic_wide_cell_drive_takeover);
  add("lyra_rt_logic_wide_cell_end_takeover",
      &lyra_rt_logic_wide_cell_end_takeover);
  add("lyra_rt_logic_wide_ref_begin_takeover",
      &lyra_rt_logic_wide_ref_begin_takeover);
  add("lyra_rt_logic_wide_ref_drive_takeover",
      &lyra_rt_logic_wide_ref_drive_takeover);
  add("lyra_rt_logic_wide_ref_end_takeover",
      &lyra_rt_logic_wide_ref_end_takeover);
  add("lyra_rt_logic_wide_cell_refer", &lyra_rt_logic_wide_cell_refer);
  add("lyra_rt_logic_wide_cell_open_for_write",
      &lyra_rt_logic_wide_cell_open_for_write);
  add("lyra_rt_logic_wide_shared_cell_make",
      &lyra_rt_logic_wide_shared_cell_make);
  add("lyra_rt_logic_wide_ref_get", &lyra_rt_logic_wide_ref_get);
  add("lyra_rt_logic_wide_ref_set", &lyra_rt_logic_wide_ref_set);
  add("lyra_rt_logic_wide_ref_arm_sampling",
      &lyra_rt_logic_wide_ref_arm_sampling);
  add("lyra_rt_logic_wide_ref_sampled_get",
      &lyra_rt_logic_wide_ref_sampled_get);
  add("lyra_rt_logic_wide_ref_open_for_write",
      &lyra_rt_logic_wide_ref_open_for_write);
  add("lyra_rt_logic_wide_value_cell_construct",
      &lyra_rt_logic_wide_value_cell_construct);
  add("lyra_rt_logic_wide_value_cell_destroy",
      &lyra_rt_logic_wide_value_cell_destroy);
  add("lyra_rt_logic_wide_sampled_history_construct",
      &lyra_rt_logic_wide_sampled_history_construct);
  add("lyra_rt_logic_wide_sampled_history_destroy",
      &lyra_rt_logic_wide_sampled_history_destroy);
  add("lyra_rt_logic_wide_sampled_history_install",
      &lyra_rt_logic_wide_sampled_history_install);
  add("lyra_rt_logic_wide_sampled_history_push",
      &lyra_rt_logic_wide_sampled_history_push);
  add("lyra_rt_logic_wide_sampled_history_at",
      &lyra_rt_logic_wide_sampled_history_at);
  add("lyra_rt_logic_wide_land", &lyra_rt_logic_wide_land);
  add("lyra_rt_logic_wide_designation_set",
      &lyra_rt_logic_wide_designation_set);
  add("lyra_rt_logic_wide_insert_designated_bits",
      &lyra_rt_logic_wide_insert_designated_bits);
  add("lyra_rt_logic_wide_resolved_net_construct",
      &lyra_rt_logic_wide_resolved_net_construct);
  add("lyra_rt_logic_wide_resolved_net_destroy",
      &lyra_rt_logic_wide_resolved_net_destroy);
  add("lyra_rt_logic_wide_net_initialize_tri_state",
      &lyra_rt_logic_wide_net_initialize_tri_state);
  add("lyra_rt_logic_wide_net_initialize_wired_and",
      &lyra_rt_logic_wide_net_initialize_wired_and);
  add("lyra_rt_logic_wide_net_initialize_wired_or",
      &lyra_rt_logic_wide_net_initialize_wired_or);
  add("lyra_rt_logic_wide_net_initialize_retaining",
      &lyra_rt_logic_wide_net_initialize_retaining);
  add("lyra_rt_logic_wide_resolved_net_begin_takeover",
      &lyra_rt_logic_wide_resolved_net_begin_takeover);
  add("lyra_rt_logic_wide_resolved_net_drive_takeover",
      &lyra_rt_logic_wide_resolved_net_drive_takeover);
  add("lyra_rt_logic_wide_resolved_net_end_takeover",
      &lyra_rt_logic_wide_resolved_net_end_takeover);
  add("lyra_rt_logic_wide_resolved_net_arm_sampling",
      &lyra_rt_logic_wide_resolved_net_arm_sampling);
  add("lyra_rt_logic_wide_resolved_net_sampled_get",
      &lyra_rt_logic_wide_resolved_net_sampled_get);
  add("lyra_rt_logic_wide_part_net_driver_set",
      &lyra_rt_logic_wide_part_net_driver_set);
  add("lyra_rt_logic_wide_whole_net_driver_set",
      &lyra_rt_logic_wide_whole_net_driver_set);
  add("lyra_rt_logic_wide_three_state_net_driver_set_with_enable",
      &lyra_rt_logic_wide_three_state_net_driver_set_with_enable);
}

// What the runtime library publishes, each entry at the shape its own
// definition states. The entries are also the answer to what this backend can
// carry out: an entry's name composes a value domain with an operation, and the
// pairs the library implements are a subset of the pairs that compose.
//
// Each shape is read off the function the library defines, which is linked
// into this compiler from the same sources the shipped library is built from,
// so no shape here can differ from the one a program links. Which entries are
// listed, and under what name, is written out by hand.
auto PublishedEntries()
    -> const std::map<std::string, support::MachineSignature>& {
  static const std::map<std::string, support::MachineSignature> kPublished =
      [] {
        std::map<std::string, support::MachineSignature> listed;
        auto add = [&](std::string_view name, auto* fn) {
          listed.emplace(
              name, support::MachineSignatureOf<decltype(fn)>::Get());
        };
        BindEngineEntries(add);
        BindValueEntries(add);
        BindWriteEntries(add);
        BindMemberOperationEntries(add);
        BindStorageEntries(add);
        BindIntegralLayoutEntries(add);
        return listed;
      }();
  return kPublished;
}

// The runtime entries a generated module calls that the library does not
// publish, listed in the order the module names them and empty when it names
// none. Everything else a module leaves undefined is resolved elsewhere --
// another unit's generated symbol, a foreign function, the host's allocator --
// so the runtime entry family is the only one answerable here.
auto UnpublishedEntries(
    const llvm::Module& module,
    const std::map<std::string, support::MachineSignature>& published)
    -> std::string {
  std::string unpublished;
  for (const llvm::Function& fn : module.functions()) {
    if (!fn.isDeclaration()) {
      continue;
    }
    const std::string name = fn.getName().str();
    if (!name.starts_with(backend::llvm_backend::kRuntimeSymbolPrefix)) {
      continue;
    }
    if (published.contains(name)) {
      continue;
    }
    if (!unpublished.empty()) {
      unpublished += ", ";
    }
    unpublished += std::format("'{}'", name);
  }
  return unpublished;
}

// The entries this module calls at a shape other than the one their definitions
// have. The module states a shape by how it declares the call, and it derives
// that from the types at the call site; the definition states one of its own.
// Nothing else compares them -- an untyped handle carries no type to disagree
// about -- so a mismatch runs, and reads whatever the machine passed in the
// register the other side used for something else.
auto MismatchedEntries(
    const llvm::Module& module,
    const std::map<std::string, support::MachineSignature>& published)
    -> std::string {
  std::string mismatched;
  const auto report = [&](std::string_view name, std::string_view what,
                          std::optional<support::MachineKind> called,
                          support::MachineKind defined) {
    if (!mismatched.empty()) {
      mismatched += "; ";
    }
    mismatched += std::format(
        "{} is called with {} {} where its definition has {}", name, what,
        called.has_value() ? support::MachineKindName(*called)
                           : "an unclassified machine type",
        support::MachineKindName(defined));
  };
  for (const llvm::Function& fn : module.functions()) {
    if (!fn.isDeclaration()) {
      continue;
    }
    const std::string name = fn.getName().str();
    const auto entry = published.find(name);
    if (entry == published.end()) {
      continue;
    }
    const support::MachineSignature& defined = entry->second;
    const llvm::FunctionType& called = *fn.getFunctionType();
    const std::optional<support::MachineKind> result =
        backend::llvm_backend::MachineKindOf(called.getReturnType());
    if (result != defined.Returns()) {
      report(name, "a result of", result, defined.Returns());
    }
    const std::span<const support::MachineKind> takes = defined.Takes();
    if (called.getNumParams() != takes.size()) {
      if (!mismatched.empty()) {
        mismatched += "; ";
      }
      mismatched += std::format(
          "{} is called with {} operands where its definition takes {}", name,
          called.getNumParams(), takes.size());
      continue;
    }
    for (unsigned i = 0; i < called.getNumParams(); ++i) {
      const std::optional<support::MachineKind> operand =
          backend::llvm_backend::MachineKindOf(called.getParamType(i));
      if (operand != takes[i]) {
        report(name, std::format("operand {} of", i), operand, takes[i]);
      }
    }
  }
  return mismatched;
}

// A generated module and the runtime library disagreeing on the entries between
// them is this compiler's own defect, and it is caught here because it is the
// one place both are visible.
void CheckAgainstRuntime(const backend::llvm_backend::EmittedModule& module) {
  // Left to the link, an entry nothing publishes is a symbol nothing defines,
  // told without the unit that called it.
  const std::string unpublished =
      UnpublishedEntries(module.Module(), PublishedEntries());
  if (!unpublished.empty()) {
    throw InternalError(
        std::format(
            "runtime abi: the generated module calls entries the runtime "
            "library does not publish: {}",
            unpublished));
  }
  // Left to run, a call reads whatever the machine left in the register the
  // other side used for something else -- a plausible value, not a failure.
  const std::string mismatched =
      MismatchedEntries(module.Module(), PublishedEntries());
  if (!mismatched.empty()) {
    throw InternalError(
        std::format(
            "runtime abi: the generated module and the runtime "
            "library disagree on an entry's shape: {}",
            mismatched));
  }
}

// A unit's module, and the form it was emitted from, which the design root's
// entry is emitted from as well.
struct UnitModule {
  lir::CompilationUnit lowered;
  backend::llvm_backend::EmittedModule module;
};

auto EmitUnitModule(
    const mir::CompilationUnit& unit, const source::PresumedLocs& positions,
    const ObjectBuild& build, diag::DiagnosticSink& sink)
    -> std::optional<UnitModule> {
  auto lowered = compiler::LowerUnitToExecutable(
      unit, build.passes, backend::llvm_backend::TypeOperationCollectionOf,
      sink);
  if (!lowered) {
    return std::nullopt;
  }
  auto emitted = [&] {
    const profiling::TimeTraceScope traced(
        "emit LLVM IR", [&] { return unit.body_name; });
    return backend::llvm_backend::EmitModule(
        *lowered,
        driver::LineTablesFor(
            build.code_gen.debug_info, positions, build.compilation_directory),
        LlvmLevelOf(build.code_gen.optimization), build.code_gen.sanitizer,
        sink);
  }();
  if (!emitted) {
    return std::nullopt;
  }
  CheckAgainstRuntime(*emitted);
  return UnitModule{
      .lowered = *std::move(lowered), .module = *std::move(emitted)};
}

// What a unit's module is compiled to under a build: machine code where the
// link only links, and what a link optimizing the program together with the
// runtime reads where it does -- the same two forms the host C++ compiler is
// asked for, so a design is optimized alike whichever backend compiles it.
auto OutputFor(driver::LinkTimeOptimization link_time)
    -> backend::llvm_backend::ModuleOutput {
  switch (link_time) {
    case driver::LinkTimeOptimization::kNone:
      return backend::llvm_backend::ModuleOutput::kObject;
    case driver::LinkTimeOptimization::kThin:
      return backend::llvm_backend::ModuleOutput::kThinLtoBitcode;
  }
  std::unreachable();
}

// What the code generator is asked for under `build`, which every action whose
// output it makes reads.
void AddCodeGeneration(driver::Action& action, const ObjectBuild& build) {
  action.InputExecutable("code generator", build.code_generator);
  action.Input(
      "output",
      std::format("{}", std::to_underlying(OutputFor(build.link_time))));
  action.Input("level", driver::OptimizationFlag(build.code_gen.optimization));
  action.Input(
      "sanitizer",
      std::format("{}", std::to_underlying(build.code_gen.sanitizer)));
}

// What `module` compiles to under this build, as the output of `action`,
// performed now or found kept.
auto CompileModuleAs(
    const driver::Action& action, backend::llvm_backend::EmittedModule module,
    const ObjectBuild& build, driver::ActionCache& actions)
    -> diag::Result<driver::ActionResult> {
  const backend::llvm_backend::ModuleOutput form = OutputFor(build.link_time);
  const llvm::OptimizationLevel level =
      LlvmLevelOf(build.code_gen.optimization);
  return actions.Execute(
      action, [&](const std::filesystem::path& output) -> diag::Result<void> {
        return backend::llvm_backend::CompileModule(
            std::move(module), output, level, form, build.code_gen.sanitizer);
      });
}

// What a module compiles to under this build, named by the module's own text.
auto CompileObject(
    backend::llvm_backend::EmittedModule module, const ObjectBuild& build,
    driver::ActionCache& actions) -> diag::Result<driver::ActionResult> {
  driver::Action action("compile LLVM module");
  action.Input("module", module.Print());
  AddCodeGeneration(action, build);
  return CompileModuleAs(action, std::move(module), build, actions);
}

// The action of compiling the record of where each of `pieces` lies, named by
// what that record is made from, so a build finds it kept without making it.
auto SourceLocationsAction(
    std::string_view unit_name, std::string_view body_name,
    std::span<const source::SpanId> pieces,
    const source::PresumedLocs& positions, const ObjectBuild& build)
    -> driver::Action {
  driver::Action action("compile a body's source locations");
  action.Input("unit", unit_name);
  action.Input("body", body_name);
  action.InputDigest("positions", driver::DigestOfPositions(pieces, positions));
  AddCodeGeneration(action, build);
  return action;
}

// What an object of `kind` is to a run that records itself, and whether this
// run made it or took it from the store, which is the difference between a
// unit that cost the run its code generation and one that cost it nothing.
auto ArtifactOf(
    const driver::ActionResult& object, statistics::ArtifactKind kind)
    -> diag::Result<statistics::Artifact> {
  std::error_code ec;
  const std::uintmax_t bytes = std::filesystem::file_size(object.path, ec);
  if (ec) {
    return diag::Fail(
        diag::DiagCode::kHostIoError, "cannot read the size of '{}' ({})",
        object.path.string(), ec.message());
  }
  return statistics::Artifact{
      .kind = kind,
      .name = stable_hash::HexOf(object.digest) + ".o",
      .bytes = static_cast<std::uint64_t>(bytes),
      .made = object.performed};
}

// `code`, the compiled code of the body `body_name` of the unit `unit_name`,
// and beside it the static data recording where each of `pieces` lies, which
// that code names, compiled from where `positions` says. The data is made from
// those alone, so a body whose code an earlier build kept is given its data
// the same way as one lowered now. Whatever stops it is reported into `sink`,
// and nothing comes back.
auto CompileBody(
    driver::ActionResult code, std::string unit_name, std::string body_name,
    std::span<const source::SpanId> pieces,
    const source::PresumedLocs& positions, const ObjectBuild& build,
    driver::ActionCache& actions, diag::DiagnosticSink& sink)
    -> std::optional<CompiledBody> {
  CompiledBody compiled{.code = std::move(code), .data = std::nullopt};
  if (pieces.empty()) {
    return compiled;
  }
  const driver::Action action =
      SourceLocationsAction(unit_name, body_name, pieces, positions, build);
  if (std::optional<driver::ActionResult> kept = actions.Find(action)) {
    compiled.data = *std::move(kept);
    return compiled;
  }
  auto module = backend::llvm_backend::EmitModule(
      compiler::LowerStaticData(
          mir::SourceLocationUnit(
              std::move(unit_name), std::move(body_name), pieces, positions)),
      std::nullopt, LlvmLevelOf(build.code_gen.optimization),
      build.code_gen.sanitizer, sink);
  if (!module) {
    return std::nullopt;
  }
  auto data = CompileModuleAs(action, *std::move(module), build, actions);
  if (!data) {
    sink.Report(std::move(data.error()));
    return std::nullopt;
  }
  compiled.data = *std::move(data);
  return compiled;
}

// What each object `body` compiled to is to a run that records itself.
auto ArtifactsOf(const CompiledBody& body)
    -> diag::Result<std::vector<statistics::Artifact>> {
  std::vector<statistics::Artifact> artifacts;
  auto code = ArtifactOf(body.code, statistics::ArtifactKind::kObject);
  if (!code) {
    return std::unexpected(std::move(code.error()));
  }
  artifacts.push_back(*std::move(code));
  if (body.data.has_value()) {
    auto data =
        ArtifactOf(*body.data, statistics::ArtifactKind::kStaticDataObject);
    if (!data) {
      return std::unexpected(std::move(data.error()));
    }
    artifacts.push_back(*std::move(data));
  }
  return artifacts;
}

// Whether `body` was taken whole from what an earlier build kept, each of its
// objects compiled by nothing in this one.
auto WasKept(const CompiledBody& body) -> bool {
  return !body.code.performed &&
         !(body.data.has_value() && body.data->performed);
}

// Adds what `body` compiled to, its code first, to what the program links.
void AppendObjects(
    std::vector<driver::ActionResult>& objects, CompiledBody body) {
  objects.push_back(std::move(body.code));
  if (body.data.has_value()) {
    objects.push_back(*std::move(body.data));
  }
}

// What lowering a body past HIR made, which is all a build needs of it once
// its code is compiled: that code's object, every piece of source whose
// record the code names, and what the body states of the foreign name space.
struct LoweredBody {
  driver::ActionResult code;
  std::vector<source::SpanId> pieces;
  std::optional<std::string> foreign;
};

// The action of taking `body` from HIR to its object under this build: what
// the lowering reads, which `body` states as one fingerprint, what the code
// generator is asked for, and in a build stating lines for a debugger, where
// each of the body's pieces of source lies. As rustc reuses a codegen unit
// whose inputs are all unchanged, a body whose action is the same is not
// lowered again.
auto LoweringAction(
    const compiler::BodyToLower& body, const source::PresumedLocs& positions,
    const ObjectBuild& build) -> driver::Action {
  const hir::CompilationUnit& hir = body.Hir();
  driver::Action action("lower a body to its object");
  action.Input("unit", hir.name);
  action.Input("body", hir.body_name);
  action.InputDigest("lowering", body.InputsFingerprint());
  AddCodeGeneration(action, build);
  const std::optional<source::LineTables> lines = driver::LineTablesFor(
      build.code_gen.debug_info, positions, build.compilation_directory);
  if (lines.has_value()) {
    action.InputDigest("lines", driver::DigestOfLineTables(*lines));
  }
  return action;
}

// `body` lowered past HIR and its code compiled, now. Whatever stops it is
// reported into `sink`, and nothing comes back.
auto LowerBody(
    const compiler::BodyToLower& body, const source::PresumedLocs& positions,
    const ObjectBuild& build, driver::ActionCache& actions,
    diag::DiagnosticSink& sink) -> std::optional<LoweredBody> {
  auto unit = body.Lower(sink);
  if (!unit) {
    return std::nullopt;
  }
  auto emitted = EmitUnitModule(*unit, positions, build, sink);
  if (!emitted) {
    return std::nullopt;
  }
  auto code = [&] {
    const profiling::TimeTraceScope traced(
        "generate object", [&] { return unit->body_name; });
    return CompileObject(std::move(emitted->module), build, actions);
  }();
  if (!code) {
    sink.Report(std::move(code.error()));
    return std::nullopt;
  }
  return LoweredBody{
      .code = *std::move(code),
      .pieces = mir::SourceLocationPieces(*unit),
      .foreign = dpi::AbiFragmentOf(*unit)};
}

}  // namespace

auto BuildUnit(
    const compiler::BodyToLower& body, const source::PresumedLocs& positions,
    const ObjectBuild& build, driver::ActionCache& actions,
    diag::DiagnosticSink& sink) -> std::optional<BuiltUnit> {
  const base::WorkStage stage("llvm");
  const hir::CompilationUnit& hir = body.Hir();
  std::optional<LoweredBody> lowered = actions.Execute<LoweredBody>(
      LoweringAction(body, positions, build), sink,
      [&] { return LowerBody(body, positions, build, actions, sink); });
  if (!lowered.has_value()) {
    return std::nullopt;
  }
  auto compiled = CompileBody(
      std::move(lowered->code), hir.name, hir.body_name, lowered->pieces,
      positions, build, actions, sink);
  if (!compiled) {
    return std::nullopt;
  }
  if (WasKept(*compiled)) {
    status::UpToDate();
  }
  auto artifacts = ArtifactsOf(*compiled);
  if (!artifacts) {
    sink.Report(std::move(artifacts.error()));
    return std::nullopt;
  }
  statistics::RecordBody(hir.body_name, hir.source_name, *std::move(artifacts));
  return BuiltUnit{
      .compiled = *std::move(compiled),
      .dpi_fragment = std::move(lowered->foreign)};
}

void ProgramSink::Collect(BuiltUnit unit) {
  const base::WorkStage stage("llvm");
  AppendObjects(program_.objects, std::move(unit.compiled));
  if (unit.dpi_fragment.has_value()) {
    dpi::AddAbiFragment(program_.dpi_fragments, *std::move(unit.dpi_fragment));
  }
}

auto ProgramSink::Finish(
    const mir::CompilationUnit& root, const source::PresumedLocs& positions,
    std::string_view notices, const ObjectBuild& build,
    driver::ActionCache& actions,
    diag::DiagnosticSink& sink) && -> std::optional<ProgramObjects> {
  const base::WorkStage stage("llvm");
  auto emitted = EmitUnitModule(root, positions, build, sink);
  if (!emitted) {
    return std::nullopt;
  }
  backend::llvm_backend::EmittedModule entry =
      backend::llvm_backend::EmitProgramEntry(emitted->lowered, notices);
  CheckAgainstRuntime(entry);
  auto code = CompileObject(std::move(emitted->module), build, actions);
  if (!code) {
    sink.Report(std::move(code.error()));
    return std::nullopt;
  }
  auto compiled = CompileBody(
      *std::move(code), root.name, root.body_name,
      mir::SourceLocationPieces(root), positions, build, actions, sink);
  if (!compiled) {
    return std::nullopt;
  }
  auto entry_object = CompileObject(std::move(entry), build, actions);
  if (!entry_object) {
    sink.Report(std::move(entry_object.error()));
    return std::nullopt;
  }
  auto artifacts = ArtifactsOf(*compiled);
  auto entry_artifact =
      ArtifactOf(*entry_object, statistics::ArtifactKind::kObject);
  if (!artifacts || !entry_artifact) {
    sink.Report(
        std::move(!artifacts ? artifacts.error() : entry_artifact.error()));
    return std::nullopt;
  }
  artifacts->push_back(*std::move(entry_artifact));
  statistics::RecordBody(
      root.body_name, root.source_name, *std::move(artifacts));
  AppendObjects(program_.objects, *std::move(compiled));
  program_.objects.push_back(*std::move(entry_object));
  return std::move(program_);
}

auto LlvmLevelOf(driver::OptimizationLevel optimization)
    -> llvm::OptimizationLevel {
  switch (optimization) {
    case driver::OptimizationLevel::kO0:
      return llvm::OptimizationLevel::O0;
    case driver::OptimizationLevel::kO1:
      return llvm::OptimizationLevel::O1;
    case driver::OptimizationLevel::kO2:
      return llvm::OptimizationLevel::O2;
    case driver::OptimizationLevel::kO3:
      return llvm::OptimizationLevel::O3;
  }
  std::unreachable();
}

}  // namespace lyra::program
