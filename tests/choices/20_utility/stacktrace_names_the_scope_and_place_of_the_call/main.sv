// What $stacktrace says is left to the tool (LRM 20.17.2). Lyra answers with
// the frame the call is made in, as a panic names where it was raised: the
// hierarchical name of the scope the call is written in, as %m gives it (LRM
// 21.2.1.1), then "at" and the file, line and column of the call, the file and
// line being the ones `__FILE__ and `__LINE__ expand to there (LRM 22.13).
module Top;
  string from_a_process;
  string from_a_function;
  string from_a_task;
  string from_a_continuous_assignment;
  int process_line;
  int function_line;
  int task_line;
  int continuous_assignment_line;

  function automatic string trace_in_a_function(output int line);
    line = `__LINE__; return $stacktrace;
  endfunction

  task automatic trace_in_a_task(output string trace, output int line);
    #1;
    line = `__LINE__; trace = $stacktrace;
  endtask

  assign from_a_continuous_assignment = $stacktrace;
  initial continuous_assignment_line = `__LINE__ - 1;

  function automatic string place(int line, int column);
    return $sformatf("%s:%0d:%0d", `__FILE__, line, column);
  endfunction

  initial begin
    process_line = `__LINE__; from_a_process = $stacktrace;
    from_a_function = trace_in_a_function(function_line);
    trace_in_a_task(from_a_task, task_line);

    if (from_a_process != {"Top at ", place(process_line, 48)})
      $fatal(1, "a process's trace is '%s'", from_a_process);
    if (from_a_function !=
        {"Top.trace_in_a_function at ", place(function_line, 30)})
      $fatal(1, "a function's trace is '%s'", from_a_function);
    if (from_a_task != {"Top.trace_in_a_task at ", place(task_line, 31)})
      $fatal(1, "a task's trace is '%s'", from_a_task);
    if (from_a_continuous_assignment !=
        {"Top at ", place(continuous_assignment_line, 41)})
      $fatal(1, "a continuous assignment's trace is '%s'",
             from_a_continuous_assignment);
    $display("All checks passed");
  end
endmodule
