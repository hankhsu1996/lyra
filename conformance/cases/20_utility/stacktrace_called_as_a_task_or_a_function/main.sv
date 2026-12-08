// $stacktrace retrieves the call stack from the context calling it up to the
// top-level process; called as a task it displays that information, and called
// as a function it returns it as a string (LRM 20.17.2). What the information
// says is left to the tool, so the checks read only that each form ran, in a
// process, in a function and in a task that has waited.
module Top;
  string from_a_process;
  string from_a_function;
  string from_a_task;
  int progress;

  function automatic string trace_in_a_function();
    return $stacktrace;
  endfunction

  task automatic trace_in_a_task(output string trace);
    #1;
    $stacktrace;
    trace = $stacktrace;
  endtask

  initial begin
    progress = 1;
    $stacktrace;
    progress = 2;
    $stacktrace();
    progress = 3;
    from_a_process = $stacktrace;
    from_a_function = trace_in_a_function();
    trace_in_a_task(from_a_task);
    progress = 4;
  end

  final begin
    if (progress !== 4)
      $fatal(1, "the calls reached %0d, expected 4", progress);
    $display("All checks passed");
  end
endmodule
