// An @* list holds every net and variable that appears in its statement but one
// that appears only as the target of an assignment or only in a timing control,
// and what appears "in subroutine calls" is named among what it includes (LRM
// 9.4.2.2). So a variable handed to an output formal runs the statement again
// when another process writes it, whatever subroutine the formal is of -- a
// function, a task, a method, a system subroutine -- and wherever the call
// stands, and one handed to an inout or a ref formal does too, while the target
// of an assignment does not. A call in an immediate assertion's action block is
// one of the statement's calls: it is an always_comb whose list the expressions
// of an action block add nothing to (LRM 9.2.2.2.1), and an @* has no such
// exception, whether the action runs at once or is deferred, whose arguments
// are evaluated as the statement runs (LRM 16.4).
class Box;
  function void put(output int o);
    o = 3;
  endfunction
endclass

module Top;
  int go = 0;
  Box box = new;

  function automatic void put(output int o);
    o = 3;
  endfunction

  task automatic put_later(output int o);
    o = 3;
  endtask

  function automatic int put_and_answer(output int o);
    o = 3;
    return 1;
  endfunction

  function automatic void put_back(inout int o);
    o = 3;
  endfunction

  function automatic void put_there(ref int o);
    o = 3;
  endfunction

  int by_function, by_task, in_expression, by_method, by_scan, by_inout, by_ref;
  int by_assignment, element[4], at;
  string by_format;
  int answered;
  int function_runs, task_runs, expression_runs, method_runs, scan_runs;
  int format_runs, inout_runs, ref_runs, assignment_runs, element_runs;

  always @* begin
    if (go) function_runs = function_runs + 1;
    put(by_function);
  end
  always @* begin
    if (go) task_runs = task_runs + 1;
    put_later(by_task);
  end
  always @* begin
    if (go) expression_runs = expression_runs + 1;
    answered = put_and_answer(in_expression);
  end
  always @* begin
    if (go) method_runs = method_runs + 1;
    box.put(by_method);
  end
  always @* begin
    if (go) scan_runs = scan_runs + 1;
    void'($sscanf("5", "%d", by_scan));
  end
  always @* begin
    if (go) format_runs = format_runs + 1;
    $swrite(by_format, "%0d", 5);
  end
  always @* begin
    if (go) inout_runs = inout_runs + 1;
    put_back(by_inout);
  end
  always @* begin
    if (go) ref_runs = ref_runs + 1;
    put_there(by_ref);
  end
  always @* begin
    if (go) assignment_runs = assignment_runs + 1;
    by_assignment = 3;
  end
  always @* begin
    if (go) element_runs = element_runs + 1;
    put(element[at]);
  end

  function automatic void take(input int i);
  endfunction

  bit holds = 1;
  int in_action = 3, out_of_action = 3, in_deferred = 3, in_comb = 3;
  int action_runs, out_action_runs, deferred_runs, comb_runs;

  always @* begin
    if (go) action_runs = action_runs + 1;
    assert (holds) else take(in_action);
  end
  always @* begin
    if (go) out_action_runs = out_action_runs + 1;
    assert (holds) else put(out_of_action);
  end
  always @* begin
    if (go) deferred_runs = deferred_runs + 1;
    assert #0 (holds) else take(in_deferred);
  end
  always_comb begin
    if (go) comb_runs = comb_runs + 1;
    assert (holds) else take(in_comb);
  end

  task automatic Expect(string what, int runs, int value, int runs_wanted,
                        int value_wanted);
    if (runs !== runs_wanted)
      $fatal(1, "a write of the %s ran the statement %0d times in all, expected %0d",
             what, runs, runs_wanted);
    if (value !== value_wanted)
      $fatal(1, "the %s was %0d, expected %0d", what, value, value_wanted);
  endtask

  initial begin
    #1;
    go = 1;
    #1;
    by_function = 9;
    by_task = 9;
    in_expression = 9;
    by_method = 9;
    by_scan = 9;
    by_format = "9";
    by_inout = 9;
    by_ref = 9;
    by_assignment = 9;
    element[0] = 9;
    in_action = 9;
    out_of_action = 9;
    in_deferred = 9;
    in_comb = 9;
    #1;
    Expect("function's output actual", function_runs, by_function, 2, 3);
    Expect("task's output actual", task_runs, by_task, 2, 3);
    Expect("output actual of a call in an expression", expression_runs,
           in_expression, 2, 3);
    Expect("method's output actual", method_runs, by_method, 2, 3);
    Expect("system function's output actual", scan_runs, by_scan, 2, 5);
    Expect("system task's output actual", format_runs, by_format.atoi(), 2, 5);
    Expect("inout actual", inout_runs, by_inout, 2, 3);
    Expect("ref actual", ref_runs, by_ref, 2, 3);
    Expect("target of an assignment", assignment_runs, by_assignment, 1, 9);
    Expect("array an output lands in", element_runs, element[0], 2, 3);
    Expect("input actual in an action", action_runs, in_action, 2, 9);
    Expect("output actual in an action", out_action_runs, out_of_action, 2, 9);
    Expect("input actual in a deferred action", deferred_runs, in_deferred, 2, 9);
    Expect("input actual in an always_comb's action", comb_runs, in_comb, 1, 9);
    at = 1;
    #1;
    Expect("index an output lands at", element_runs, element[1], 3, 3);
    $display("All checks passed");
  end
endmodule
