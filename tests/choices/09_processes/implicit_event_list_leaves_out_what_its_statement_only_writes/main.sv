// LRM 9.4.2.2 builds an @* list by adding "all nets and variables that are read
// by the statement", and states that as every identifier that appears in it,
// including one in a subroutine call, except one that appears only as the
// target of an assignment. Its letter and its first sentence part on two
// texts. A variable handed to an output formal appears in a call and is never
// read: nothing is copied into the formal (LRM 13.3), and the variable only
// receives the formal's value as the call returns, which LRM 10.8 makes an
// assignment-like passing with the variable as its target. The target of a
// compound assignment and the operand of ++ appear only as a target, yet each
// is read: LRM 11.4.1 makes `x += 1` the same as `x = x + 1`, and LRM 11.4.2
// makes ++ behave as such an assignment. Lyra lists what the statement reads,
// so the actual of an output formal of a function, a task, a method or a
// system subroutine does not run it again when another process writes it,
// while a compound assignment's target, the operand of ++, an output actual
// the statement also reads, and an index naming where an output lands do.
// This case holds Lyra to that.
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

  int by_function, by_task, in_expression, by_method, by_scan, by_compound;
  int by_increment, also_read, element[4], at;
  string by_format;
  int answered, also_read_copy;
  int function_runs, task_runs, expression_runs, method_runs, scan_runs;
  int format_runs, compound_runs, increment_runs, also_read_runs, element_runs;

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
    if (go) compound_runs = compound_runs + 1;
    by_compound += 1;
  end
  always @* begin
    if (go) increment_runs = increment_runs + 1;
    by_increment++;
  end
  always @* begin
    if (go) also_read_runs = also_read_runs + 1;
    put(also_read);
    also_read_copy = also_read;
  end
  always @* begin
    if (go) element_runs = element_runs + 1;
    put(element[at]);
  end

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
    by_compound = 9;
    by_increment = 9;
    also_read = 9;
    element[0] = 9;
    #1;
    if (element_runs !== 1)
      $fatal(1, "a write of the array an output lands in ran the statement %0d times, expected 1",
             element_runs);
    at = 1;
    #1;
  end

  final begin
    if (function_runs !== 1)
      $fatal(1, "a function's output actual ran the statement %0d times, expected 1",
             function_runs);
    if (by_function !== 9) $fatal(1, "by_function was %0d, expected 9", by_function);
    if (task_runs !== 1)
      $fatal(1, "a task's output actual ran the statement %0d times, expected 1", task_runs);
    if (by_task !== 9) $fatal(1, "by_task was %0d, expected 9", by_task);
    if (expression_runs !== 1)
      $fatal(1, "an output actual of a call in an expression ran the statement %0d times, expected 1",
             expression_runs);
    if (method_runs !== 1)
      $fatal(1, "a method's output actual ran the statement %0d times, expected 1", method_runs);
    if (scan_runs !== 1)
      $fatal(1, "a system function's output ran the statement %0d times, expected 1", scan_runs);
    if (by_scan !== 9) $fatal(1, "by_scan was %0d, expected 9", by_scan);
    if (format_runs !== 1)
      $fatal(1, "a system task's output ran the statement %0d times, expected 1", format_runs);
    if (by_format != "9") $fatal(1, "by_format was %s, expected 9", by_format);
    if (compound_runs !== 2)
      $fatal(1, "a compound assignment's target ran the statement %0d times, expected 2",
             compound_runs);
    if (by_compound !== 10) $fatal(1, "by_compound was %0d, expected 10", by_compound);
    if (increment_runs !== 2)
      $fatal(1, "the operand of ++ ran the statement %0d times, expected 2", increment_runs);
    if (by_increment !== 10) $fatal(1, "by_increment was %0d, expected 10", by_increment);
    if (also_read_runs !== 2)
      $fatal(1, "an output actual the statement also reads ran it %0d times, expected 2",
             also_read_runs);
    if (also_read_copy !== 3)
      $fatal(1, "also_read_copy was %0d, expected 3", also_read_copy);
    if (element_runs !== 2)
      $fatal(1, "a write of the index an output lands at ran the statement %0d times, expected 2",
             element_runs);
    if (element[1] !== 3) $fatal(1, "element[1] was %0d, expected 3", element[1]);
    $display("All checks passed");
  end
endmodule
