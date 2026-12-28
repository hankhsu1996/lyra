// A step of a for-loop is an assignment, an increment or a subroutine call (LRM
// 12.7.1, A.6.8), and a call names a system task as well as a function (LRM
// A.8.2). The steps run in the order written after each pass, whether the pass
// reached its end or a continue left it, and not after the pass a break leaves
// (LRM 12.8). A step's arguments are what they hold as the step runs.
module Top;
  string trace;
  string last;
  string from_continue;
  string from_break;
  string nested;
  string from_function;
  int body_runs;
  int at_break;
  logic [7:0] memory[2];
  logic [7:0] copy[2];
  int failures;
  int i;

  function automatic string counted(int passes);
    string text = "";
    for (int k = 0; k < passes; $sformat(text, "%s%0d", text, k), k++) begin
      if (k == 1) continue;
      text = {text, "."};
    end
    return text;
  endfunction

  initial begin
    // The order of the steps shows in what the call formats.
    trace = "";
    last = "none";
    for (i = 0; i < 3; $sformat(trace, "%s<%0d>", trace, i), i++, $swrite(last, "%0d", i))
      trace = {trace, "b"};

    from_continue = "";
    body_runs = 0;
    for (int k = 0; k < 4; k++, $sformat(from_continue, "%s%0d", from_continue, k)) begin
      body_runs++;
      case (k)
        1: continue;
        2: begin : named
          automatic string held = "x";
          if (held == "x") continue;
        end
        default: ;
      endcase
      from_continue = {from_continue, "."};
    end

    from_break = "";
    for (at_break = 0; at_break < 9; at_break++, $sformat(from_break, "%s%0d", from_break, at_break))
      if (at_break == 2) break;

    // Each jump is of the innermost loop, whichever of the two has the task.
    nested = "";
    for (int a = 0; a < 2; a++, $sformat(nested, "%s|", nested)) begin
      for (int b = 0; b < 3; b++) begin
        if (b == 1) continue;
        nested = {nested, "p"};
      end
      for (int b = 0; b < 3; b++, $sformat(nested, "%s,", nested)) begin
        if (b == 0) continue;
        if (b == 2) break;
        nested = {nested, "q"};
      end
      if (a == 0) continue;
      nested = {nested, "r"};
    end

    from_function = counted(3);

    memory = '{8'ha5, 8'h3c};
    copy = '{8'h00, 8'h00};
    for (int k = 0; k < 1; k++, $writememh("steps.mem", memory), $readmemh("steps.mem", copy))
      memory[1] = 8'h77;

    // Both passes assert what fails, and the step after the first turns the
    // assertions off (LRM 20.11).
    failures = 0;
    for (int k = 0; k < 2; k++, $assertoff)
      assert (k < 0) else failures++;
    $asserton;
  end

  final begin
    if (trace != "b<0>b<1>b<2>") $fatal(1, "trace was %s, expected b<0>b<1>b<2>", trace);
    if (last != "3") $fatal(1, "last was %s, expected 3", last);
    if (body_runs !== 4) $fatal(1, "body_runs was %0d, expected 4", body_runs);
    if (from_continue != ".123.4")
      $fatal(1, "from_continue was %s, expected .123.4", from_continue);
    if (from_break != "12") $fatal(1, "from_break was %s, expected 12", from_break);
    if (at_break !== 2) $fatal(1, "at_break was %0d, expected 2", at_break);
    if (nested != "pp,q,|pp,q,r|")
      $fatal(1, "nested was %s, expected pp,q,|pp,q,r|", nested);
    if (from_function != ".01.2")
      $fatal(1, "from_function was %s, expected .01.2", from_function);
    if (copy[0] !== 8'ha5) $fatal(1, "copy[0] was %h, expected a5", copy[0]);
    if (copy[1] !== 8'h77) $fatal(1, "copy[1] was %h, expected 77", copy[1]);
    if (failures !== 1) $fatal(1, "failures was %0d, expected 1", failures);
    $display("All checks passed");
  end
endmodule
