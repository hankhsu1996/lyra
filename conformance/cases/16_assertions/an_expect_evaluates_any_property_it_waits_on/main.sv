// The one evaluation an expect statement starts takes any property (LRM 16.17):
// one that has many more in flight inside it, one that carries a value from
// tick to tick (LRM 16.10) or calls a subroutine at a match (LRM 16.11), one of
// several clocks (LRM 16.13), one that recurs (LRM 16.12.17) and one an abort
// condition ends between two ticks (LRM 16.12.14). Each process waiting at one
// statement has an evaluation of its own, over the variables of its own
// activation. The evaluation goes on while the process waiting on it is
// suspended, which goes on once resumed (LRM 9.7). Which outcomes run a
// statement is settled as the expect is reached (LRM 20.11), and one still
// waiting as the run ends has neither passed nor failed.
module Top;
  logic clk = 0;
  logic other = 0;
  logic stop = 0;
  int n = 0;

  // Tick k is at 10k + 5 and samples n = k; the other clock ticks at 10k + 8
  // for each odd k.
  always #5 clk = ~clk;
  always @(posedge clk) n <= n + 1;
  always @(posedge clk) if (n % 2 == 1) begin
    #3 other = 1;
    #1 other = 0;
  end

  typedef enum {kPassed, kFailed, kNeither} answer_e;

  function automatic void check(string what, answer_e answer, time at,
                                answer_e want, time want_at);
    if (answer !== want || at !== want_at)
      $fatal(1, "%s: %s at %0t, expected %s at %0t", what, answer.name(), at,
             want.name(), want_at);
  endfunction

  int over = 0;

  task automatic many(int start);
    answer_e answer = kNeither;
    expect (@(posedge clk) always [0:99] (1 |=> ##1 n > start + 1))
      answer = kPassed; else answer = kFailed;
    check("many inside it", answer, $time, kPassed, 1015);
    over++;
  endtask

  // Two at once, each finding its own distance on from its own first tick.
  task automatic carried(int distance);
    int x;
    answer_e answer = kNeither;
    x = distance;
    expect (@(posedge clk) moved(x)) answer = kPassed; else answer = kFailed;
    check("a value carried", answer, $time, kPassed, 5 + 10 * distance);
    over++;
  endtask
  property moved(int distance);
    int from;
    (1, from = n) ##[1:80] n == from + distance;
  endproperty

  int called[2];
  function automatic void hit(int which, int value);
    called[which] += value;
  endfunction
  task automatic calls(int which);
    expect (@(posedge clk) (1, hit(which, n)) ##1 (1, hit(which, n + which)));
    // What a match calls runs in the Reactive region (LRM 16.11).
    #1;
    if (called[which] != 1 + which)
      $fatal(1, "called with a sum of %0d by %0d", called[which], which);
    over++;
  endtask

  task automatic clocks(int limit);
    answer_e answer = kNeither;
    expect (@(posedge clk) n < limit ##1 @(posedge other) n < limit ##1 n < limit)
      answer = kPassed; else answer = kFailed;
    check("two clocks", answer, $time, limit > 5 ? kPassed : kFailed, 38);
    over++;
  endtask

  // A clocking event reads a member of a tagged union as any expression does
  // (LRM 9.4.2, 11.9), and its ticks are those the member lets through.
  typedef union tagged {void Invalid; int Valid;} from_e;
  from_e from_tick = tagged Valid 3;
  task automatic clocked_by_a_member();
    answer_e answer = kNeither;
    expect (@(posedge clk iff n >= from_tick.Valid) 1 ##1 n == 4)
      answer = kPassed; else answer = kFailed;
    check("a member qualifies its clock", answer, $time, kPassed, 45);
    over++;
  endtask

  property below(int limit);
    n < limit and (1 |=> below(limit));
  endproperty
  task automatic recurs(int limit);
    answer_e answer = kNeither;
    expect (@(posedge clk) below(limit)) answer = kPassed;
      else answer = kFailed;
    check("one that recurs", answer, $time, kFailed, 5 + 10 * limit);
    over++;
  endtask

  // The condition holds from 32 to 33, so it is sampled at 33.
  initial begin
    #32 stop = 1;
    #1 stop = 0;
  end
  task automatic aborted(bit wanted);
    answer_e answer = kNeither;
    expect (@(posedge clk) reject_on (stop == wanted) ##50 1)
      answer = kPassed; else answer = kFailed;
    check("aborted between ticks", answer, $time, kFailed, 33);
    over++;
  endtask

  process waiting;
  initial begin
    automatic answer_e answer = kNeither;
    waiting = process::self();
    expect (@(posedge clk) 1 ##1 n == 1) answer = kPassed;
      else answer = kFailed;
    // Answered at 15, and suspended from 2 to 47.
    check("suspended", answer, $time, kPassed, 47);
    over++;
  end
  initial begin
    #2 waiting.suspend();
    #45 waiting.resume();
  end

  // The first is reached before its pass statements are off, the second after.
  int told = 0;
  int silent = 0;
  initial begin
    fork
      expect (@(posedge clk) 1 ##2 1) told++;
      #7 $assertpassoff;
    join
    if (told != 1) $fatal(1, "passing off once it waits: %0d ran", told);
    expect (@(posedge clk) 1 ##2 1) silent++;
    if (silent != 0) $fatal(1, "passing off: %0d ran", silent);
    $assertpasson;
    $assertvacuousoff;
    expect (@(posedge clk) n < 0 |-> 1) silent++;
    if (silent != 0) $fatal(1, "vacuous passing off: %0d ran", silent);
    expect (@(posedge clk) n > 0 |-> 1) told++;
    if (told != 2) $fatal(1, "passing on again: %0d ran", told);
    over++;
  end

  int unfinished = 0;
  initial begin
    expect (@(posedge clk) strong(##[1:$] n < 0)) unfinished++;
      else unfinished++;
    unfinished++;
  end

  initial many(0);
  initial carried(3);
  initial carried(70);
  initial calls(0);
  initial calls(1);
  initial clocks(9);
  initial clocks(3);
  initial clocked_by_a_member();
  initial recurs(4);
  initial recurs(90);
  initial aborted(1);

  initial #1100 $finish;
  final begin
    if (over != 13) $fatal(1, "%0d of 13 went on", over);
    if (unfinished != 0) $fatal(1, "answered as the run ended");
    $display("All checks passed");
  end
endmodule
