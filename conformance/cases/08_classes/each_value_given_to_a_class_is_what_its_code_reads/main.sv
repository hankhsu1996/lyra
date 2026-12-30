// A value parameter of a class is a constant of each specialization, holding
// the value that one was given (LRM 6.20, 8.25), whatever its type: an integer,
// a vector wider than any integer, a string, a real, a shortreal, an enumerated
// value or a packed structure. Every body of the class reads it as such: a
// method, a constructor, the initializer of a property, static or not, a
// constraint (LRM 18.5), a class declared inside (LRM 8.23), a default argument
// (LRM 13.5.3), a localparam computed from it, whether of the class or of a
// method, the bound of a loop, a delay, and a branch of a fork (LRM 9.3.2).
package lib;
  typedef enum logic [2:0] {IDLE, RUN = 3, DONE} state_e;
  typedef struct packed {logic [3:0] hi; bit [3:0] lo;} pair_t;

  class Values #(int N = 1, string S = "?", real R = 0.0, shortreal Q = 0.0,
                 logic [99:0] W = 0, state_e E = IDLE, pair_t P = '0);
    localparam int Twice = 2 * N;
    localparam string Long = {S, "-", S};

    int one_more = N + 1;
    static int kept = N * 10;
    string built;
    rand bit [7:0] chosen;
    constraint near {chosen inside {[N : N + 2]};}

    function new();
      built = {S, "!"};
    endfunction

    class Inner;
      function int get();
        return N * 1000 + Twice;
      endfunction
    endclass

    function int given(int x = N);
      return x;
    endfunction

    static function int sum();
      sum = 0;
      for (int i = 0; i < N; i++) sum += i;
    endfunction

    static function int squared();
      localparam int Square = N * N;
      return Square;
    endfunction

    static function string text();
      return $sformatf("%0d %s %.2f %.2f %h %s %h %0d %s %0d", N, S, R, Q, W,
                       E.name(), P, Twice, Long, S.len());
    endfunction

    static function string parts();
      return $sformatf("%b %b %h %0d", N[1:0], W[4], P.hi, $bits(W));
    endfunction

    static function string branch();
      case (N)
        3: return "three";
        5: return "five";
        default: return "neither";
      endcase
    endfunction

    static function int nested();
      Inner inner = new;
      return inner.get();
    endfunction

    static task wait_twice(output string by);
      #(N);
      fork
        begin
          #(N) by = S;
        end
      join
    endtask
  endclass
endpackage

module Top;
  import lib::*;

  typedef Values #(3, "a", 1.5, 2.5, 100'hx1, RUN, 8'h2f) First;
  typedef Values #(5, "bcd", -0.25, 0.5, 100'hfedcba9876543210fedcba987, DONE,
                   8'hx1) Second;

  function automatic void expect_text(string what, string got, string wanted);
    if (got != wanted) $fatal(1, "%s was '%s', expected '%s'", what, got, wanted);
  endfunction

  function automatic void expect_int(string what, int got, int wanted);
    if (got !== wanted) $fatal(1, "%s was %0d, expected %0d", what, got, wanted);
  endfunction

  initial begin
    automatic First first = new;
    automatic Second second = new;
    automatic string by;

    expect_text("the first's values", First::text(),
                "3 a 1.50 2.50 xxxxxxxxxxxxxxxxxxxxxxxx1 RUN 2f 6 a-a 1");
    expect_text("the second's values", Second::text(),
        "5 bcd -0.25 0.50 fedcba9876543210fedcba987 DONE x1 10 bcd-bcd 3");
    expect_text("parts of the first's", First::parts(), "11 x 2 100");
    expect_text("parts of the second's", Second::parts(), "01 0 x 100");
    expect_text("the first's branch", First::branch(), "three");
    expect_text("the second's branch", Second::branch(), "five");
    expect_text("what the first built", first.built, "a!");
    expect_text("what the second built", second.built, "bcd!");

    expect_int("the first's property", first.one_more, 4);
    expect_int("the second's property", second.one_more, 6);
    expect_int("the first's static property", First::kept, 30);
    expect_int("the second's static property", Second::kept, 50);
    expect_int("the first's default", first.given(), 3);
    expect_int("the second's default", second.given(), 5);
    expect_int("an argument given", second.given(9), 9);
    expect_int("the first's sum", First::sum(), 3);
    expect_int("the second's sum", Second::sum(), 10);
    expect_int("the first's square", First::squared(), 9);
    expect_int("the second's square", Second::squared(), 25);
    expect_int("the first's inner class", First::nested(), 3006);
    expect_int("the second's inner class", Second::nested(), 5010);

    repeat (20) begin
      if (!first.randomize() || !second.randomize())
        $fatal(1, "each constraint can be met");
      if (!(first.chosen inside {[3 : 5]}) || !(second.chosen inside {[5 : 7]}))
        $fatal(1, "chose %0d and %0d, expected 3 to 5 and 5 to 7",
               first.chosen, second.chosen);
    end

    First::wait_twice(by);
    if ($time !== 6 || by != "a")
      $fatal(1, "ended at %0t by '%s', expected 6 by 'a'", $time, by);
    Second::wait_twice(by);
    if ($time !== 16 || by != "bcd")
      $fatal(1, "ended at %0t by '%s', expected 16 by 'bcd'", $time, by);
    $display("All checks passed");
  end
endmodule
