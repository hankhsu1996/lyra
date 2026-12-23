// A formal passed by reference names its actual for as long as the call runs
// (LRM 13.5.2), and so does a covergroup's `ref` argument for as long as the
// covergroup lasts (LRM 19.3). Where the actual is one of several variables the
// same object drives, the formal reads that variable at every moment, however
// many changes of the driving object, forces and releases come while it is
// held, of the variable itself, of what drives it, or of the others (LRM
// 10.3.2, 10.6.2).
//
// Five variables are driven from `a`: `first`, `middle` and `last` directly and
// `under_first` and `under_middle` through one of them. Some are bound before
// anything happens and some only while forced. At each step a task holding
// each formal reads it, and is compared with the variable read by name and with
// what the rules above give it.
module Top;
  logic [7:0] a = 8'd1;
  logic [7:0] first, under_first, middle, under_middle, last;
  assign first = a;
  assign under_first = first;
  assign middle = a;
  assign under_middle = middle;
  assign last = a;

  logic [7:0] to[5] = '{default: 0};
  bit held[5] = '{default: 0};
  logic [7:0] at[5];
  // What drives each, `a` where it is none of the five.
  int driver[5] = '{-1, 0, -1, 2, -1};

  function automatic logic [7:0] expected(int name);
    if (held[name]) return at[name];
    return driver[name] < 0 ? a : expected(driver[name]);
  endfunction

  function automatic logic [7:0] by_name(int name);
    case (name)
      0: return first;
      1: return under_first;
      2: return middle;
      3: return under_middle;
      default: return last;
    endcase
  endfunction

  task automatic act(int name, bit holds, logic [7:0] value);
    held[name] = holds;
    at[name] = value;
    if (holds) to[name] = value;
    case (name)
      0: if (holds) force first = to[0]; else release first;
      1: if (holds) force under_first = to[1]; else release under_first;
      2: if (holds) force middle = to[2]; else release middle;
      3: if (holds) force under_middle = to[3]; else release under_middle;
      4: if (holds) force last = to[4]; else release last;
    endcase
  endtask

  event read_now;
  int bound = 0;
  int reads = 0;
  task automatic hold(int name, const ref logic [7:0] r);
    bound++;
    forever begin
      @(read_now);
      reads++;
      if (r !== by_name(name))
        $fatal(1, "a formal bound to name %0d read %h where the name shows %h", name, r,
               by_name(name));
    end
  endtask

  covergroup watch (ref logic [7:0] r);
    cp: coverpoint r {
      bins driven = {8'hE0}; bins forced = {8'hE1}; bins driven_again = {8'hE2};
    }
  endgroup
  watch over_middle;

  logic [15:0] picked = 16'h5A17;
  function automatic int pick(int below);
    repeat (5)
      picked = {picked[14:0], picked[15] ^ picked[13] ^ picked[12] ^ picked[10]};
    return int'(picked) % below;
  endfunction

  task automatic steps(int count);
    repeat (count) begin
      automatic int choice = pick(8);
      automatic int name = pick(5);
      if (choice < 4) a = a + 8'd1 + 8'(pick(200));
      else act(name, choice > 5, 8'(pick(256)));
      #1;
      for (int n = 0; n < 5; n++)
        if (by_name(n) !== expected(n))
          $fatal(1, "name %0d shows %h, expected %h", n, by_name(n), expected(n));
      ->read_now;
      #1;
    end
  endtask

  initial begin
    #1;
    fork hold(2, middle); join_none
    #1 steps(100);
    for (int n = 0; n < 5; n++) if (held[n]) act(n, 1'b0, 8'h00);
    #1 act(0, 1'b1, 8'h30);
    act(3, 1'b1, 8'h31);
    #1;
    fork
      hold(0, first);
      hold(1, under_first);
      hold(3, under_middle);
    join_none
    #1 steps(200);
    if (bound !== 4 || reads !== 100 + 4 * 200)
      $fatal(1, "%0d formals were bound and read %0d times, expected 4 and 900", bound, reads);

    for (int n = 0; n < 5; n++) if (held[n]) act(n, 1'b0, 8'h00);
    #1 over_middle = new(middle);
    repeat (3) #1 a = a + 8'd1;
    #1 a = 8'hE0;
    #1 over_middle.sample();
    act(2, 1'b1, 8'hE1);
    #1 over_middle.sample();
    act(2, 1'b0, 8'h00);
    repeat (3) #1 a = 8'd7 - a;
    #1 a = 8'hE2;
    #1 over_middle.sample();
    if (over_middle.get_inst_coverage() != 100.0)
      $fatal(1, "a covergroup over middle covered %0.1f%%, expected 100%%",
             over_middle.get_inst_coverage());
    $display("All checks passed");
  end
endmodule
