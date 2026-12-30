// A process waits on a variable whose lifetime is a call or a block in every
// form the standard gives a wait: a level (LRM 9.4.3), a change, an edge or a
// change under a condition of it, a list it stands in, an implicit list (LRM
// 9.4.2), a control inside an assignment (LRM 9.4.5) and a sequence of events
// (LRM 15.5.4). What wakes the wait is a write by any process that reaches the
// variable: a branch of the fork the waiting process stands in, a branch it
// left running, or a task the variable is lent to, on its own or through
// another (LRM 9.3.2, 13.5.2).
class Holder;
  int v;
endclass

module Top;
  typedef struct {
    int a;
    int b;
  } pair_t;

  // When each wait was passed, and what the variable was then.
  time woke_at[string];
  int saw[string];

  task automatic a_level();
    int v;
    fork
      begin
        wait (v == 2);
        woke_at["level"] = $time;
        saw["level"] = v;
      end
      begin
        #1 v = 1;
        #1 v = 2;
      end
    join
  endtask

  task automatic a_member();
    pair_t p;
    fork
      begin
        @(p.b);
        woke_at["member"] = $time;
        saw["member"] = p.b;
      end
      begin
        #1 p.a = 1;
        #1 p.b = 7;
      end
    join
  endtask

  task automatic a_property();
    Holder h = new;
    fork
      begin
        @(h.v);
        woke_at["property"] = $time;
        saw["property"] = h.v;
      end
      #3 h.v = 8;
    join
  endtask

  task automatic an_edge_under_a_condition();
    logic clk = 0;
    logic ready = 0;
    fork
      begin
        @(posedge clk iff ready);
        woke_at["edge"] = $time;
        saw["edge"] = ready;
      end
      begin
        #1 clk = 1;
        #1 clk = 0;
        ready = 1;
        #1 clk = 1;
      end
    join
  endtask

  task automatic a_list();
    int first;
    int second;
    fork
      begin
        @(first or second);
        woke_at["list"] = $time;
        saw["list"] = second;
      end
      #2 second = 4;
    join
  endtask

  task automatic an_implicit_list();
    int v;
    int copy = -1;
    fork
      begin
        @* copy = v;
        woke_at["implicit"] = $time;
        saw["implicit"] = copy;
      end
      #4 v = 6;
    join
  endtask

  // The right-hand side is evaluated before the wait and assigned after it.
  task automatic inside_an_assignment();
    int v;
    int source = 5;
    int taken = -1;
    fork
      begin
        taken = repeat (2) @(v) source;
        woke_at["assignment"] = $time;
        saw["assignment"] = taken;
      end
      begin
        #1 v = 1;
        source = 9;
        #1 v = 2;
      end
    join
  endtask

  task automatic events_in_order();
    event first;
    event second;
    fork
      begin
        wait_order (first, second) saw["order"] = 1;
        else saw["order"] = 0;
        woke_at["order"] = $time;
      end
      begin
        #1 ->first;
        #1 ->second;
      end
    join
  endtask

  task automatic text_and_items();
    string s;
    int q[$];
    real r;
    logic [99:0] wide = '0;
    fork
      begin
        wait (s == "go");
        woke_at["string"] = $time;
        saw["string"] = s.len();
      end
      begin
        wait (q.size() == 2);
        woke_at["queue"] = $time;
        saw["queue"] = q[1];
      end
      begin
        @(r);
        woke_at["real"] = $time;
        saw["real"] = int'(r);
      end
      begin
        @(wide[70]);
        woke_at["wide"] = $time;
        saw["wide"] = wide[70];
      end
      begin
        #1 s = "g";
        #1 s = {s, "o"};
        #1 q.push_back(3);
        #1 q.push_back(4);
        #1 r = 2.0;
        #1 wide[3] = 1;
        #1 wide[70] = 1;
      end
    join
  endtask

  // The branch written to is left running, and the wait is the parent's.
  task automatic a_branch_left_running();
    int v;
    fork
      #5 v = 3;
    join_none
    wait (v == 3);
    woke_at["left_running"] = $time;
    saw["left_running"] = v;
  endtask

  task automatic watch(ref int r, input string name);
    @(r);
    woke_at[name] = $time;
    saw[name] = r;
  endtask

  task automatic watch_through_another(ref int r, input string name);
    watch(r, name);
  endtask

  task automatic lent();
    int v;
    pair_t p;
    int items[2];
    fork
      watch(v, "lent");
      watch_through_another(v, "lent_on");
      watch(p.b, "lent_member");
      watch(items[1], "lent_element");
      begin
        #6 v = 11;
        #1 p.a = 1;
        #1 p.b = 12;
        #1 items[0] = 1;
        #1 items[1] = 13;
      end
    join
  endtask

  initial begin
    fork
      a_level();
      a_member();
      a_property();
      an_edge_under_a_condition();
      a_list();
      an_implicit_list();
      inside_an_assignment();
      events_in_order();
      text_and_items();
      a_branch_left_running();
      lent();
    join
  end

  function automatic void check(string name, time at, int value);
    if (!woke_at.exists(name)) $fatal(1, "%s never woke", name);
    if (woke_at[name] !== at)
      $fatal(1, "%s woke at %0t, expected %0t", name, woke_at[name], at);
    if (saw[name] !== value)
      $fatal(1, "%s saw %0d, expected %0d", name, saw[name], value);
  endfunction

  final begin
    check("level", 2, 2);
    check("member", 2, 7);
    check("property", 3, 8);
    check("edge", 3, 1);
    check("list", 2, 4);
    check("implicit", 4, 6);
    check("assignment", 2, 5);
    check("order", 2, 1);
    check("string", 2, 2);
    check("queue", 4, 4);
    check("real", 5, 2);
    check("wide", 7, 1);
    check("left_running", 5, 3);
    check("lent", 6, 11);
    check("lent_on", 6, 11);
    check("lent_member", 8, 12);
    check("lent_element", 10, 13);
    $display("All checks passed");
  end
endmodule
