// A set in a constraint takes an unpacked array as the values it holds (LRM
// 11.4.13), so a random variable is chosen from a list the program built, or
// away from one. The list may be of any kind, hold nothing, repeat a value,
// hold values narrower or wider than the variable, or hold random variables of
// the same call; and it may stand beside ranges and single values, be negated,
// and lie under a condition.
module Top;
  class Kinds;
    int fixed[3];
    int dynamic[];
    int bounded[$:7];
    int by_name[string];
    int rows[2][];
    rand int from_fixed, from_dynamic, from_queue, from_keyed, from_rows;
    constraint each {
      from_fixed inside {fixed};
      from_dynamic inside {dynamic};
      from_queue inside {bounded};
      from_keyed inside {by_name};
      from_rows inside {rows};
    }
    function new();
      fixed = '{-5, 0, 1 << 30};
      dynamic = '{7, 7, 9, 7};
      bounded = '{-1, 2};
      by_name["a"] = 3;
      by_name["b"] = 4;
      rows[0] = '{10, 11};
      rows[1] = '{20};
    endfunction
    function bit holds();
      return (from_fixed == -5 || from_fixed == 0 || from_fixed == 1 << 30) &&
          (from_dynamic == 7 || from_dynamic == 9) &&
          (from_queue == -1 || from_queue == 2) &&
          (from_keyed == 3 || from_keyed == 4) &&
          (from_rows == 10 || from_rows == 11 || from_rows == 20);
    endfunction
  endclass

  // No value is in a list that holds nothing, and every value is out of it.
  class Nothing;
    int none[$];
    int some[$];
    rand bit [1:0] outside, either;
    rand bit member;
    constraint each {
      !(outside inside {none});
      either inside {none, 2};
      member == (outside inside {none});
    }
  endclass

  class Impossible;
    int none[$];
    rand int x;
    constraint from_nothing { x inside {none}; }
  endclass

  // A comparison in a set is made at the width of the wider operand, and is
  // signed where both are (LRM 11.4.13, 11.8.1).
  class Widths;
    byte narrow[$];
    int wide[$];
    byte unsigned plain[$];
    bit [99:0] widest[$];
    rand int signed_value;
    rand bit [3:0] nibble;
    rand int from_plain;
    rand bit [99:0] long_value;
    constraint each {
      signed_value inside {narrow};
      nibble inside {wide};
      from_plain inside {plain};
      long_value inside {widest};
    }
    function new();
      narrow = '{-3, -100};
      wide = '{17, 18, 6, 32};
      plain = '{8'hff, 8'h80};
      widest = '{100'h1 << 99, (100'h1 << 64) | 5};
    endfunction
    function bit holds();
      return (signed_value == -3 || signed_value == -100) && nibble == 6 &&
          (from_plain == 255 || from_plain == 128) &&
          (long_value == 100'h1 << 99 || long_value == ((100'h1 << 64) | 5));
    endfunction
  endclass

  // Beside other items, negated, compared, and under a condition the call
  // chooses and one it does not.
  class Mixed;
    int first[$], second[$], barred[$];
    bit held;
    rand bit [7:0] beside, both, guarded, unguarded, counted;
    rand bit choose, is_member;
    constraint each {
      beside inside {first, [100:102], second, 200};
      !(beside inside {barred, 101});
      both inside {first};
      both inside {second};
      choose -> guarded inside {first};
      !choose -> guarded inside {second};
      if (held) unguarded inside {first};
      is_member == (counted inside {first, second});
    }
    function new();
      first = '{1, 2, 3, 4};
      second = '{4, 5, 6};
      barred = '{2, 5, 200, 77};
    endfunction
    function bit holds();
      return beside inside {1, 3, 4, 6, 100, 102} && both == 4 &&
          (choose ? guarded inside {[1:4]} : guarded inside {[4:6]}) &&
          (!held || unguarded inside {[1:4]}) &&
          is_member == (counted inside {[1:6]});
    endfunction
  endclass

  // A list the call chooses some or all of, its size among it (LRM 18.4).
  class Chosen;
    rand bit [3:0] element[3];
    rand bit [3:0] grown[];
    rand bit [3:0] among, in_grown, out;
    int known[2];
    constraint each {
      foreach (element[i]) element[i] > 9;
      among inside {element, known};
      among != 3;
      grown.size() inside {[1:3]};
      in_grown inside {grown};
      !(out inside {element, grown, known});
    }
    function new();
      known = '{3, 4};
    endfunction
    function bit holds();
      bit found = among == 4;
      bit in_list = 0;
      foreach (element[i]) begin
        if (element[i] <= 9 || out == element[i]) return 0;
        found |= among == element[i];
      end
      foreach (grown[i]) begin
        if (out == grown[i]) return 0;
        in_list |= in_grown == grown[i];
      end
      return found && in_list && out != 3 && out != 4;
    endfunction
  endclass

  // Several hundred values, every other one of them barred by a second list.
  class Long;
    int allowed[$], barred[$];
    rand int x;
    constraint each {
      x inside {allowed};
      !(x inside {barred});
    }
    function new();
      for (int i = 0; i < 400; i++) begin
        allowed.push_back(i * 3);
        if (i % 2 == 0) barred.push_back(i * 3);
      end
    endfunction
  endclass

  initial begin
    Kinds kinds;
    Nothing nothing;
    Impossible impossible;
    Widths widths;
    Mixed mixed;
    Chosen chosen;
    Long long_list;
    int answered;
    int x;
    int names[$];
    kinds = new;
    nothing = new;
    impossible = new;
    widths = new;
    mixed = new;
    chosen = new;
    long_list = new;
    for (int n = 0; n < 40; n++) begin
      answered = kinds.randomize();
      if (answered !== 1 || !kinds.holds())
        $fatal(1, "a list of each kind answered %0d with %p", answered, kinds);

      answered = nothing.randomize();
      if (answered !== 1 || nothing.either !== 2 || nothing.member !== 0)
        $fatal(1, "an empty list answered %0d with %p", answered, nothing);
      if (impossible.randomize() !== 0)
        $fatal(1, "an empty list gave %0d", impossible.x);

      answered = widths.randomize();
      if (answered !== 1 || !widths.holds())
        $fatal(1, "a list of another width answered %0d with %p", answered, widths);

      mixed.held = n[0];
      answered = mixed.randomize();
      if (answered !== 1 || !mixed.holds())
        $fatal(1, "a mixed set answered %0d with %p", answered, mixed);

      answered = chosen.randomize();
      if (answered !== 1 || !chosen.holds())
        $fatal(1, "a random list answered %0d with %p", answered, chosen);

      answered = long_list.randomize();
      if (answered !== 1 || long_list.x % 6 !== 3 || long_list.x < 0 ||
          long_list.x >= 1200)
        $fatal(1, "a long list answered %0d with %0d", answered, long_list.x);

      // The list as it is at the call.
      names.push_back(n);
      if (n > 2) void'(names.pop_front());
      answered = std::randomize(x) with { x inside {names}; };
      if (answered !== 1 || x > n || x < 0 || x < n - 2)
        $fatal(1, "call %0d chose %0d from %p", n, x, names);
    end
    $display("All checks passed");
  end
endmodule
