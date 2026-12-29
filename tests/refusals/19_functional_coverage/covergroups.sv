module Other;
  task run;
  endtask
endmodule

module Top;
  bit clk;
  bit [3:0] v;
  bit [1:0] a, b;
  real r;
  Other other ();

  task own;
  endtask

  covergroup at_own_task @@(begin own);
    coverpoint v;
  endgroup

  covergroup at_another_scope @@(begin other.run);  // refused: a covergroup sampled where a block of another scope or class begins or ends is not yet supported
    coverpoint v;
  endgroup

  covergroup reads_its_option @(posedge clk);
    option.at_least = 2;
    coverpoint v {
      bins least = {option.at_least};  // refused: an instance's 'option' named in the covergroup's own expressions is not yet supported
    }
  endgroup

  covergroup crosses_a_real;
    point_r: coverpoint r {
      type_option.real_interval = 0.5;
      bins ranges[] = {[0.0 : 2.0]};
    }
    point_b: coverpoint b;
    selected: cross point_r, point_b {
      bins some = binsof (point_b) intersect {1};
    }
    filtered: cross point_r, point_b {
      bins some = filtered with (point_b > 1);  // refused: a cross's 'with' filter over a coverpoint of real values is not yet supported
    }
  endgroup

  covergroup calls_its_function;
    point_a: coverpoint a;
    point_b: coverpoint b;
    paired: cross point_a, point_b {
      function CrossQueueType chosen();
        chosen.push_back('{1, 2});
      endfunction
      bins listed = '{'{1, 2}};
      bins some = chosen();  // refused: reaching 'chosen' from here is not yet supported
    }
  endgroup

  at_own_task first = new;
  at_another_scope second = new;
  reads_its_option third = new;
  crosses_a_real fourth = new;
  calls_its_function fifth = new;
endmodule
