// The implicit list of an always_comb holds what is read within the block or
// within any function it calls (LRM 9.2.2.2.1), always_latch follows the same
// rules (LRM 9.2.2.3), and an @* leaves out an identifier that appears only as
// the target of an assignment (LRM 9.4.2.2). A force overrides the variable or
// net it names, and a release and a deassign end an override of it (LRM
// 10.6.1, 10.6.2). None of them reads its target, so a change of the target
// does not run the block. That holds for every target a force may name: a net,
// bits of one, a concatenation, a net of another instance, a variable, and a
// variable a continuous assignment drives. The right-hand side of a force is
// read, so a change of it runs the block. The standard does not say whether a
// force is an assignment of a variable, which no process but an always_comb
// making one may assign (LRM 9.2.2.2), so each always_comb and always_latch
// here forces a net, and an @* forces the variables. Each block counts its
// runs, and `on` is 0 while the targets change, so nothing is overridden until
// the end.
module Leaf (input logic [3:0] source);
  wire [3:0] shown = source;
endmodule

module Top;
  logic on = 0;
  logic [3:0] source = 0;

  wire [3:0] whole = source;
  wire [3:0] bits = source;
  wire [3:0] left = source;
  wire [3:0] right = source;
  wire [3:0] in_function = source;
  wire [3:0] in_latch = source;
  wire [3:0] in_star = source;
  wire [3:0] let_go = source;
  wire [3:0] bits_let_go = source;
  Leaf leaf (.source(source));

  logic v = 0, v_released = 0, v_deassigned = 0, v_latch_released = 0;
  logic [3:0] driven;
  assign driven = source;

  logic from = 0, star_from = 0, v_from = 0;
  wire held = 0;

  int n_whole = 0, n_bits = 0, n_joined = 0, n_leaf = 0, n_in_function = 0;
  int n_in_latch = 0, n_in_star = 0, n_v = 0, n_driven = 0, n_let_go = 0;
  int n_bits_let_go = 0, n_released = 0, n_deassigned = 0;
  int n_latch_released = 0, n_from = 0, n_star_from = 0;

  function automatic void force_in_function();
    if (on) force in_function = 4'h5;
  endfunction

  always_comb begin n_whole++; if (on) force whole = 4'h5; end
  always_comb begin n_bits++; if (on) force bits[1] = 0; end
  always_comb begin n_joined++; if (on) force {left, right} = 8'h55; end
  always_comb begin n_leaf++; if (on) force leaf.shown = 4'h5; end
  always_comb begin n_in_function++; force_in_function(); end
  always_latch begin n_in_latch++; if (on) force in_latch = 4'h5; end
  always @* begin n_in_star++; if (on) force in_star = 4'h5; end
  always @* begin n_v++; if (on) force v = 0; end
  always @* begin n_driven++; if (on) force driven = 4'h5; end

  always_comb begin n_let_go++; if (on) release let_go; end
  always_comb begin n_bits_let_go++; if (on) release bits_let_go[2:1]; end
  always_comb begin n_released++; if (on) release v_released; end
  always_comb begin n_deassigned++; if (on) deassign v_deassigned; end
  always_latch begin n_latch_released++; if (on) release v_latch_released; end

  always_comb begin n_from++; if (on) force held = from; end
  always @* begin n_star_from++; if (on) force v_from = star_from; end

  int earlier [14];
  int later [14];
  int earlier_from, earlier_star_from;
  function automatic void count_into(output int runs [14]);
    runs = '{n_whole, n_bits, n_joined, n_leaf, n_in_function, n_in_latch,
             n_in_star, n_v, n_driven, n_let_go, n_bits_let_go, n_released,
             n_deassigned, n_latch_released};
  endfunction

  initial begin
    #1;
    count_into(earlier);
    source = 4'hf;
    v = 1;
    v_released = 1;
    v_deassigned = 1;
    v_latch_released = 1;
    #1;
    if (whole !== 4'hf || bits !== 4'hf || left !== 4'hf || right !== 4'hf
        || in_function !== 4'hf || in_latch !== 4'hf || in_star !== 4'hf
        || let_go !== 4'hf || bits_let_go !== 4'hf || leaf.shown !== 4'hf
        || driven !== 4'hf)
      $fatal(1, "a target did not follow its source");
    count_into(later);
    foreach (later[i])
      if (later[i] !== earlier[i])
        $fatal(1, "a change of the target ran block %0d %0d times", i,
               later[i] - earlier[i]);

    earlier_from = n_from;
    earlier_star_from = n_star_from;
    from = 1;
    star_from = 1;
    #1;
    if (n_from !== earlier_from + 1 || n_star_from !== earlier_star_from + 1)
      $fatal(1, "a change of the value to force ran the blocks %0d and %0d times",
             n_from - earlier_from, n_star_from - earlier_star_from);

    on = 1;
    #1;
    if (whole !== 4'h5 || bits !== 4'hd || left !== 4'h5 || right !== 4'h5
        || leaf.shown !== 4'h5 || in_function !== 4'h5 || in_latch !== 4'h5
        || in_star !== 4'h5 || v !== 0 || driven !== 4'h5)
      $fatal(1, "the forced targets held %h %h %h %h %h %h %h %h %h %h", whole,
             bits, left, right, leaf.shown, in_function, in_latch, in_star, v,
             driven);
    if (held !== 1 || v_from !== 1)
      $fatal(1, "the targets forced from a variable held %b and %b, expected 1 and 1",
             held, v_from);
    $display("All checks passed");
  end
endmodule
