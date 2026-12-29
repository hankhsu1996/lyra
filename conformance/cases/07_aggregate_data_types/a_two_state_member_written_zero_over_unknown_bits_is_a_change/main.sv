// A 2-state member of a packed structure with a 4-state member reads as 0 while
// the structure holds x there, and a write of it makes the bits written known
// (LRM 7.2.1). So a write of the 0 the member already reads as changes the
// structure, which is an event for a wait reading it (LRM 4.3, 9.4.2), and a
// second write of the same is none. What the structure holds is the same
// whether or not anything waits on it.
module Writes #(bit Watched = 0)();
  typedef struct packed {
    bit [3:0] two;
    logic [3:0] four;
  } pair_t;

  typedef struct packed {
    pair_t inner;
    logic [7:0] rest;
  } nested_t;

  typedef struct packed {
    logic [99:0] four;
    bit [99:0] two;
  } wide_t;

  pair_t member, one_bit, by_position, by_reference, nonblocking;
  pair_t elements[2];
  pair_t queue[$];
  nested_t nested;
  wide_t wide;
  int woken[9];

  if (Watched) begin : waits
    always @(member) woken[0]++;
    always @(one_bit) woken[1]++;
    always @(by_position) woken[2]++;
    always @(by_reference) woken[3]++;
    always @(nonblocking) woken[4]++;
    always @(elements[1]) woken[5]++;
    always @(queue[0]) woken[6]++;
    always @(nested) woken[7]++;
    always @(wide) woken[8]++;
  end

  task automatic clear_member(ref pair_t held);
    held.two = 4'b0000;
  endtask

  task automatic write_zeros(int at);
    member.two = 4'b0000;
    one_bit.two[1] = 1'b0;
    by_position.two[at] = 1'b0;
    clear_member(by_reference);
    nonblocking.two <= 4'b0000;
    elements[1].two = 4'b0000;
    queue[0].two = 4'b0000;
    nested.inner.two = 4'b0000;
    wide.two = 100'd0;
    #1;
  endtask

  task automatic expect_woken(string when_written, int times);
    foreach (woken[i]) begin
      if (woken[i] !== (Watched ? times : 0))
        $fatal(1, "%m: %s, write %0d woke its wait %0d times", when_written, i,
               woken[i]);
      woken[i] = 0;
    end
  endtask

  task automatic expect_held();
    if (member !== 8'b0000_xxxx) $fatal(1, "%m: a member, %b", member);
    if (one_bit !== 8'bxx0x_xxxx) $fatal(1, "%m: a bit, %b", one_bit);
    if (by_position !== 8'b0xxx_xxxx)
      $fatal(1, "%m: a bit a variable names, %b", by_position);
    if (by_reference !== 8'b0000_xxxx)
      $fatal(1, "%m: through a reference, %b", by_reference);
    if (nonblocking !== 8'b0000_xxxx)
      $fatal(1, "%m: by a nonblocking assignment, %b", nonblocking);
    if (elements[1] !== 8'b0000_xxxx)
      $fatal(1, "%m: in an element, %b", elements[1]);
    if (queue[0] !== 8'b0000_xxxx)
      $fatal(1, "%m: in an element of a queue, %b", queue[0]);
    if (nested !== 16'b0000_xxxx_xxxxxxxx)
      $fatal(1, "%m: in a member, %b", nested);
    if (wide !== {{100{1'bx}}, 100'd0}) $fatal(1, "%m: a wide one, %b", wide);
  endtask

  initial begin
    member = 'x;
    one_bit = 'x;
    by_position = 'x;
    by_reference = 'x;
    nonblocking = 'x;
    elements[1] = 'x;
    queue.push_back('x);
    nested = 'x;
    wide = 'x;
    #1;
    foreach (woken[i]) woken[i] = 0;

    write_zeros(3);
    expect_held();
    expect_woken("over unknown bits", 1);
    write_zeros(3);
    expect_held();
    expect_woken("over the same bits", 0);
  end
endmodule

module Top;
  Writes #(.Watched(0)) unwatched();
  Writes #(.Watched(1)) watched();
  // Past the last check of either instance.
  initial #100 $display("All checks passed");
endmodule
