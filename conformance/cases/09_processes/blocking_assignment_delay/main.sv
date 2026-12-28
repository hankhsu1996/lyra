// A blocking assignment carrying an intra-assignment delay reads its right-hand
// side where the statement is reached, then suspends the procedure until the
// delay elapses and only then makes the assignment (LRM 9.4.5, Table 9-3). That
// order is what makes the data swap of LRM 9.4.5 work: both right-hand sides
// are read before either delay elapses. A stream target takes the value the same
// way, from a value or from another stream, under a delay or an event control
// alike.
module Top;
  int source = 1;
  int target = 9;
  int completed_at = 9;
  int swapped_a = 9;
  int swapped_b = 9;

  initial begin
    target       = #10 source;
    completed_at = $time;
  end

  // Rewriting the operand during the delay reaches neither assignment.
  initial #5 source = 99;

  initial begin
    swapped_a = 3;
    swapped_b = 4;
    fork
      swapped_a = #5 swapped_b;
      swapped_b = #5 swapped_a;
    join
  end

  // A stream target is written once the control has passed, and what it
  // requires, its `with` range included, is evaluated then (LRM 10.4.1), while
  // its right-hand side was read where the statement was reached.
  int streamed_a = 0;
  int streamed_b = 0;
  int ranged[4] = '{1, 2, 3, 4};
  int range_at = 0;
  event go;

  initial {>> {streamed_a, streamed_b}} = @(go) {source, 32'd6};
  initial #7 -> go;

  initial {>> {ranged with [range_at]}} = #2 32'd9;
  initial #1 range_at = 2;

  // So is the index of any other target.
  int indexed[4] = '{1, 2, 3, 4};
  int index = 0;
  initial indexed[index] = #2 9;
  initial #1 index = 3;

  // The right-hand side may itself be a stream (LRM 11.4.14.3), whose bits are
  // gathered where the statement is reached, as many as its operands hold then.
  logic [7:0] byte_in = 8'ha5;
  logic [7:0] bytes_in[$] = '{8'h12, 8'h3x, 8'hz6};
  logic [15:0] swapped_bytes = 0;
  logic [3:0] high_nibble = 0;
  logic [7:0] low_byte = 0;
  logic [7:0] bytes_out[$];
  logic [23:0] nested_out = 0;
  int bytes_landed_at = 9;

  initial {>> {swapped_bytes}} = #3 {<< 8{byte_in, 8'h3c}};
  initial {>> {high_nibble, low_byte}} = @(go) {>> {byte_in, 4'h3}};
  logic tick = 0;
  initial repeat (6) #2 tick = ~tick;
  initial begin
    {>> {bytes_out}} = repeat (2) @(posedge tick) {<< 8{bytes_in}};
    bytes_landed_at = $time;
  end
  // A target needing fewer bits than were held takes them from the left.
  logic [7:0] first_byte = 0;
  initial {>> {first_byte}} = #3 {>> {bytes_in}};
  initial {<< 4{nested_out}} = #3 {>> {byte_in, {<< 4{16'h1234}}}};

  initial #1 begin
    byte_in = 8'hff;
    bytes_in.push_back(8'hee);
    bytes_in[0] = 8'hff;
  end

  final begin
    if (swapped_bytes !== 16'h3ca5)
      $fatal(1, "the held stream wrote %h, expected 3ca5", swapped_bytes);
    if (high_nibble !== 4'ha || low_byte !== 8'h53)
      $fatal(1, "a stream held for an event wrote %h and %h, expected a and 53", high_nibble, low_byte);
    if (bytes_out.size() !== 3 || bytes_out[0] !== 8'hz6 || bytes_out[1] !== 8'h3x ||
        bytes_out[2] !== 8'h12)
      $fatal(1, "the held stream of a queue wrote %p, expected '{z6, 3x, 12}", bytes_out);
    if (bytes_landed_at !== 6)
      $fatal(1, "the stream of a queue landed at %0d, expected 6", bytes_landed_at);
    if (first_byte !== 8'h12)
      $fatal(1, "the left end of the held stream wrote %h, expected 12", first_byte);
    // The held stream is a54321, whose nibbles the target takes in reverse.
    if (nested_out !== 24'h12345a)
      $fatal(1, "a held stream of a stream wrote %h, expected 12345a", nested_out);
    if (streamed_a !== 1 || streamed_b !== 6)
      $fatal(1, "the stream target took %0d and %0d, expected 1 and 6",
             streamed_a, streamed_b);
    if (ranged[0] !== 1 || ranged[1] !== 2 || ranged[2] !== 9 || ranged[3] !== 4)
      $fatal(1, "the range landed in %p, expected '{1, 2, 9, 4}", ranged);
    if (indexed[0] !== 1 || indexed[1] !== 2 || indexed[2] !== 3 || indexed[3] !== 9)
      $fatal(1, "the element landed in %p, expected '{1, 2, 3, 9}", indexed);
    if (target !== 1)
      $fatal(1, "the assignment stored %0d, expected the operand read at time zero", target);
    if (completed_at !== 10)
      $fatal(1, "the assignment completed at time %0d, expected 10", completed_at);
    if (swapped_a !== 4 || swapped_b !== 3)
      $fatal(1, "the swap left a=%0d b=%0d, expected a=4 b=3", swapped_a, swapped_b);
    $display("All checks passed");
  end
endmodule
