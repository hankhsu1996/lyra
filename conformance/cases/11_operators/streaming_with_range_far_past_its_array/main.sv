// A `with` range streams as many elements as it names however far past its
// array they lie: the range "behaves the same as an array slice", and each item
// past the array has the value of a nonexistent entry. A bound too large for
// any array to reach is still a known number, unlike one holding x or z, which
// makes the range name no element (LRM 7.4.5, 7.10.1, 11.4.14.4).
module Top;
  logic [7:0] rising[1:4] = '{8'h11, 8'h22, 8'h33, 8'h44};
  logic [7:0] falling[4:1] = '{8'h44, 8'h33, 8'h22, 8'h11};
  logic [7:0] dynamic[];
  logic [7:0] queue[$];

  logic [63:0] far = 64'h1_0000_0002;
  logic [127:0] farther = 128'h1 << 100;
  logic [199:0] farthest = 200'h1 << 180;
  logic signed [63:0] below = -64'sh1_0000_0002;
  logic signed [199:0] far_below = -(200'sh1 << 180);
  logic [63:0] unknown = 64'h1_0000_000x;
  logic [199:0] unknown_wide = 200'hz;

  // The bytes a stream of no element leaves in the target are zeros.
  logic [23:0] streamed;

  initial begin
    dynamic = '{8'h11, 8'h22};
    queue = '{8'h11, 8'h22};

    streamed = {>>{rising with [far]}};
    if (streamed !== 24'hxx0000) $fatal(1, "far: %h", streamed);
    streamed = {>>{rising with [farther]}};
    if (streamed !== 24'hxx0000) $fatal(1, "farther: %h", streamed);
    streamed = {>>{rising with [farthest]}};
    if (streamed !== 24'hxx0000) $fatal(1, "farthest: %h", streamed);
    streamed = {>>{rising with [below]}};
    if (streamed !== 24'hxx0000) $fatal(1, "below: %h", streamed);
    streamed = {>>{rising with [far_below]}};
    if (streamed !== 24'hxx0000) $fatal(1, "far_below: %h", streamed);
    streamed = {>>{falling with [far]}};
    if (streamed !== 24'hxx0000) $fatal(1, "falling: %h", streamed);
    streamed = {>>{dynamic with [far]}};
    if (streamed !== 24'hxx0000) $fatal(1, "dynamic: %h", streamed);
    streamed = {>>{queue with [far]}};
    if (streamed !== 24'hxx0000) $fatal(1, "queue: %h", streamed);

    streamed = {>>{rising with [far +: 2]}};
    if (streamed !== 24'hxxxx00) $fatal(1, "far +: 2: %h", streamed);
    streamed = {>>{rising with [farthest -: 2]}};
    if (streamed !== 24'hxxxx00) $fatal(1, "farthest -: 2: %h", streamed);
    streamed = {>>{falling with [farther +: 2]}};
    if (streamed !== 24'hxxxx00) $fatal(1, "falling +: 2: %h", streamed);

    // Two bounds past every array still say how far apart they are.
    streamed = {>>{rising with [far : far + 1]}};
    if (streamed !== 24'hxxxx00) $fatal(1, "far : far + 1: %h", streamed);
    streamed = {>>{rising with [farthest : farthest + 1]}};
    if (streamed !== 24'hxxxx00) $fatal(1, "farthest : + 1: %h", streamed);
    streamed = {>>{rising with [far_below : far_below + 1]}};
    if (streamed !== 24'hxxxx00) $fatal(1, "far_below : + 1: %h", streamed);
    streamed = {>>{falling with [farther + 1 : farther]}};
    if (streamed !== 24'hxxxx00) $fatal(1, "falling + 1 : %h", streamed);
    streamed = {>>{rising with [farther + 1 : farther]}};
    if (streamed !== 24'h000000) $fatal(1, "reversed: %h", streamed);
    streamed = {>>{rising with [3 : 5]}};
    if (streamed !== 24'h3344xx) $fatal(1, "3 : 5: %h", streamed);

    // An unknown bound names no element, however many bits it has.
    streamed = {>>{rising with [unknown]}};
    if (streamed !== 24'h000000) $fatal(1, "unknown: %h", streamed);
    streamed = {>>{rising with [unknown_wide]}};
    if (streamed !== 24'h000000) $fatal(1, "unknown_wide: %h", streamed);
    streamed = {>>{rising with [1 : unknown]}};
    if (streamed !== 24'h000000) $fatal(1, "1 : unknown: %h", streamed);
    $display("All checks passed");
  end
endmodule
