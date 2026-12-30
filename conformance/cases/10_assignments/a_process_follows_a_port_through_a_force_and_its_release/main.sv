// A force of a port gives the port a value of its own, and the release gives it
// back what it is connected to (LRM 10.6.2, 23.3.3). A process reading the port
// follows it throughout, whether the force or the release comes while a change
// of the port matters to the process or while it does not.
module Leaf (
    input logic from,
    input logic en,
    output logic to
);
  always @* to = from & en;
endmodule

module Top;
  logic source = 1'b0, en = 1'b0;
  logic middle, back;
  logic [3:0] bits = 4'd0;
  logic by_middle, by_source, by_bit;

  assign middle = source;
  Leaf from_middle (.from(middle), .en, .to(by_middle));
  Leaf from_source (.from(source), .en, .to(by_source));
  Leaf from_bit (.from(bits[1]), .en, .to(by_bit));
  assign back = by_middle;

  task automatic Move(int times);
    repeat (times) begin
      #1 source = !source;
      bits = ~bits;
    end
  endtask

  task automatic Check(string at, logic middle_is, source_is, bit_is);
    #1;
    if (by_middle !== (middle_is & en) || back !== (middle_is & en) ||
        by_source !== (source_is & en) || by_bit !== (bit_is & en))
      $fatal(1, "%s: middle %b, back %b, source %b, bit %b, at en %b", at,
             by_middle, back, by_source, by_bit, en);
  endtask

  initial begin
    repeat (3) begin
      en = 1'b0;
      Move(20);
      en = 1'b1;
      Check("connected", source, source, bits[1]);
      en = 1'b0;
      Move(20);
      force from_middle.from = 1'b1;
      force from_source.from = 1'b0;
      force from_bit.from = 1'b1;
      Move(3);
      en = 1'b1;
      Check("forced", 1'b1, 1'b0, 1'b1);
      force from_middle.from = 1'b0;
      force from_source.from = 1'b1;
      force from_bit.from = 1'b0;
      Check("forced again", 1'b0, 1'b1, 1'b0);
      force from_bit.from = 1'b1;
      en = 1'b0;
      Move(21);
      force from_middle.from = 1'b0;
      force from_source.from = 1'b1;
      en = 1'b1;
      Check("forced to another", 1'b0, 1'b1, 1'b1);
      en = 1'b0;
      Move(20);
      release from_middle.from;
      release from_source.from;
      release from_bit.from;
      en = 1'b1;
      Check("released", source, source, bits[1]);
      repeat (4) begin
        Move(1);
        Check("moved once released", source, source, bits[1]);
      end

      en = 1'b0;
      Move(20);
      force from_middle.to = 1'b1;
      #1;
      if (back !== 1'b1) $fatal(1, "back was %b under a force", back);
      release from_middle.to;
      Move(1);
      en = 1'b1;
      #1 en = 1'b0;
      Check("released and given again", source, source, bits[1]);
    end
    $display("All checks passed");
  end
endmodule
