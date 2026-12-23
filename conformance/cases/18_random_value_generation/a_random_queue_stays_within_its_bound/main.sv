// @reports: warning count=1
//
// `randomize` chooses a random queue's size (LRM 18.4), and a bounded queue holds
// no element past its bound (LRM 7.10.5), so a size past the bound is no answer:
// a call whose constraints allow only such a size has none and returns 0,
// leaving the queue as it was (LRM 18.6.3), one whose constraints also allow a
// size within the bound answers one of those, and one that asks for exactly the
// bound is answered. A size past the bound of an element of an array of queues
// is no answer either, and an unbounded queue takes any size. No call writes an
// element past a bound, so none reports discarding one, and the only report is
// of the push that ends the case, on a queue already full.
module Top;
  class Packet;
    rand bit [3:0] bounded [$:2];
    rand bit [3:0] free [$];
    rand bit [3:0] rows [2][$:1];
    constraint sizes {
      free.size() <= 6;
    }
  endclass

  Packet packet;
  int answered;

  initial begin
    packet = new;
    packet.bounded = '{7};
    answered = packet.randomize() with {bounded.size() == 4;};
    if (answered !== 0) $fatal(1, "a size past the bound was answered %0d", answered);
    if (packet.bounded.size() !== 1 || packet.bounded[0] !== 7)
      $fatal(1, "a call without an answer left %p", packet.bounded);

    answered = packet.randomize() with {bounded.size() == 3;};
    if (answered !== 1) $fatal(1, "the size the bound admits was answered %0d", answered);
    if (packet.bounded.size() !== 3)
      $fatal(1, "the size the bound admits became %0d", packet.bounded.size());

    repeat (32) begin
      answered = packet.randomize() with {bounded.size() inside {[2:9]};};
      if (answered !== 1) $fatal(1, "a range across the bound was answered %0d", answered);
      if (!(packet.bounded.size() inside {2, 3}))
        $fatal(1, "a range across the bound chose %0d", packet.bounded.size());
    end

    answered = packet.randomize() with {rows[1].size() == 3;};
    if (answered !== 0) $fatal(1, "a row past its bound was answered %0d", answered);
    answered = packet.randomize() with {rows[1].size() == 2; free.size() == 6;};
    if (answered !== 1 || packet.rows[1].size() !== 2 || packet.free.size() !== 6)
      $fatal(1, "answered %0d with sizes %0d and %0d", answered, packet.rows[1].size(),
             packet.free.size());

    packet.bounded = '{1, 2, 3};
    packet.bounded.push_back(4);
    if (packet.bounded.size() !== 3)
      $fatal(1, "a randomized queue grew to %0d", packet.bounded.size());
    $display("All checks passed");
  end
endmodule
