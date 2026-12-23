// A stream assigned to a dynamically sized target makes it as large as the
// stream's bits need (LRM 11.4.14.4), and a bounded queue then keeps only what
// its bound admits (LRM 7.10.5). The bound is the queue's own, so it holds for
// a queue named alone, one that is a member of a structure the stream is
// unpacked into, and one filled by a cast of the stream to such a structure (LRM
// 6.24.3), and for whatever is pushed after.
module Top;
  typedef byte narrow_q [$:1];
  typedef struct {
    byte head;
    narrow_q held;
  } holder_t;

  function automatic void holds(string what, narrow_q value, byte first, byte second);
    if (value.size() !== 2 || value[0] !== first || value[1] !== second)
      $fatal(1, "%s held %p, expected %0d and %0d", what, value, first, second);
  endfunction

  narrow_q alone;
  narrow_q targeted;
  holder_t holder;
  holder_t cast_holder;
  byte bytes [] = '{1, 2, 3, 4};
  byte fits [] = '{5, 6, 7};

  initial begin
    alone = {>>{bytes}};
    alone.push_back(9);
    holds("a queue assigned a stream", alone, 1, 2);

    {>>{targeted}} = bytes;
    targeted.push_back(9);
    holds("a queue a stream unpacks into", targeted, 1, 2);

    {>>{holder}} = bytes;
    if (holder.head !== 1) $fatal(1, "the head was %0d", holder.head);
    holder.held.push_back(9);
    holds("a member a stream unpacks into", holder.held, 2, 3);

    cast_holder = holder_t'(fits);
    if (cast_holder.head !== 5) $fatal(1, "the cast's head was %0d", cast_holder.head);
    cast_holder.held.push_back(9);
    holds("a member of a cast stream", cast_holder.held, 6, 7);
    $display("All checks passed");
  end
endmodule
