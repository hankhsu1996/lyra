// A static property may be a queue, a dynamic array or an associative array
// (LRM 8.9), and an element of one is an operand like any other: a method, a
// static method, a constructor and a property's initializer each read it, and
// a handle kept in one is followed to a property of its object. A combinational
// procedure is sensitive to what a function it calls reads (LRM 9.2.2.2.1), and
// a level-sensitive wait to what its condition reads (LRM 9.4.3), so both move
// with the element the method reads. A class a generate block declares holds
// static properties of its own (LRM 27.4).
module Top;
  class Stock;
    static int queued[$] = '{1, 2, 3};
    static int sized[] = '{10, 20};
    static int keyed[string] = '{"a": 100};
    static Stock made[$];

    int serial = queued[1];
    int from_constructor;

    function new();
      from_constructor = sized[1];
      made.push_back(this);
    endfunction

    function int first();
      return queued[0];
    endfunction

    static function int second_sized();
      return sized[1];
    endfunction

    static function int under_a();
      return keyed["a"];
    endfunction

    static function int serial_of_first();
      return made[0].serial;
    endfunction
  endclass

  Stock stock;

  int first_at_start, sized_at_start, keyed_at_start, serial_at_start;
  int followed, followed_before, followed_after;
  int woken_at_first;

  always_comb followed = Stock::second_sized();

  initial begin
    stock = new;
    first_at_start = stock.first();
    sized_at_start = Stock::second_sized();
    keyed_at_start = Stock::under_a();
    serial_at_start = Stock::serial_of_first();
    #1 followed_before = followed;
    Stock::sized[1] = 21;
    #1 followed_after = followed;
    Stock::queued[0] = 7;
  end

  initial begin
    #1 wait (stock.first() == 7);
    woken_at_first = stock.first();
  end

  for (genvar i = 0; i < 2; i++) begin : blocks
    class Local;
      static int kept[$] = '{i + 5};

      static function int only();
        return kept[0];
      endfunction
    endclass

    int read;
    always_comb read = Local::only();
  end

  final begin
    if (first_at_start !== 1)
      $fatal(1, "first_at_start was %0d, expected 1", first_at_start);
    if (sized_at_start !== 20)
      $fatal(1, "sized_at_start was %0d, expected 20", sized_at_start);
    if (keyed_at_start !== 100)
      $fatal(1, "keyed_at_start was %0d, expected 100", keyed_at_start);
    if (serial_at_start !== 2)
      $fatal(1, "serial_at_start was %0d, expected 2", serial_at_start);
    if (stock.from_constructor !== 20)
      $fatal(1, "from_constructor was %0d, expected 20",
             stock.from_constructor);
    if (followed_before !== 20)
      $fatal(1, "followed_before was %0d, expected 20", followed_before);
    if (followed_after !== 21)
      $fatal(1, "followed_after was %0d, expected 21", followed_after);
    if (woken_at_first !== 7)
      $fatal(1, "woken_at_first was %0d, expected 7", woken_at_first);
    if (blocks[0].read !== 5)
      $fatal(1, "blocks[0].read was %0d, expected 5", blocks[0].read);
    if (blocks[1].read !== 6)
      $fatal(1, "blocks[1].read was %0d, expected 6", blocks[1].read);
    $display("All checks passed");
  end
endmodule
