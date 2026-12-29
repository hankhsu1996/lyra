// A static property is one variable shared by every object of its class (LRM
// 8.9), and it is neither automatic nor an element of a dynamically sized
// array, so a nonblocking assignment may target it (LRM 10.4.2). The update
// lands later whether or not an object of the class exists. A static handle
// names an object whose own property may be written the same way. A class
// declared in a module is a type of its own in each instance of the module (LRM
// 6.22), so an update made in one instance is not seen in the other.
module Child #(parameter int Id = 0);
  typedef struct packed {
    logic [3:0] hi;
    logic [3:0] lo;
  } pair_t;

  class Local;
    static int held = 0;
    static int row[4];
    static pair_t pair;
    static logic [7:0] left, right;
    static string text;
    static event fired;
    static Local kept;
    int own;

    static function void from_static(int v);
      held <= v;
    endfunction

    function void from_object(int v);
      held <= v;
      own <= v + 1;
    endfunction
  endclass

  class Derived extends Local;
    static int more;
    static task delayed(int v);
      held <= #2 v;
      more <= #2 v + 1;
    endtask
  endclass

  class Box #(type T = int);
    static T value;
  endclass

  bit seen;
  bit finished;

  initial begin
    @(Local::fired);
    seen = 1;
  end

  initial begin
    automatic Local object = new;
    automatic int i = 2;

    Local::held <= Id + 3;
    Local::row[i] <= 7;
    Local::pair.lo <= 4'h9;
    {Local::left, Local::right} <= 16'h1234;
    Local::text <= "later";
    Box#(int)::value <= 11;
    Box#(Local)::value <= object;
    ->> Local::fired;
    i = 0;
    if (Local::held !== 0) $fatal(1, "the update landed at once");
    #1;
    if (Local::held !== Id + 3)
      $fatal(1, "a static was %0d, expected %0d", Local::held, Id + 3);
    if (Local::row[2] !== 7 || Local::row[0] !== 0)
      $fatal(1, "an element of a static was written as %p", Local::row);
    if (Local::pair.lo !== 4'h9)
      $fatal(1, "a member of a static was %h, expected 9", Local::pair.lo);
    if (Local::left !== 8'h12 || Local::right !== 8'h34)
      $fatal(1, "a concatenation of statics was %h %h, expected 12 34",
             Local::left, Local::right);
    if (Local::text != "later")
      $fatal(1, "a static string was '%s', expected 'later'", Local::text);
    if (Box#(int)::value !== 11)
      $fatal(1, "a specialization's static was %0d, expected 11",
             Box#(int)::value);
    if (Box#(Local)::value != object)
      $fatal(1, "a static handle does not refer to the object assigned");
    if (!seen) $fatal(1, "a static event triggered later woke nothing");

    Local::from_static(20);
    #1;
    if (Local::held !== 20)
      $fatal(1, "written in a static method it was %0d, expected 20",
             Local::held);

    object.from_object(30);
    #1;
    if (Local::held !== 30 || object.own !== 31)
      $fatal(1, "written in a method they were %0d %0d, expected 30 31",
             Local::held, object.own);

    Derived::delayed(40);
    #1;
    if (Local::held !== 30)
      $fatal(1, "a delayed update landed early, as %0d", Local::held);
    #2;
    if (Local::held !== 40 || Derived::more !== 41)
      $fatal(1, "written after a delay they were %0d %0d, expected 40 41",
             Local::held, Derived::more);

    fork
      begin
        #1 Local::held <= 50;
      end
    join_none
    #2;
    if (Local::held !== 50)
      $fatal(1, "written in a forked process it was %0d, expected 50",
             Local::held);

    Local::kept = object;
    object = null;
    Local::kept.own <= 60;
    #1;
    if (Local::kept.own !== 60)
      $fatal(1, "written through a static handle it was %0d, expected 60",
             Local::kept.own);
    finished = 1;
  end
endmodule

module Top;
  Child #(.Id(1)) one ();
  Child #(.Id(2)) two ();

  initial begin
    #100;
    if (!one.finished || !two.finished)
      $fatal(1, "an instance did not reach the end of its checks");
    $display("All checks passed");
  end
endmodule
