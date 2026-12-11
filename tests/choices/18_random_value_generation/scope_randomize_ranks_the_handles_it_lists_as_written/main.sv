// The constraints of an object a random handle reaches rank by where the
// container -- a class or a structure -- declares the handle, a handle
// declared later winning (LRM 18.5.13.1). The scope randomize function has no
// container (LRM 18.12), so the standard gives the objects its listed handles
// bring no order, and Lyra ranks them in the order the call writes them, the
// one written later winning. A handle named through an object is ranked the
// same way, whatever order that object's class declares its handles in.
module Top;
  class Leaf;
    int id;
    static rand int picked;
    constraint prefer { soft picked == id; }
    function new(int i);
      id = i;
    endfunction
  endclass

  class Holder;
    Leaf first;
    Leaf second;
    function new();
      first = new(1);
      second = new(2);
    endfunction
  endclass

  Leaf one;
  Leaf two;
  Holder holder;

  initial begin
    one = new(1);
    two = new(2);
    holder = new;

    if (std::randomize(one, two) !== 1 || Leaf::picked !== 2)
      $fatal(1, "listing one then two picked %0d", Leaf::picked);
    if (std::randomize(two, one) !== 1 || Leaf::picked !== 1)
      $fatal(1, "listing two then one picked %0d", Leaf::picked);
    if (std::randomize(holder.first, holder.second) !== 1 || Leaf::picked !== 2)
      $fatal(1, "listing first then second picked %0d", Leaf::picked);
    if (std::randomize(holder.second, holder.first) !== 1 || Leaf::picked !== 1)
      $fatal(1, "listing second then first picked %0d", Leaf::picked);

    $display("All checks passed");
  end
endmodule
