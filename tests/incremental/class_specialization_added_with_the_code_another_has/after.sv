// @remakes: $root Top
//
// A package's generic class is used with one class and one value, and then with
// another class and another value as well. What the two specializations keep
// and read differs -- a static property, the class an object is made of, the
// bound of a loop -- while their code comes out alike, so what tells them apart
// is data the design root states: it is made again, with the module naming the
// new specialization, and the code the two run stays as it was.

package p;
  class Small;
    int v = 1;
  endclass
  class Large;
    int v = 2;
  endclass
  class Registry #(type T = Small, int N = 1);
    static int made;
    static function int make();
      int sum = 0;
      for (int i = 0; i < N; i++) begin
        T one = new;
        if (one != null) sum += i;
        made++;
      end
      return sum + made;
    endfunction
  endclass
endpackage

module Holder;
  initial $display("%0d", p::Registry#(p::Small, 3)::make());
endmodule

module Top;
  Holder holder ();
  initial $display("%0d", p::Registry#(p::Large, 5)::make());
endmodule
