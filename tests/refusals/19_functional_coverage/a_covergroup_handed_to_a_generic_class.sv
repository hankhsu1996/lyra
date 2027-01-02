package P;
  class Box #(
      type T = int
  );
    T held;
    function void make();
      held = new;  // refused: reaching, from here, the instance that holds a type another instance declares is not yet supported
    endfunction
  endclass
endpackage

module Top;
  int v;
  covergroup Seen;
    coverpoint v;
  endgroup
  P::Box #(Seen) box = new;
  initial box.make();
endmodule
