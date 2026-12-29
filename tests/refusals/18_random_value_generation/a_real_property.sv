module Top;
  class Holder;
    rand int whole;
    rand real part;
  endclass

  Holder holder = new;
  initial begin
    holder.part.rand_mode(0);
    void'(holder.randomize());
    holder.part.rand_mode(1);
    void'(holder.randomize());  // refused: randomizing a real value is not yet supported
  end
endmodule
