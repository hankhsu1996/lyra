// A shallow copy makes no covergroup instance (LRM 8.12): the variable of a
// covergroup the class embeds (LRM 19.4) is null in the copy, while a handle
// to an instance of a covergroup declared outside the class is copied as any
// handle is and names the same instance.
module Top;
  covergroup outside_cg;
    option.per_instance = 1;
  endgroup

  class Sampled;
    int x;
    outside_cg outside;
    covergroup cg;
      coverpoint x;
    endgroup
    function new();
      cg = new;
      outside = new;
    endfunction
  endclass

  initial begin
    automatic Sampled a = new;
    automatic Sampled b;
    b = new a;
    if (a.cg == null) $fatal(1, "the copied object lost its embedded covergroup");
    if (b.cg != null) $fatal(1, "the copy holds an embedded covergroup");
    if (b.outside == null || b.outside != a.outside)
      $fatal(1, "a copied covergroup handle names another instance");
    a.cg.sample();
    $display("All checks passed");
  end
endmodule
