// A generic class is not a type, and only a specialization of it is one (LRM
// 8.25). So where nothing specializes a generic class, what its own classes
// name by its parameter is no type either, and the design holds neither. A
// generic class that is specialized has its classes, each naming what the
// parameter was given.
class Held #(type T = int);
  static int made;

  static function int width();
    made++;
    return $bits(T);
  endfunction
endclass

class NeverSpecialized #(type T);
  class Inner;
    static function int width();
      return Held #(T)::width();
    endfunction
  endclass
endclass

class Specialized #(type T);
  class Inner;
    static function int width();
      return Held #(T)::width();
    endfunction
  endclass
endclass

module Top;
  int width = -1;

  initial begin
    width = Specialized #(byte)::Inner::width();
    if (width !== 8) $fatal(1, "the width was %0d, expected 8", width);
    if (Held #(byte)::made !== 1)
      $fatal(1, "it was asked %0d times, expected 1", Held #(byte)::made);
    $display("All checks passed");
  end
endmodule
