// A conditional generate construct instantiates at most one of its alternatives
// (LRM 27.5), and only the instantiated block's declarations come into
// existence (LRM 27.3). So a specialization of a generic class (LRM 8.25) that
// only a class of another alternative names is no part of the design, and its
// static property is never initialized (LRM 8.9), whether it is specialized on
// a class of that alternative or on one the design does hold.
class Count;
  static int chosen, not_chosen;

  static function int add(bit is_chosen);
    if (is_chosen) chosen++;
    else not_chosen++;
    return 1;
  endfunction
endclass

class Registered #(type T = int, bit IsChosen = 0);
  static int added = Count::add(IsChosen);

  static function int get();
    return added * 3;
  endfunction
endclass

class Shared;
endclass

module Top;
  parameter int P = 2;

  int from_case = -1;
  int from_if = -1;

  case (P)
    1: begin : one
      class Own;
        static function int value();
          return Registered #(Own)::get() + Registered #(Shared)::get();
        endfunction
      endclass
    end
    2: begin : two
      class Own;
        static function int value();
          return Registered #(Own, 1)::get();
        endfunction
      endclass
      initial from_case = Own::value();
    end
  endcase

  if (P == 1) begin : taken_by_one
    class Own;
      static function int value();
        return Registered #(Own)::get() + Registered #(byte)::get();
      endfunction
    endclass
  end else begin : taken_otherwise
    class Own;
      static function int value();
        return Registered #(Own, 1)::get();
      endfunction
    endclass
    initial from_if = Own::value();
  end

  final begin
    if (from_case !== 3 || from_if !== 3)
      $fatal(1, "the chosen classes gave %0d and %0d, expected 3 and 3",
             from_case, from_if);
    if (Count::chosen !== 2)
      $fatal(1, "%0d chosen specializations were initialized, expected 2",
             Count::chosen);
    if (Count::not_chosen !== 0)
      $fatal(1, "%0d specializations no chosen block names were initialized",
             Count::not_chosen);
    $display("All checks passed");
  end
endmodule
