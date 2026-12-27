// A sampled value of a property of an object, read in a method of its class,
// is what the property held in the Preponed region of the time slot (LRM
// 16.5.1). A property is no static variable, so its default sampled value, the
// answer at time 0, is its type's default, whatever its declaration assigns.
// An object made during a time slot did not exist in its Preponed region, and
// what it holds then is taken to be what it held before its constructor wrote
// anything: its type's default again. A property its class inherits is read the
// same way, and so are an element of an array property and a member reached
// through a virtual interface the object holds. Each class of a lineage answers
// for what its own methods read, a class of a package and one extending it
// elsewhere alike, and a class a module declares answers as any other. Each
// read is made after the same time slot has written what it reads, so a read
// seeing that write is wrong.
interface Bus;
  int x = 5;
endinterface

package lineage;
  class Reading;
    int r = 1;

    function int sampled_r();
      return $sampled(r);
    endfunction
  endclass
endpackage

class Extending extends lineage::Reading;
  int e = 2;

  function int sampled_e();
    return $sampled(e);
  endfunction
endclass

class Base;
  int q = 3;
endclass

class Counter extends Base;
  int p = 7;
  logic [3:0] l = 4'd2;
  virtual Bus vif;
  int table_of[1000];

  function int sampled_table(int i);
    return $sampled(table_of[i]);
  endfunction

  function int sampled_p();
    return $sampled(p);
  endfunction

  function int sampled_q();
    return $sampled(q);
  endfunction

  function logic [3:0] sampled_l();
    return $sampled(l);
  endfunction

  function int sampled_vif_x();
    return $sampled(vif.x);
  endfunction
endclass

module Top;
  class Local;
    int m = 4;

    function int sampled_m();
      return $sampled(m);
    endfunction
  endclass

  Bus bus();
  Counter first = new;
  Counter later;
  Extending extending = new;
  Local local_object = new;
  int wrong = 0;

  task automatic expect_value(int got, int expected, string what);
    if (got !== expected) begin
      $display("time %0t: %s is %0d, expected %0d", $time, what, got, expected);
      wrong = wrong + 1;
    end
  endtask

  initial begin
    first.vif = bus;
    first.p = 8;
    first.table_of[999] = 30;
    expect_value(first.sampled_p(), 0, "time 0, own property");
    expect_value(first.sampled_table(999), 0, "time 0, element of an array");
    expect_value(first.sampled_q(), 0, "time 0, inherited property");
    if (first.sampled_l() !== 4'bxxxx) wrong = wrong + 1;

    #1;
    first.p = 9;
    first.q = 4;
    first.l = 4'd6;
    bus.x = 10;
    first.table_of[999] = 31;
    expect_value(first.sampled_table(999), 30, "time 1, element of an array");
    expect_value(first.sampled_table(0), 0, "time 1, element left alone");
    expect_value(first.sampled_p(), 8, "time 1, own property");
    expect_value(first.sampled_q(), 3, "time 1, inherited property");
    if (first.sampled_l() !== 4'd2) wrong = wrong + 1;
    expect_value(first.sampled_vif_x(), 5, "time 1, member through a property");
    extending.r = 21;
    extending.e = 22;
    local_object.m = 24;
    expect_value(extending.sampled_r(), 1, "time 1, read by the class extended");
    expect_value(extending.sampled_e(), 2, "time 1, read by the class extending");
    expect_value(local_object.sampled_m(), 4, "time 1, class a module declares");

    #1;
    later = new;
    later.p = 11;
    expect_value(later.sampled_p(), 0, "time 2, object made this slot");

    #1;
    expect_value(later.sampled_p(), 11, "time 3, object made a slot earlier");
    expect_value(first.sampled_vif_x(), 10, "time 3, member through a property");
  end

  final begin
    if (wrong != 0) $fatal(1, "%0d sampled reads of class properties were wrong", wrong);
    $display("All checks passed");
  end
endmodule
