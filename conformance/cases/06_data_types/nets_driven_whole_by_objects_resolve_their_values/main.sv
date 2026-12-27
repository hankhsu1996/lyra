// A continuous assignment of the whole of a variable or a net to a net of the
// same type is a driver like any other (LRM 10.3): beside other drivers of the
// net, each bit resolves by the strength and value every driver gives it (LRM
// 6.6.1, 28.12), the strength written on the assignment included (LRM 10.3.4).
// A port connection is such an assignment (LRM 23.3.3), so two instances whose
// output variables are connected to one net drive it as two assignments would,
// and an array of instances whose port matches the connection's width gives
// each element the whole of it (LRM 23.3.3.5). A trireg keeps the value it last
// resolved to while every driver is at high impedance (LRM 6.6.4). A static
// variable's initializer runs before any process starts (LRM 6.8), so what the
// net first resolves to is each object's initial value. A change of any driver
// is a change of the net only where what the net resolves to moves. The object
// may itself be a net, one its own driver alone decides or one resolving
// several, the net it drives among them: each assignment gives the value its
// object holds at each change of it, so two nets driving each other settle on
// what both of them then resolve to, and two driven by nothing but each other
// carry no value between them and stay at high impedance (LRM 6.6.1).
module Leaf (
    input [3:0] in
);
endmodule

module Drive (
    output logic [3:0] o
);
endmodule

module Top;
  logic [3:0] u = 4'b0011, v = 4'b0101;

  wire [3:0] two_objects;
  assign two_objects = u;
  assign two_objects = v;
  int two_objects_changes;
  always @(two_objects) two_objects_changes++;

  wire [3:0] beside_weaker;
  assign beside_weaker = u;
  buf (weak0, weak1) weaker[3:0] (beside_weaker, 4'b1111);

  wire [3:0] beside_stronger;
  assign beside_stronger = u;
  buf (supply0, supply1) stronger_one (beside_stronger[2], 1'b1);
  buf (supply0, supply1) stronger_zero (beside_stronger[0], 1'b0);

  logic weak_given = 1'b1, strong_given = 1'b0;
  wire weak_object;
  assign (weak0, weak1) weak_object = weak_given;
  assign weak_object = strong_given;

  wire [3:0] bus;
  Drive first (.o(bus));
  Drive second (.o(bus));

  trireg [3:0] kept;
  assign kept = u;

  Leaf leaves[1:0] (.in(u));

  wire [3:0] shown;
  assign shown = u;
  wire [3:0] beside_shown;
  assign beside_shown = shown;
  buf (weak0, weak1) weaker_than_shown[3:0] (beside_shown, 4'b0000);

  wire [3:0] ring_a, ring_b;
  assign ring_a = u;
  assign ring_a = ring_b;
  assign ring_b = ring_a;

  wire [3:0] alone_a, alone_b;
  assign alone_a = alone_b;
  assign alone_b = alone_a;

  logic [3:0] beside_shown_first, beside_shown_moved, beside_shown_floating;
  logic [7:0] ring_first, ring_moved, ring_floating;
  logic [7:0] alone_first, alone_forced, alone_released;
  logic weak_first, weak_moved;
  logic [3:0] two_first, weaker_first, stronger_first, bus_first;
  logic [3:0] kept_first, leaf0_first, leaf1_first;
  logic [3:0] two_agreed, weaker_moved, stronger_moved;
  logic [3:0] kept_moved, leaf0_moved, leaf1_moved;
  logic [3:0] two_unmoved, kept_partly_floating;
  logic [3:0] two_other_moved, two_one_floating, kept_floating, bus_one_left;
  int changes_first, changes_agreed, changes_unmoved, changes_other_moved;

  initial begin
    first.o = 4'b01zz;
    second.o = 4'bzz10;
    #1;
    two_first = two_objects;
    weaker_first = beside_weaker;
    stronger_first = beside_stronger;
    weak_first = weak_object;
    bus_first = bus;
    kept_first = kept;
    leaf0_first = leaves[0].in;
    leaf1_first = leaves[1].in;
    changes_first = two_objects_changes;
    beside_shown_first = beside_shown;
    ring_first = {ring_a, ring_b};
    alone_first = {alone_a, alone_b};
    force alone_a = 4'b1010;
    #1;
    alone_forced = {alone_a, alone_b};
    release alone_a;
    #1;
    alone_released = {alone_a, alone_b};

    // Both objects now agree, and the stronger of the other two lets go.
    u = 4'b0101;
    strong_given = 1'bz;
    #1;
    two_agreed = two_objects;
    changes_agreed = two_objects_changes;
    weaker_moved = beside_weaker;
    stronger_moved = beside_stronger;
    weak_moved = weak_object;
    kept_moved = kept;
    leaf0_moved = leaves[0].in;
    leaf1_moved = leaves[1].in;
    beside_shown_moved = beside_shown;
    ring_moved = {ring_a, ring_b};

    // A bit going to high impedance leaves it to the other object, which holds
    // the same value there, so the net does not move.
    u = 4'b0z01;
    #1;
    two_unmoved = two_objects;
    changes_unmoved = two_objects_changes;
    kept_partly_floating = kept;

    // Only the second object moves.
    v = 4'b1101;
    #1;
    two_other_moved = two_objects;
    changes_other_moved = two_objects_changes;

    u = 4'bzzzz;
    second.o = 4'bzzzz;
    #1;
    two_one_floating = two_objects;
    kept_floating = kept;
    bus_one_left = bus;
    beside_shown_floating = beside_shown;
    ring_floating = {ring_a, ring_b};
  end

  final begin
    if (two_first !== 4'b0xx1)
      $fatal(1, "two_first was %b, expected 0xx1", two_first);
    if (weaker_first !== 4'b0011)
      $fatal(1, "weaker_first was %b, expected 0011", weaker_first);
    if (stronger_first !== 4'b0110)
      $fatal(1, "stronger_first was %b, expected 0110", stronger_first);
    if (weak_first !== 1'b0)
      $fatal(1, "weak_first was %b, expected 0", weak_first);
    if (bus_first !== 4'b0110)
      $fatal(1, "bus_first was %b, expected 0110", bus_first);
    if (kept_first !== 4'b0011)
      $fatal(1, "kept_first was %b, expected 0011", kept_first);
    if (leaf0_first !== 4'b0011 || leaf1_first !== 4'b0011)
      $fatal(1, "the leaves were %b %b, expected 0011", leaf0_first,
             leaf1_first);

    if (two_agreed !== 4'b0101)
      $fatal(1, "two_agreed was %b, expected 0101", two_agreed);
    if (changes_agreed !== changes_first + 1)
      $fatal(1, "two_objects_changes moved from %0d to %0d, expected one more",
             changes_first, changes_agreed);
    if (weaker_moved !== 4'b0101)
      $fatal(1, "weaker_moved was %b, expected 0101", weaker_moved);
    if (stronger_moved !== 4'b0100)
      $fatal(1, "stronger_moved was %b, expected 0100", stronger_moved);
    if (weak_moved !== 1'b1)
      $fatal(1, "weak_moved was %b, expected 1", weak_moved);
    if (kept_moved !== 4'b0101)
      $fatal(1, "kept_moved was %b, expected 0101", kept_moved);
    if (leaf0_moved !== 4'b0101 || leaf1_moved !== 4'b0101)
      $fatal(1, "the leaves were %b %b, expected 0101", leaf0_moved,
             leaf1_moved);

    if (two_unmoved !== 4'b0101)
      $fatal(1, "two_unmoved was %b, expected 0101", two_unmoved);
    if (changes_unmoved !== changes_agreed)
      $fatal(1, "two_objects_changes moved from %0d to %0d, expected none",
             changes_agreed, changes_unmoved);
    if (kept_partly_floating !== 4'b0101)
      $fatal(1, "kept_partly_floating was %b, expected 0101",
             kept_partly_floating);

    if (two_other_moved !== 4'bx101)
      $fatal(1, "two_other_moved was %b, expected x101", two_other_moved);
    if (changes_other_moved !== changes_unmoved + 1)
      $fatal(1, "two_objects_changes moved from %0d to %0d, expected one more",
             changes_unmoved, changes_other_moved);

    if (two_one_floating !== 4'b1101)
      $fatal(1, "two_one_floating was %b, expected 1101", two_one_floating);
    if (kept_floating !== 4'b0101)
      $fatal(1, "kept_floating was %b, expected 0101", kept_floating);
    if (bus_one_left !== 4'b01zz)
      $fatal(1, "bus_one_left was %b, expected 01zz", bus_one_left);

    if (beside_shown_first !== 4'b0011)
      $fatal(1, "beside_shown_first was %b, expected 0011", beside_shown_first);
    if (beside_shown_moved !== 4'b0101)
      $fatal(1, "beside_shown_moved was %b, expected 0101", beside_shown_moved);
    if (beside_shown_floating !== 4'b0000)
      $fatal(1, "beside_shown_floating was %b, expected 0000",
             beside_shown_floating);

    // Each net drives the other what it holds, so once the variable moves the
    // positions where the two disagree are held unknown by the net itself.
    if (ring_first !== 8'b0011_0011)
      $fatal(1, "ring_first was %b, expected 00110011", ring_first);
    if (ring_moved !== 8'b0xx1_0xx1)
      $fatal(1, "ring_moved was %b, expected 0xx10xx1", ring_moved);
    if (ring_floating !== 8'b0xx1_0xx1)
      $fatal(1, "ring_floating was %b, expected 0xx10xx1", ring_floating);
    if (alone_first !== 8'bzzzz_zzzz)
      $fatal(1, "alone_first was %b, expected zzzzzzzz", alone_first);
    // A force of one of them is what drives the other. Released, it takes at
    // once what its driver gives, which is the other's value, still the forced
    // one, so the pair keeps it (LRM 10.6.2).
    if (alone_forced !== 8'b1010_1010)
      $fatal(1, "alone_forced was %b, expected 10101010", alone_forced);
    if (alone_released !== 8'b1010_1010)
      $fatal(1, "alone_released was %b, expected 10101010", alone_released);
    $display("All checks passed");
  end
endmodule
