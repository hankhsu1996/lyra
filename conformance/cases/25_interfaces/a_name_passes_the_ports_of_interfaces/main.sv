// An interface may take an interface port as a module does (LRM 25.3), and a
// name reaches through every port on its way (LRM 23.6, 25.10): each component
// stands for the instance its port is connected to, however many ports the
// name passes. So whatever a module does with the interface connected to it,
// it does with one two or three ports away -- reads and writes a variable,
// waits for a change, calls a function, enables a task, reads and drives a
// clocking block, names a generate block and a name a view defines, indexes an
// array of instances, and connects that interface to a port of its own
// instances. What the inner port is connected to belongs to each outer
// instance: two modules reaching through the same port name of two outer
// instances reach interfaces that differ in their parameters, and an interface
// taking a port it never names itself hands it on all the same.
interface Leaf #(
    parameter int W = 8
) (
    input bit clk
);
  logic [W-1:0] data = '1;
  int v = 3;
  function automatic int plus(int x);
    return v + x;
  endfunction
  task bump();
    v++;
  endtask
  clocking cb @(posedge clk);
    inout v;
  endclocking
  modport view(input .p(v));
  if (1) begin : g
    int w = 9;
  end
endinterface

interface Mid (Leaf leaf);
  int own = 1;
endinterface

interface Outer (Mid mid);
endinterface

interface Row (Leaf cells[2]);
endinterface

interface Viewed (Leaf.view leaf);
endinterface

module ViewSink (Leaf.view leaf);
  int seen;
  always_comb seen = leaf.p;
endmodule

module OfViewed (Viewed viewed);
  int seen;
  always_comb seen = viewed.leaf.p;
endmodule

module Sink (Leaf leaf);
  int seen = 0;
  int width = 0;
  initial begin
    #2 seen = leaf.v;
    width = $bits(leaf.data);
  end
endmodule

module Child (Outer outer);
  int read_first;
  int called;
  int after_bump;
  int in_block;
  int from_own;
  int clocked;
  int by_view;
  int changes = 0;
  int width;
  Sink sink (outer.mid.leaf);
  ViewSink view_sink (outer.mid.leaf.view);

  always @(outer.mid.leaf.v) changes++;

  initial begin
    #1 width = $bits(outer.mid.leaf.data);
    read_first = outer.mid.leaf.v;
    outer.mid.leaf.v = 8;
    called = outer.mid.leaf.plus(2);
    outer.mid.leaf.bump();
    after_bump = outer.mid.leaf.v;
    in_block = outer.mid.leaf.g.w;
    from_own = outer.mid.own;
    @(outer.mid.leaf.cb) clocked = outer.mid.leaf.cb.v;
    outer.mid.leaf.cb.v <= 30;
    @(outer.mid.leaf.view.p) by_view = outer.mid.leaf.view.p;
  end
endmodule

module OfRow (Row row);
  int sum;
  Sink first (row.cells[0]);
  Sink both[2] (row.cells);
  initial begin
    row.cells[1].v = 20;
    sum = row.cells[0].v + row.cells[1].v;
  end
endmodule

module Top;
  bit clk = 0;
  Leaf #(8) narrow (clk);
  Leaf #(16) wide (clk);
  Mid mid_narrow (narrow);
  Mid mid_wide (wide);
  Outer outer_narrow (mid_narrow);
  Outer outer_wide (mid_wide);
  Child on_narrow (outer_narrow);
  Child on_wide (outer_wide);

  Leaf cells[2] (clk);
  Row row (cells);
  OfRow of_row (row);

  Viewed viewed (narrow);
  OfViewed of_viewed (viewed);

  initial #5 clk = 1;

  final begin
    if (on_narrow.width !== 8) $fatal(1, "narrow width %0d", on_narrow.width);
    if (on_wide.width !== 16) $fatal(1, "wide width %0d", on_wide.width);
    if (on_narrow.sink.width !== 8) $fatal(1, "narrow sink %0d", on_narrow.sink.width);
    if (on_wide.sink.width !== 16) $fatal(1, "wide sink %0d", on_wide.sink.width);
    if (on_narrow.read_first !== 3) $fatal(1, "read_first %0d", on_narrow.read_first);
    if (on_narrow.called !== 10) $fatal(1, "called %0d", on_narrow.called);
    if (on_narrow.after_bump !== 9) $fatal(1, "after_bump %0d", on_narrow.after_bump);
    if (narrow.v !== 30) $fatal(1, "narrow.v %0d", narrow.v);
    if (on_narrow.by_view !== 30) $fatal(1, "by_view %0d", on_narrow.by_view);
    if (on_narrow.in_block !== 9) $fatal(1, "in_block %0d", on_narrow.in_block);
    if (on_narrow.from_own !== 1) $fatal(1, "from_own %0d", on_narrow.from_own);
    if (on_narrow.clocked !== 9) $fatal(1, "clocked %0d", on_narrow.clocked);
    if (on_narrow.changes < 1) $fatal(1, "changes %0d", on_narrow.changes);
    if (on_narrow.sink.seen !== 9) $fatal(1, "sink.seen %0d", on_narrow.sink.seen);
    if (on_narrow.view_sink.seen !== 30)
      $fatal(1, "view_sink.seen %0d", on_narrow.view_sink.seen);
    if (of_viewed.seen !== 30) $fatal(1, "of_viewed.seen %0d", of_viewed.seen);
    if (of_row.sum !== 23) $fatal(1, "sum %0d", of_row.sum);
    if (cells[1].v !== 20) $fatal(1, "cells[1].v %0d", cells[1].v);
    if (of_row.first.seen !== 3) $fatal(1, "first.seen %0d", of_row.first.seen);
    if (of_row.both[0].seen !== 3) $fatal(1, "both[0].seen %0d", of_row.both[0].seen);
    if (of_row.both[1].seen !== 20) $fatal(1, "both[1].seen %0d", of_row.both[1].seen);
    $display("All checks passed");
  end
endmodule
