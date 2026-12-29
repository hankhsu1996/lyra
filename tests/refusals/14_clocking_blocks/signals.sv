module Carried (
    input bit clk
);
  logic [3:0] vector;
  logic edged;
  wire [3:0] net_vector;
  clocking inputs @(posedge clk);
    input #2 vector;
  endclocking
  clocking outputs @(posedge clk);
    output #2 net_vector;
    output negedge edged;
  endclocking
  initial $display(inputs.vector);
  initial begin
    outputs.net_vector <= 1;
    outputs.edged <= 1;
  end
endmodule

module InputEdge (
    input bit clk
);
  logic sampled;
  clocking cb @(posedge clk);
    input negedge sampled;  // refused: an input skew written as an edge is not yet supported
  endclocking
  initial $display(cb.sampled);
endmodule

module OutputPart (
    input bit clk
);
  logic [3:0] vector;
  clocking cb @(posedge clk);
    output part = vector[1:0];  // refused: a clocking output whose signal is not nets alone or one variable of the scope declaring the block is not yet supported
  endclocking
  initial cb.part <= 1;
endmodule

module OutputPairNet (
    input bit clk
);
  typedef struct {
    logic a;
    logic b;
  } pair_t;
  wire pair_t net_pair;
  clocking cb @(posedge clk);
    output net_pair;  // refused: a clocking output driving a net of a type other than a 4-state packed vector is not yet supported
  endclocking
  initial cb.net_pair <= '{1, 0};
endmodule

module OutputStep (
    input bit clk
);
  logic stepped;
  clocking cb @(posedge clk);
    output #1step stepped;  // refused: a clocking output skew of '#1step' is not yet supported
  endclocking
  initial begin
    cb.stepped <= 1;
    cb.stepped <= 0;
  end
  initial cb.stepped <= 1;
endmodule

module OutputEdgeOfAnEvent;
  event ticked;
  logic value;
  clocking cb @(ticked);
    output negedge value;  // refused: an output skew written as an edge, where the clocking event is not an edge of one signal, is not yet supported
  endclocking
  initial cb.value <= 1;
endmodule

module Top;
  bit clk;
  Carried carried (clk);
  InputEdge input_edge (clk);
  OutputPart output_part (clk);
  OutputPairNet output_pair_net (clk);
  OutputStep output_step (clk);
  OutputEdgeOfAnEvent output_edge ();
endmodule
