package Shared;
  class Node;
  endclass
endpackage

module Numbers (
    input var int d[]
);
endmodule

module Events (
    input var event e
);
endmodule

module Objects (
    input var Shared::Node n
);
endmodule

module EventNet (
    input event e  // refused: an input port with no port kind holding a dynamic array, a queue, an associative array or an event is a net, which is not yet supported; 'input var' declares the variable port
);
endmodule

module Top;
  int numbers[];
  event happened;
  Shared::Node node;

  Numbers of_numbers (numbers);
  Objects of_an_object (node);
  Events of_an_event (happened);  // refused: connecting a port of type 'event' is not yet supported
  EventNet as_a_net (happened);  // refused: connecting a port of type 'event' is not yet supported
endmodule
