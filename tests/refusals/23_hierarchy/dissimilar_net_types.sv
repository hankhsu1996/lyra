module Child (
    inout wand p
);
endmodule

module Top;
  wand same;
  wor other;
  Child joins_its_type (same);
  Child joins_another (other);  // refused: a connection makes one physical net of positions whose nets state dissimilar net types; a resolution over net types that resolve differently is not yet supported
endmodule
