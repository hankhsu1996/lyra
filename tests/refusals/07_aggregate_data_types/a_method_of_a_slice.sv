module Top;
  int q[$] = {1, 2, 3};
  initial $display(q[0:1].size());
  initial q.push_back(4);
  initial q[0:1].push_back(5);  // refused: a method changing how many elements a slice of an array holds is not yet supported
endmodule
