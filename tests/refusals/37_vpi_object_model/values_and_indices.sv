// Parameters of one value, of an array and of a queue (LRM 37.28), and
// associative arrays of each kind of index (LRM 7.8, 37.17), whose entries a
// design's foreign half lists, names and asks the index of.
module Top;
  import "DPI-C" context function void ask();

  class Key;
  endclass

  parameter int WHOLE = 4;
  parameter int SEVERAL[2] = '{1, 2};
  localparam int QUEUED[$] = '{1, 2};

  int by_number[int];
  int by_text[string];
  int by_object[Key];
  int wild[*];

  initial begin
    automatic Key key = new;
    by_number[3] = 1;
    by_text["three"] = 1;
    by_object[key] = 1;
    wild[3] = 1;
    ask();
  end
endmodule
