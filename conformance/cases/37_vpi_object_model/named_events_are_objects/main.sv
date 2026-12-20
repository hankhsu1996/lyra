// A named event is an object of type vpiNamedEvent, and an unpacked array of
// them one of type vpiNamedEventArray, each reached by name and by its scope's
// relation of that type (LRM 37.12, 37.27); a package's and a named block's are
// reached through them. An element of the array is a named event, reached by
// index (LRM 38.19), whose parent is the array and whose indices come from its
// own outward (detail 2); the array's ranges run from its leftmost (detail 3).
// An entry of an associative array of events, one an assignment allocated (LRM
// 7.8, 15.5.5), is a named event reached by name, and the array is an array of
// named events of its scope. A named event is reached by these relations only,
// so a scope's variables hold none, and it has a typespec of an event and no
// value to read (LRM 37.27, which gives it only `vpi_put_value`).
package P;
  event pev;
endpackage

module Top;
  import "DPI-C" context function int look();

  event ev;
  event evs[2:3][2];
  event keyed[int];
  int differences = -1;

  initial begin : main
    event bev;
    keyed[3] = ev;
    #1 differences = look();
  end

  final begin
    if (differences !== 0)
      $fatal(1, "the named events differ in %0d answers", differences);
    $display("All checks passed");
  end
endmodule
