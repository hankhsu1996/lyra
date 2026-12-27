// Assigning to the element one past a queue's last adds it (LRM 7.10.1), and
// assigning to an associative array index that does not exist allocates the
// entry (LRM 7.8.7). The value assigned may be another element of the same
// container, and what is added is the value that element held, whatever its
// type and however many elements the container comes to hold. The element it
// was read from keeps its own value.
module Top;
  typedef struct {
    string name;
    int counts[];
  } record_t;

  string names[$];
  string by_name[string];
  record_t records[$];
  logic [199:0] wide[$];
  logic [199:0] wide_by_index[int];
  string waited[$];
  int wakes = 0;

  always @(waited.size()) wakes++;

  function automatic void grow(ref string through[$]);
    through[$+1] = through[0];
  endfunction

  initial begin
    #1;
    names[0] = "the first of the names";
    for (int i = 0; i < 40; i++) names[$+1] = names[i];
    names[names.size()] = names[$];
    grow(names);
    if (names.size() != 43)
      $fatal(1, "names held %0d elements, expected 43", names.size());
    foreach (names[i])
      if (names[i] != "the first of the names")
        $fatal(1, "names[%0d] was \"%s\"", i, names[i]);

    by_name["0"] = "the first of the entries";
    for (int i = 0; i < 40; i++)
      by_name[$sformatf("%0d", i + 1)] = by_name[$sformatf("%0d", i)];
    if (by_name.num() != 41)
      $fatal(1, "by_name held %0d entries, expected 41", by_name.num());
    foreach (by_name[key])
      if (by_name[key] != "the first of the entries")
        $fatal(1, "by_name[\"%s\"] was \"%s\"", key, by_name[key]);

    records[0] = '{"a record of a queue", '{1, 2, 3}};
    records[$+1] = records[0];
    records[1].counts[2] = records[0].counts[1];
    if (records[1].name != "a record of a queue" ||
        records[1].counts.sum() != 5)
      $fatal(1, "records[1] was %p", records[1]);
    if (records[0].counts[2] != 3)
      $fatal(1, "a write to records[1] left records[0] %p", records[0]);

    wide[0] = {100{2'b1x}};
    wide[$+1] = wide[0];
    wide_by_index[4] = wide[1];
    wide_by_index[-5] = wide_by_index[4];
    if (wide[1] !== {100{2'b1x}} || wide_by_index[-5] !== {100{2'b1x}})
      $fatal(1, "wide values were %b and %b", wide[1], wide_by_index[-5]);

    waited[0] = "an element of a queue waited on";
    #1;
    waited[$+1] = waited[0];
    #1;
    if (waited[1] != "an element of a queue waited on")
      $fatal(1, "waited[1] was \"%s\"", waited[1]);
    if (wakes != 2) $fatal(1, "the wait ran %0d times, expected 2", wakes);
    $display("All checks passed");
  end
endmodule
