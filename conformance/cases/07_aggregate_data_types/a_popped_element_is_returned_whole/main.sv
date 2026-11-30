// pop_front and pop_back remove an element at an end of a queue and return it
// (LRM 7.10.2.4, 7.10.2.5), whatever the element's type: an unpacked array, a
// structure holding a string and an array, a tagged union holding its larger
// member. The element returned is the whole of what the queue held, and a pop
// whose value is discarded removes the element all the same. An element popped
// while a subroutine holds it by reference goes on existing for that
// subroutine (LRM 13.5.2), and the pop still returns its value.
module Top;
  typedef int ints_t [300];
  typedef struct {
    string text;
    ints_t values;
  } record_t;
  typedef union tagged {
    int few;
    ints_t many;
  } choice_t;

  ints_t arrays [$];
  record_t records [$];
  choice_t choices [$];

  ints_t array;
  record_t record;
  choice_t choice;
  int seen;
  string seen_text;

  task automatic hold(ref ints_t held);
    #2;
    seen = held[299];
  endtask

  task automatic hold_record(ref record_t held);
    #2;
    seen_text = held.text;
  endtask

  function automatic ints_t filled(int base);
    ints_t made;
    foreach (made[i]) made[i] = base + i;
    return made;
  endfunction

  initial begin
    arrays.push_back(filled(100));
    arrays.push_back(filled(200));
    arrays.push_back(filled(300));
    array = arrays.pop_front();
    if (array != filled(100))
      $fatal(1, "pop_front returned an array starting %0d", array[0]);
    array = arrays.pop_back();
    if (array != filled(300))
      $fatal(1, "pop_back returned an array starting %0d", array[0]);
    void'(arrays.pop_front());
    if (arrays.size() !== 0)
      $fatal(1, "a discarded pop left %0d arrays", arrays.size());

    records.push_back('{text: "a string long enough to own storage, first",
                        values: filled(10)});
    records.push_back('{text: "a string long enough to own storage, last",
                        values: filled(20)});
    record = records.pop_back();
    if (record.text != "a string long enough to own storage, last" ||
        record.values != filled(20))
      $fatal(1, "pop_back returned the record '%s'", record.text);
    record = records.pop_front();
    if (record.text != "a string long enough to own storage, first" ||
        record.values != filled(10))
      $fatal(1, "pop_front returned the record '%s'", record.text);
    if (records.size() !== 0)
      $fatal(1, "the pops left %0d records", records.size());
    records.push_back(record);
    void'(records.pop_back());
    if (records.size() !== 0)
      $fatal(1, "a discarded pop left %0d records", records.size());

    choices.push_back(tagged many filled(7));
    choices.push_back(tagged few 3);
    choice = choices.pop_front();
    case (choice) matches
      tagged many .values:
        if (values != filled(7))
          $fatal(1, "pop_front returned a union holding an array starting %0d",
                 values[0]);
      default: $fatal(1, "pop_front returned a union not holding its array");
    endcase
    choice = choices.pop_back();
    case (choice) matches
      tagged few .value:
        if (value !== 3)
          $fatal(1, "pop_back returned a union holding %0d", value);
      default: $fatal(1, "pop_back returned a union not holding its int");
    endcase

    arrays.push_back(filled(400));
    arrays.push_back(filled(500));
    seen = 0;
    fork hold(arrays[1]); join_none
    #1 array = arrays.pop_back();
    if (array != filled(500))
      $fatal(1, "a held element popped returned an array starting %0d",
             array[0]);
    #2;
    if (seen !== 799)
      $fatal(1, "the holder of a popped element read %0d, expected 799", seen);
    if (arrays.size() !== 1)
      $fatal(1, "the pop left %0d arrays, expected 1", arrays.size());

    records.push_back('{text: "a string long enough to own storage, held",
                        values: filled(30)});
    seen_text = "";
    fork hold_record(records[0]); join_none
    #1 record = records.pop_front();
    if (record.text != "a string long enough to own storage, held" ||
        record.values != filled(30))
      $fatal(1, "a held record popped returned '%s'", record.text);
    #2;
    if (seen_text != "a string long enough to own storage, held")
      $fatal(1, "the holder of a popped record read '%s'", seen_text);

    $display("All checks passed");
  end
endmodule
