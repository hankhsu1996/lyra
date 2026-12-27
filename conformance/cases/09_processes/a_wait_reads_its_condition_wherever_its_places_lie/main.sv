// A wait statement blocks until its condition becomes true, whatever storage
// the condition reads and however that storage is reached (LRM 9.4.3). Which
// element an index names, how many elements an array holds and what a string
// holds may all change while the procedure waits, and the condition is what
// its expression is worth then: an index moved onto an element that is already
// set makes the condition true though no element changed, and an element set
// where the index does not point leaves it false.
//
// The condition may read a variable of the procedure's own, or a `ref` formal,
// which is the variable its actual names (LRM 13.5.2). Changes that leave the
// condition false keep the procedure waiting, however many there are.
//
// A process suspended while it waits does not run. Resumed, it goes on at once
// where the condition is true then and goes on waiting where it is not, a
// condition that was true only while it was suspended included (LRM 9.7).
module Top;
  logic [3:0] flags;
  int index;
  int elements[];
  int items[$];
  string word;
  int counter;
  logic by_reference;
  logic held;
  logic passing;

  int indexed_time = -1;
  int element_time = -1;
  int resized_time = -1;
  int size_time = -1;
  int string_time = -1;
  int own_time = -1;
  int reference_time = -1;
  int held_time = -1;
  int passing_time = -1;
  int repeated_times[$];
  int expected_times[$] = '{1, 3, 4};

  process holding;
  process passed_over;

  task automatic wait_for(ref logic condition);
    wait (condition);
    reference_time = $time;
  endtask

  initial begin
    wait (flags[index]);
    indexed_time = $time;
  end

  initial begin
    wait (elements[1] == 7);
    element_time = $time;
  end

  initial begin
    wait (elements[2] == 9);
    resized_time = $time;
  end

  initial begin
    wait (items.size() == 2);
    size_time = $time;
  end

  initial begin
    wait (word == "go");
    string_time = $time;
  end

  initial begin
    automatic int target = 3;
    wait (counter == target);
    own_time = $time;
  end

  initial wait_for(by_reference);

  initial begin
    holding = process::self();
    wait (held);
    held_time = $time;
  end

  initial begin
    passed_over = process::self();
    wait (passing);
    passing_time = $time;
  end

  // One wait reached again on each pass of a loop tests its condition each
  // time it is reached.
  initial begin
    for (int i = 1; i <= 3; i++) begin
      wait (counter >= i);
      repeated_times.push_back($time);
    end
  end

  initial begin
    flags = '0;
    index = 0;
    elements = '{0, 0};
    word = "";
    by_reference = 0;
    held = 0;
    passing = 0;

    #1 flags[2] = 1;
    elements[0] = 7;
    items.push_back(1);
    word = "g";
    counter = 1;
    #1 index = 1;
    elements[1] = 7;
    items.push_back(2);
    word = "go";
    #1 index = 2;
    elements = '{7, 7, 9};
    counter = 2;
    #1 counter = 3;
    by_reference = 1;

    #1 holding.suspend();
    passed_over.suspend();
    #1 held = 1;
    passing = 1;
    #1 passing = 0;
    #1 holding.resume();
    passed_over.resume();
    #1 passing = 1;
  end

  final begin
    if (indexed_time !== 3)
      $fatal(1, "a condition reading flags[index] ended at %0d, expected 3",
             indexed_time);
    if (element_time !== 2)
      $fatal(1, "a condition reading an element ended at %0d, expected 2",
             element_time);
    if (resized_time !== 3)
      $fatal(1, "a condition reading a new element ended at %0d, expected 3",
             resized_time);
    if (size_time !== 2)
      $fatal(1, "a condition reading a queue's size ended at %0d, expected 2",
             size_time);
    if (string_time !== 2)
      $fatal(1, "a condition reading a string ended at %0d, expected 2",
             string_time);
    if (own_time !== 4)
      $fatal(1, "a condition reading an automatic ended at %0d, expected 4",
             own_time);
    if (reference_time !== 4)
      $fatal(1, "a condition reading a ref formal ended at %0d, expected 4",
             reference_time);
    if (held_time !== 8)
      $fatal(1, "a condition true when resumed ended at %0d, expected 8",
             held_time);
    if (passing_time !== 9)
      $fatal(1, "a condition true only while suspended ended at %0d, expected 9",
             passing_time);
    if (repeated_times != expected_times)
      $fatal(1, "a wait in a loop ended at %p, expected 1, 3 and 4",
             repeated_times);
    $display("All checks passed");
  end
endmodule
