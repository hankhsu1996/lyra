// An assignment operator, an increment or a decrement on part of a variable
// reads that part, computes, and writes it back, evaluating an index on its
// left once (LRM 11.4.1, 11.4.2). It changes that part and leaves the rest,
// whether or not a process waits on the variable, and each wait sees its
// variable change (LRM 9.4.2). A position the variable does not have is written
// nothing (LRM 7.4.5, 7.10.1, 11.5.1). A write of elements the same variable is
// read for takes the values it held before the write (LRM 10.4.1). So one
// module's variables, written the same way beside waits and with none, by a
// function and by a task that waits, hold the same values.
module Written #(parameter bit WAITED_ON = 0) ();
  typedef struct {
    int count;
    string name;
    int marks[3];
  } record_t;

  class Holder;
    int marks[3];
    logic [15:0] flags;
  endclass

  int first[4];
  int second[4];
  record_t records[2];
  logic [99:0] bits;
  int queue[$];
  int keyed[string];
  string word;
  Holder holder;
  int used;

  int woken[8];
  int asked;

  if (WAITED_ON) begin : waits
    always @(first[1]) woken[0]++;
    always @(second[2]) woken[1]++;
    always @(records[1].marks[2]) woken[2]++;
    always @(bits) woken[3]++;
    always @(queue[1]) woken[4]++;
    always @(keyed["b"]) woken[5]++;
    always @(word) woken[6]++;
    always @(records[0].count) woken[7]++;
  end

  function automatic int asked_for(int at);
    asked++;
    return at;
  endfunction

  function automatic void by_reference(
      ref int whole[4], ref logic [99:0] vector, input int at);
    whole[at] += 10;
    whole[at]++;
    vector[at*8+:8] ^= 8'hff;
  endfunction

  function automatic void in_a_function(int at);
    first[asked_for(at)] += 10;
    first[at]++;
    first[at] <<= 1;
    second[at+1] -= 2;
    --second[at+1];
    records[at].marks[at+1] += 4;
    records[at].name = "some";
    records[0].count += 3;
    bits[at*8+:8] |= 8'h5a;
    bits[at*8+:8] ^= 8'hff;
    bits[99] = 1'b1;
    queue[at] *= 5;
    queue[at+1]--;
    keyed["b"] += 7;
    keyed["a"]++;
    word[at] = "x";
    holder.marks[at] += 2;
    holder.marks[at]++;
    holder.flags[at+:4] ^= 4'hf;

    second[0+:2] = second[2+:2];
    by_reference(second, bits, 3);
    used = (first[0] += 4) + second[at]++;

    first[at+9] += 1;
    records[at+4].count++;
    bits[at*200+:8] = 8'hff;
    queue[at+8] += 1;
  endfunction

  task automatic in_a_task(int at);
    first[asked_for(at)] += 10;
    #1 first[at]++;
    first[at] <<= 1;
    #1 second[at+1] -= 2;
    --second[at+1];
    records[at].marks[at+1] += 4;
    #1 records[at].name = "some";
    records[0].count += 3;
    bits[at*8+:8] |= 8'h5a;
    #1 bits[at*8+:8] ^= 8'hff;
    bits[99] = 1'b1;
    queue[at] *= 5;
    #1 queue[at+1]--;
    keyed["b"] += 7;
    #1 keyed["a"]++;
    word[at] = "x";
    #1 holder.marks[at] += 2;
    holder.marks[at]++;
    holder.flags[at+:4] ^= 4'hf;

    #1 second[0+:2] = second[2+:2];
    by_reference(second, bits, 3);
    #1 used = (first[0] += 4) + second[at]++;

    first[at+9] += 1;
    records[at+4].count++;
    #1 bits[at*200+:8] = 8'hff;
    queue[at+8] += 1;
  endtask

  task automatic run(bit waiting);
    first = '{1, 2, 3, 4};
    second = '{5, 6, 7, 8};
    records = '{2{'{0, "none", '{0, 0, 0}}}};
    bits = '0;
    queue = '{1, 2, 3};
    keyed = '{"a": 1};
    word = "abc";
    holder = new;
    holder.flags = '0;
    used = 0;
    #1;
    foreach (woken[i]) woken[i] = 0;
    asked = 0;

    if (waiting) in_a_task(1);
    else in_a_function(1);
    #1;

    if (first[0] !== 5 || first[1] !== 26 || first[2] !== 3 || first[3] !== 4)
      $fatal(1, "first was %p", first);
    if (second[0] !== 4 || second[1] !== 9 || second[2] !== 4 ||
        second[3] !== 19)
      $fatal(1, "second was %p", second);
    if (records[0].count !== 3 || records[0].name != "none" ||
        records[0].marks[2] !== 0 || records[1].count !== 0 ||
        records[1].name != "some" || records[1].marks[1] !== 0 ||
        records[1].marks[2] !== 4)
      $fatal(1, "records was %p", records);
    if (bits !== {1'b1, 67'h0, 8'hff, 8'h00, 8'ha5, 8'h00})
      $fatal(1, "bits was %h", bits);
    if (queue.size() !== 3 || queue[0] !== 1 || queue[1] !== 10 ||
        queue[2] !== 2)
      $fatal(1, "queue was %p", queue);
    if (keyed.num() !== 2 || keyed["a"] !== 2 || keyed["b"] !== 7)
      $fatal(1, "keyed was %p", keyed);
    if (word != "axc") $fatal(1, "word was %s, expected axc", word);
    if (holder.marks[0] !== 0 || holder.marks[1] !== 3 ||
        holder.marks[2] !== 0 || holder.flags !== 16'h001e)
      $fatal(1, "holder was %p", holder);
    if (used !== 13) $fatal(1, "used was %0d, expected 13", used);
    if (asked !== 1) $fatal(1, "an index was evaluated %0d times", asked);
    foreach (woken[i])
      if (WAITED_ON ? woken[i] == 0 : woken[i] != 0)
        $fatal(1, "wait %0d ran %0d times", i, woken[i]);
  endtask
endmodule

module Top;
  Written #(.WAITED_ON(0)) quiet ();
  Written #(.WAITED_ON(1)) waited ();

  initial begin
    for (int waiting = 0; waiting < 2; waiting++) begin
      quiet.run(waiting[0]);
      waited.run(waiting[0]);
    end
    $display("All checks passed");
    $finish;
  end
endmodule
