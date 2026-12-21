// An assignment pattern gives a structure, an array or a tagged union its
// value from member expressions, each evaluated before the target takes the
// value, so a member naming the target reads what the target held before
// (LRM 10.9, 10.9.1, 10.9.2, 7.3.2). The value is the same wherever the
// pattern stands: a variable's initializer, an assignment, a return, an
// argument, a member of another pattern, a value captured by a forked process.
// A member whose evaluation disables the block the assignment is in ends the
// assignment there, so the target keeps what it held and the statements after
// it in that block do not run (LRM 9.6.2).
module Top;
  typedef struct {
    string name;
    string tag;
  } pair_t;

  typedef struct {
    pair_t inner;
    string note;
    logic [8191:0] wide;
  } holder_t;

  typedef union tagged {
    string text;
    int count;
  } item_t;

  function automatic string spelled(int n);
    return $sformatf("s%0d", n);
  endfunction

  function automatic logic [8191:0] wide_of(int n);
    logic [8191:0] w = '0;
    w[8000+:8] = n[7:0];
    return w;
  endfunction

  function automatic pair_t made(int n);
    return '{name: spelled(n), tag: spelled(n + 1)};
  endfunction

  function automatic string joined(pair_t p);
    return {p.name, "/", p.tag};
  endfunction

  function automatic string leave(int n);
    if (n > 0) disable run.outer;
    return "never";
  endfunction

  function automatic holder_t held_by(bit noted);
    automatic holder_t h = '{
        inner: made(3),
        note: noted ? spelled(5) : "none",
        wide: wide_of(6)};
    return h;
  endfunction

  pair_t initialized;
  pair_t assigned;
  pair_t returned;
  string argument;
  pair_t swapped;
  holder_t noted;
  holder_t plain;
  string array_of[3];
  item_t item;
  pair_t kept;
  int after;
  string forked;

  initial begin : run
    automatic pair_t local_pair = '{name: spelled(1), tag: spelled(2)};
    automatic string label = spelled(20);
    initialized = local_pair;

    assigned = '{name: spelled(7), tag: spelled(8)};
    returned = made(9);
    argument = joined('{name: spelled(11), tag: spelled(12)});

    swapped = '{name: "a", tag: "b"};
    swapped = '{name: swapped.tag, tag: swapped.name};

    noted = held_by(1);
    plain = held_by(0);

    array_of = '{spelled(13), spelled(14), spelled(15)};
    item = tagged text spelled(16);

    kept = '{name: "k", tag: "t"};
    begin : outer
      kept = '{name: spelled(17), tag: leave(1)};
      after = 1;
    end

    fork
      forked = label;
    join_none
  end

  final begin
    if (initialized.name != "s1" || initialized.tag != "s2")
      $fatal(1, "initialized was %s %s, expected s1 s2", initialized.name,
             initialized.tag);
    if (assigned.name != "s7" || assigned.tag != "s8")
      $fatal(1, "assigned was %s %s, expected s7 s8", assigned.name,
             assigned.tag);
    if (returned.name != "s9" || returned.tag != "s10")
      $fatal(1, "returned was %s %s, expected s9 s10", returned.name,
             returned.tag);
    if (argument != "s11/s12")
      $fatal(1, "argument was %s, expected s11/s12", argument);
    if (swapped.name != "b" || swapped.tag != "a")
      $fatal(1, "swapped was %s %s, expected b a", swapped.name, swapped.tag);

    if (noted.inner.name != "s3" || noted.inner.tag != "s4")
      $fatal(1, "noted.inner was %s %s, expected s3 s4", noted.inner.name,
             noted.inner.tag);
    if (noted.note != "s5")
      $fatal(1, "noted.note was %s, expected s5", noted.note);
    if (noted.wide[8000+:8] !== 8'd6 || noted.wide[7:0] !== 8'd0)
      $fatal(1, "noted.wide was %0h, expected 6 at bit 8000", noted.wide);
    if (plain.note != "none")
      $fatal(1, "plain.note was %s, expected none", plain.note);

    if (array_of[0] != "s13" || array_of[1] != "s14" || array_of[2] != "s15")
      $fatal(1, "array_of was %s %s %s, expected s13 s14 s15", array_of[0],
             array_of[1], array_of[2]);
    if (item.text != "s16")
      $fatal(1, "item.text was %s, expected s16", item.text);

    if (kept.name != "k" || kept.tag != "t")
      $fatal(1, "kept was %s %s, expected k t", kept.name, kept.tag);
    if (after !== 0)
      $fatal(1, "after was %0d, expected 0", after);

    if (forked != "s20")
      $fatal(1, "forked was %s, expected s20", forked);
    $display("All checks passed");
  end
endmodule
