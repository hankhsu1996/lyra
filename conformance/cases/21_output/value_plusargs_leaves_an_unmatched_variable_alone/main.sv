// @argv: +HIT=42 +NAME=hi
// @reports-none: warning
//
// Where no plusarg matches, $value$plusargs returns zero, leaves the variable
// it is given unmodified and generates no warning (LRM 21.6), whatever that
// variable is: an associative array's element that does not exist is not
// read and not allocated (LRM 7.8.6, 7.8.7), and a queue's element past its
// end is not written. Where one matches, the converted value is stored in the
// element the variable names and nowhere beside it, and a store into an
// associative array's element that does not exist allocates it as any write
// does, reading nothing first.
module Top;
  class Holder;
    int field = 5;
  endclass

  int counts[int];
  string names[int];
  int queued[$];
  int plain = 77;
  string text = "kept";
  Holder missed = new;
  Holder written = new;
  typedef int four_t[4];
  four_t fixed = '{5, 5, 5, 5};
  int matched[10];

  initial begin
    matched[0] = $value$plusargs("ABSENT=%d", counts[3]);
    matched[1] = $value$plusargs("ABSENT=%s", names[7]);
    matched[2] = $value$plusargs("ABSENT=%d", queued[4]);
    matched[3] = $value$plusargs("ABSENT=%d", plain);
    matched[4] = $value$plusargs("ABSENT=%s", text);
    matched[5] = $value$plusargs("ABSENT=%d", missed.field);
    matched[6] = $value$plusargs("HIT=%d", counts[9]);
    matched[7] = $value$plusargs("NAME=%s", names[2]);
    matched[8] = $value$plusargs("HIT=%d", written.field);
    matched[9] = $value$plusargs("HIT=%d", fixed[2]);
  end

  final begin
    for (int i = 0; i < 6; i++) begin
      if (matched[i] !== 0)
        $fatal(1, "lookup %0d returned %0d with no plusarg to match", i,
               matched[i]);
    end
    for (int i = 6; i < 10; i++) begin
      if (matched[i] === 0) $fatal(1, "lookup %0d matched nothing", i);
    end
    if (counts.num() !== 1 || !counts.exists(9))
      $fatal(1, "counts holds %0d entries, expected only 9", counts.num());
    if (counts[9] !== 42) $fatal(1, "counts[9] was %0d, expected 42",
                                 counts[9]);
    if (names.num() !== 1 || !names.exists(2))
      $fatal(1, "names holds %0d entries, expected only 2", names.num());
    if (names[2] != "hi") $fatal(1, "names[2] was %s, expected hi", names[2]);
    if (queued.size() !== 0)
      $fatal(1, "queued holds %0d elements, expected 0", queued.size());
    if (plain !== 77) $fatal(1, "plain was %0d, expected 77", plain);
    if (text != "kept") $fatal(1, "text was %s, expected kept", text);
    if (missed.field !== 5)
      $fatal(1, "missed.field was %0d, expected 5", missed.field);
    if (written.field !== 42)
      $fatal(1, "written.field was %0d, expected 42", written.field);
    if (fixed != four_t'{5, 5, 42, 5})
      $fatal(1, "fixed was %p, expected '{5, 5, 42, 5}", fixed);
    $display("All checks passed");
  end
endmodule
