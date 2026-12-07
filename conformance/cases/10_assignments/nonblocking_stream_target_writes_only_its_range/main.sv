// A nonblocking assignment to a stream target whose operand carries a `with`
// range unpacks into the elements the range names alone, and the rest of the
// array is left as it is when the update lands (LRM 11.4.14.4), so an element
// written between the statement and the update keeps what was written. The
// range is evaluated with the right-hand side, where the statement is reached
// (LRM 10.4.2), as an index of any other target is: a variable it reads that
// changes afterwards does not move it, and an operand the same stream unpacks
// before it is read as it held at the statement, since that update has not
// landed yet. The array may be a variable, a member of a structure or of an
// untagged union, or a property of an object a handle names.
module Top;
  typedef int four_t[4];
  typedef struct {int f[4];} holder_t;
  typedef union {
    int f[4];
    bit [127:0] all;
  } view_t;
  class Box;
    int f[4] = '{1, 2, 3, 4};
  endclass

  int plain[4] = '{1, 2, 3, 4};
  holder_t holder = '{f: '{1, 2, 3, 4}};
  view_t view;
  Box box = new;
  int indexed[4] = '{1, 2, 3, 4};
  int bounded[4] = '{1, 2, 3, 4};
  int below[4] = '{1, 2, 3, 4};
  int descending[3:0] = '{4, 3, 2, 1};
  int delayed[4] = '{1, 2, 3, 4};
  int count = 1;
  int after_count[4] = '{1, 2, 3, 4};
  int at;

  initial begin
    view.f = '{1, 2, 3, 4};

    {>> {plain with [1 +: 1]}} <= 32'h9;
    plain[3] = 7;

    {>> {holder.f with [1 +: 1]}} <= 32'h9;
    holder.f[3] = 7;

    {>> {view.f with [1 +: 1]}} <= 32'h9;
    view.f[3] = 7;

    {>> {box.f with [1 +: 1]}} <= 32'h9;
    box.f[3] = 7;

    // The index is read where the statement is reached.
    at = 1;
    {>> {indexed with [at]}} <= 32'h9;
    at = 3;
    indexed[3] = 7;

    {>> {bounded with [1 : 2]}} <= 64'h00000008_00000009;
    bounded[3] = 7;

    {>> {below with [2 -: 2]}} <= 64'h00000008_00000009;
    below[3] = 7;

    {>> {descending with [2]}} <= 32'h9;
    descending[0] = 7;

    {>> {delayed with [1 +: 1]}} <= #2 32'h9;
    #1 delayed[3] = 7;

    // `count` takes 2 when the update lands, and the range read it as 1.
    {>> {count, after_count with [0 +: count]}} <= {32'd2, 32'hA, 32'hB};
    after_count[3] = 7;
  end

  final begin
    if (plain !== four_t'{1, 9, 3, 7})
      $fatal(1, "a variable held %p, expected '{1, 9, 3, 7}", plain);
    if (holder.f !== four_t'{1, 9, 3, 7})
      $fatal(1, "a structure's member held %p, expected '{1, 9, 3, 7}",
             holder.f);
    if (view.f !== four_t'{1, 9, 3, 7})
      $fatal(1, "a union's member held %p, expected '{1, 9, 3, 7}", view.f);
    if (box.f !== four_t'{1, 9, 3, 7})
      $fatal(1, "an object's property held %p, expected '{1, 9, 3, 7}", box.f);
    if (indexed !== four_t'{1, 9, 3, 7})
      $fatal(1, "a range at an index held %p, expected '{1, 9, 3, 7}",
             indexed);
    if (bounded !== four_t'{1, 8, 9, 7})
      $fatal(1, "a range between two bounds held %p, expected '{1, 8, 9, 7}",
             bounded);
    if (below !== four_t'{1, 8, 9, 7})
      $fatal(1, "a range counted down held %p, expected '{1, 8, 9, 7}", below);
    if (descending[2] !== 9 || descending[0] !== 7 || descending[3] !== 4)
      $fatal(1, "a descending array held %p, expected '{4, 9, 2, 7}",
             descending);
    if (delayed !== four_t'{1, 9, 3, 7})
      $fatal(1, "a delayed update left %p, expected '{1, 9, 3, 7}", delayed);
    if (count !== 2)
      $fatal(1, "the operand before the range took %0d, expected 2", count);
    if (after_count !== four_t'{10, 2, 3, 7})
      $fatal(1, "the range read its bound as %p, expected '{10, 2, 3, 7}",
             after_count);
    $display("All checks passed");
  end
endmodule
