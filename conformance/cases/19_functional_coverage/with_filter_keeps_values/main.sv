// A `with` filter keeps the values of a bin's range list for which its
// expression holds, `item` standing for each, and may call a function; a bin
// naming its coverpoint stands for all its values (LRM 19.5.1.1). The
// expression need not read `item`, so it keeps every value or none, in any
// kind of bin and any form of one, and an `item` an array method declares
// inside it is that method's own. A bin left with no values is excluded from
// coverage (LRM 19.5.5, 19.11.1).
module Top;
  bit [7:0] x;
  localparam int N = 2;
  int q[$] = '{41, 1};

  function automatic bit odd(bit [7:0] value);
    return value[0];
  endfunction

  covergroup cg;
    a: coverpoint x {
      bins mod3[] = {[0:15]} with (item % 3 == 0);
      bins odds[] = a with (odd(item) && item < 8);
    }
  endgroup

  covergroup unread;
    a: coverpoint x {
      bins keep_all[] = {[20:21]} with (N == 2);
      ignore_bins ig = {[20:20]} with (N == 2);
      bins never = {[22:23]} with (N == 3);
      bins one = {[24:25]} with (N == 2);
      bins fixed[2] = {[26:29]} with (N == 2);
      bins nothing[] = a with (N == 3);
      illegal_bins bad = {[30:31]} with (N == 3);
      bins nested[] = {[40:43]} with (q.sum() with (int'(item)) > item);
    }
  endgroup

  int covered = -1, total = -1;
  int unread_covered = -1, unread_total = -1;
  // 30 is in no bin: the illegal bin's filter keeps none of its values.
  bit [7:0] x_values[4] = '{21, 24, 30, 40};

  initial begin
    static cg g = new;
    // Constructed once `q` holds its values, which a filter reads.
    unread u;
    real ignored;
    u = new;
    x = 3; g.sample();
    x = 5; g.sample();
    x = 4; g.sample();
    ignored = g.get_inst_coverage(covered, total);
    foreach (x_values[i]) begin
      x = x_values[i];
      u.sample();
    end
    ignored = u.a.get_inst_coverage(unread_covered, unread_total);
  end

  final begin
    // mod3[0, 3, ..., 15] and odds[1, 3, 5, 7]; 3 hits two bins, 5 one.
    if (covered !== 3 || total !== 10)
      $fatal(1, "%0d of %0d bins covered, expected 3 of 10", covered, total);
    // keep_all[21] (keep_all[20] is emptied by the ignored value), one,
    // fixed[0:1] and nested[40, 41]; 21, 24 and 40 are hit.
    if (unread_covered !== 3 || unread_total !== 6)
      $fatal(1, "%0d of %0d bins of coverpoint a covered, expected 3 of 6", unread_covered,
             unread_total);
    $display("All checks passed");
  end
endmodule
