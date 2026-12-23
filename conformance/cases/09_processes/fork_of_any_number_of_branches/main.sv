// A fork starts one process for each of its statements, and the standard sets
// no limit on how many it has, so a fork of 256 starts each of them once as a
// fork of two does, under each of the three join keywords (LRM 9.3.2). A join
// resumes when the last has ended, a join_any when the first has, and what a
// join_any or a join_none did not wait for goes on running.

// Branches that each mark one position, from `p` on, after the delay `d`.
`define B1(m, p, d) #(d) m[p] = 1;
`define B4(m, p, d) `B1(m, p, d) `B1(m, p + 1, d) `B1(m, p + 2, d) `B1(m, p + 3, d)
`define B16(m, p, d) `B4(m, p, d) `B4(m, p + 4, d) `B4(m, p + 8, d) `B4(m, p + 12, d)
`define B64(m, p, d) `B16(m, p, d) `B16(m, p + 16, d) `B16(m, p + 32, d) `B16(m, p + 48, d)
`define B255(m, d) \
  `B64(m, 0, d) `B64(m, 64, d) `B64(m, 128, d) \
  `B16(m, 192, d) `B16(m, 208, d) `B16(m, 224, d) \
  `B4(m, 240, d) `B4(m, 244, d) `B4(m, 248, d) \
  `B1(m, 252, d) `B1(m, 253, d) `B1(m, 254, d)

module Top;
  bit [255:0] joined, any, none;
  int join_time, any_time, none_time;
  bit [255:0] join_seen, any_seen, none_seen;
  bit [255:0] any_later, none_later;

  initial begin
    fork
      `B255(joined, 10)
      #20 joined[255] = 1;
    join
    join_time = $time;
    join_seen = joined;

    fork
      `B255(any, 10)
      #5 any[255] = 1;
    join_any
    any_time = $time;
    any_seen = any;
    #10;
    any_later = any;

    fork
      `B255(none, 10)
      #10 none[255] = 1;
    join_none
    none_time = $time;
    none_seen = none;
    #20;
    none_later = none;
  end

  final begin
    if (join_time !== 20)
      $fatal(1, "join_time was %0d, expected 20", join_time);
    if (join_seen !== '1)
      $fatal(1, "join_seen was %h, expected every branch", join_seen);
    if (any_time !== 25)
      $fatal(1, "any_time was %0d, expected 25", any_time);
    if (any_seen !== {1'b1, 255'b0})
      $fatal(1, "any_seen was %h, expected the last branch alone", any_seen);
    if (any_later !== '1)
      $fatal(1, "any_later was %h, expected every branch", any_later);
    if (none_time !== 35)
      $fatal(1, "none_time was %0d, expected 35", none_time);
    if (none_seen !== '0)
      $fatal(1, "none_seen was %h, expected no branch", none_seen);
    if (none_later !== '1)
      $fatal(1, "none_later was %h, expected every branch", none_later);
    $display("All checks passed");
  end
endmodule
