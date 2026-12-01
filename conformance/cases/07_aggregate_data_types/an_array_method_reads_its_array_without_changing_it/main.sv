// A method that reads an array changes nothing it reads. Where the array is an
// element an associative array does not hold, or one past a queue's last, the
// read answers the element type's default and makes no entry (LRM 7.4.6,
// 7.8.6), so the method reads an empty array, with a `with` clause and
// without. A net of an unpacked array type is read as the value it resolves
// to (LRM 6.6).
module Top;
  int aa[string][$];
  int qq[$][$];
  wire [7:0] w[2];
  assign w[0] = 8'd3;
  assign w[1] = 8'd4;

  int plain_absent, keyed_absent, plain_past, keyed_past;
  int net_sum, net_keyed;
  int found[$];

  initial begin
    aa["x"] = '{1, 2};
    qq.push_back('{5});
    plain_absent = aa["missing"].sum();
    keyed_absent = aa["missing"].sum() with (item + 1);
    found = aa["absent"].find with (item > 0);
    plain_past = qq[qq.size()].sum();
    keyed_past = qq[qq.size()].sum() with (item + 1);
    #1;
    net_sum = w.sum();
    net_keyed = w.sum() with (int'(item) * 2);
  end

  final begin
    if (aa.num() !== 1)
      $fatal(1, "reading absent entries left %0d entries, expected 1", aa.num());
    if (qq.size() !== 1)
      $fatal(1, "reading past the last element left %0d elements, expected 1",
             qq.size());
    if (plain_absent !== 0 || keyed_absent !== 0 || found.size() !== 0 ||
        plain_past !== 0 || keyed_past !== 0)
      $fatal(1, "an absent array answered %0d, %0d, %p, %0d and %0d", plain_absent,
             keyed_absent, found, plain_past, keyed_past);
    if (net_sum !== 7 || net_keyed !== 14)
      $fatal(1, "a net answered %0d and %0d, expected 7 and 14", net_sum, net_keyed);
    $display("All checks passed");
  end
endmodule
