// An associative array with a wildcard index may not be used with an array
// manipulation method "that returns an index value or array of values" (LRM
// 7.8.1), which can be read of an array of index values or of any array. Lyra
// takes the first reading: a locator that returns elements, and `map`, act on
// such an array as on one of any other index type, visiting its entries in
// their numerical order.
module Top;
  typedef int numbers_t[$];

  int by_any[*];
  int doubled[*];
  int empty[*];
  numbers_t found, first, last, least, most, distinct, none, least_of_none;

  initial begin
    by_any[40'h1_0000_0000] = 7;
    by_any[8'd2] = 3;
    by_any["key"] = 7;
    by_any[1] = 5;

    found = by_any.find with (item > 4);
    first = by_any.find_first with (item > 5);
    last = by_any.find_last with (item < 6);
    least = by_any.min;
    most = by_any.max with (-item);
    distinct = by_any.unique;
    none = empty.find with (1);
    least_of_none = empty.min;
    doubled = by_any.map with (item * 2);
  end

  function automatic void Expect(string what, numbers_t got, numbers_t wanted);
    if (got != wanted) $fatal(1, "%s was %p, expected %p", what, got, wanted);
  endfunction

  final begin
    Expect("find", found, '{5, 7, 7});
    Expect("find_first", first, '{7});
    Expect("find_last", last, '{3});
    Expect("min", least, '{3});
    Expect("max", most, '{3});
    Expect("unique", distinct, '{5, 3, 7});
    Expect("find in an array of no entries", none, '{});
    Expect("min of an array of no entries", least_of_none, '{});
    if (doubled.num() !== 4 || doubled[1] !== 10 || doubled[2] !== 6 ||
        doubled["key"] !== 14 || doubled[40'h1_0000_0000] !== 14)
      $fatal(1, "map answered %0d entries: %0d %0d %0d %0d", doubled.num(),
             doubled[1], doubled[2], doubled["key"], doubled[40'h1_0000_0000]);
    $display("All checks passed");
  end
endmodule
