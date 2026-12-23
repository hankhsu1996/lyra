// A subroutine may state a default "for each singular argument" (LRM 13.5.3),
// which a queue is not (LRM 6.4), and the standard says nothing of a default
// for one. The front end accepts it, and Lyra takes the default as it takes any
// argument: the formal is assigned its value, keeps as much of it as the bound
// the formal is declared with admits, and is held to that bound rather than to
// the one the default was declared with (LRM 7.10.5). A default a call does not
// use changes nothing. This case holds Lyra to that, for a default naming a
// variable of the module and one naming an earlier formal.
module Top;
  typedef int narrow_q [$:1];
  typedef int free_q [$];

  free_q four = '{1, 2, 3, 4};
  narrow_q two = '{5, 6};

  function automatic void holds(string what, free_q value, free_q expected);
    if (value != expected)
      $fatal(1, "%s held %p, expected %p", what, value, expected);
  endfunction

  function automatic free_q from_variable(narrow_q given = four);
    given.push_back(9);
    return given;
  endfunction

  function automatic free_q free_from_variable(free_q given = two);
    given.push_back(9);
    return given;
  endfunction

  function automatic free_q from_formal(free_q first, narrow_q given = first);
    given.push_back(9);
    return given;
  endfunction

  function automatic free_q free_from_formal(narrow_q first, free_q given = first);
    given.push_back(9);
    return given;
  endfunction

  initial begin
    holds("a bounded formal", from_variable(), '{1, 2});
    holds("a bounded formal given its argument", from_variable('{7}), '{7, 9});
    holds("an unbounded formal", free_from_variable(), '{5, 6, 9});
    holds("a bounded formal of an earlier one", from_formal(four), '{1, 2});
    holds("an unbounded formal of an earlier one", free_from_formal(two),
          '{5, 6, 9});
    $display("All checks passed");
  end
endmodule
