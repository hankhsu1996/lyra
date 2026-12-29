module Top;
  class Arrays;
    rand int a[4];
    rand int rows[4][2];
    rand int entries[*];
    rand int named[string];
    rand real reals[3];
    rand int v;
    rand bit [1:0] i;
    rand bit [79:0] wide;
    constraint c_unique {unique {a};}
    constraint c_unique_row {unique {rows[1]};}
    constraint c_element {a[i] == 1;}
    constraint c_named_sum {named.sum() == 1;}
    constraint c_index_sum {a.sum() with (item) == 9;}
    constraint c_unique_slice {unique {a[0:1]};}  // refused: a slice of an unpacked array in a constraint is not yet supported
    constraint c_inside_slice {v inside {a[0:1]};}  // refused: a slice of an unpacked array in a constraint is not yet supported
    constraint c_unique_chosen {unique {rows[i]};}  // refused: a unique array at a position a variable of the problem decides in a constraint is not yet supported
    constraint c_entry {entries[i] == 1;}  // refused: a position a variable of the problem decides in an array whose index is a wildcard in a constraint is not yet supported
    constraint c_wide {a[wide] == 1;}  // refused: a position wider than 64 bits a variable of the problem decides in a constraint is not yet supported
    constraint c_unique_entries {unique {entries};}  // refused: an array whose index is a wildcard in a constraint is not yet supported
    constraint c_unique_reals {unique {reals};}  // refused: an array whose elements are not integral in a constraint is not yet supported
    constraint c_reduced {named.sum() with (item) == 1;}  // refused: a reduction with a 'with' clause over an array whose index is not integral in a constraint is not yet supported
  endclass

  Arrays arrays = new;
  initial void'(arrays.randomize());
endmodule
