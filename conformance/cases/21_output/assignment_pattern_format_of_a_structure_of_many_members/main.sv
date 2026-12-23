// %p prints a structure as an assignment pattern naming every member it
// declares, and the standard sets no limit on how many that is, so a structure
// of thirty-two members prints each of them, under its own name and in the
// order declared, whether it is packed or unpacked and whether it stands alone
// or as a member of another. White space is the tool's to choose, a repeated
// value may be printed once as a default, and more than 1024 characters may be
// cut, so each member here holds a value of its own, the text is shorter than
// that, and the comparison skips spaces (LRM 21.2.1.6).

// Names sharing a prefix: 32 of them, `<p>000` through `<p>133`.
`define N4(p) p``0, p``1, p``2, p``3
`define N16(p) `N4(p``0), `N4(p``1), `N4(p``2), `N4(p``3)
`define N32(p) `N16(p``0), `N16(p``1)

module Top;
  typedef struct packed {
    bit [4:0] `N32(a_long_packed_name_);
  } packed_t;

  typedef struct {
    bit [4:0] `N32(an_unpacked_name_);
  } unpacked_t;

  typedef struct {
    packed_t inner;
    bit last;
  } holding_t;

  // Every member named `prefix` and the three base-four digits of its
  // position, holding that position.
  function automatic string members(string prefix);
    string text = "'{";
    for (int i = 0; i < 32; i++) begin
      if (i > 0) text = {text, ","};
      text = {text, prefix,
              $sformatf("%0d%0d%0d:%0d", i / 16, i / 4 % 4, i % 4, i)};
    end
    return {text, "}"};
  endfunction

  function automatic string without_spaces(string text);
    string kept = "";
    for (int i = 0; i < text.len(); i++)
      if (text.substr(i, i) != " ") kept = {kept, text.substr(i, i)};
    return kept;
  endfunction

  function automatic string printed_packed(packed_t value);
    return $sformatf("%p", value);
  endfunction

  function automatic string printed_unpacked(unpacked_t value);
    return $sformatf("%p", value);
  endfunction

  packed_t packed_value;
  unpacked_t unpacked_value;
  holding_t holding;
  string of_packed;
  string of_unpacked;
  string of_holding;

  initial begin
    for (int i = 0; i < 32; i++) packed_value[(31 - i) * 5 +: 5] = i[4:0];
    {>>{unpacked_value}} = packed_value;
    holding.inner = packed_value;
    holding.last = 1;
    of_packed = printed_packed(packed_value);
    of_unpacked = printed_unpacked(unpacked_value);
    of_holding = $sformatf("%p", holding);
  end

  final begin
    if (without_spaces(of_packed) != members("a_long_packed_name_"))
      $fatal(1, "the packed structure printed %s", of_packed);
    if (without_spaces(of_unpacked) != members("an_unpacked_name_"))
      $fatal(1, "the unpacked structure printed %s", of_unpacked);
    if (without_spaces(of_holding) !=
        {"'{inner:", members("a_long_packed_name_"), ",last:1}"})
      $fatal(1, "the structure holding one printed %s", of_holding);
    $display("All checks passed");
  end
endmodule
