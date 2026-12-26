// A sized unpacked array lies in C as an array of the same dimensions, row
// after row, with the element of the lowest index of each range first (LRM
// Annex H.7.5, H.7.6), and an unpacked structure as the structure of its
// members in order (Annex H.7.8). An element or a member is laid out as its own
// type is: a packed one as whole canonical elements, a scalar as one byte of
// the values of H.10.1.1, and a string as one pointer, of which an output one
// is copied at the return, and an inout one the foreign side leaves alone keeps
// its value (Annex H.8.10.1).
module Top;
  typedef struct {
    int a;
    bit [6:1][1:8] b[65:2];
    int c;
  } triple_t;
  typedef struct {
    byte b;
    real r;
    shortint s[2:0];
    longint l;
    byte e;
  } item_t;
  typedef struct {
    string t[0:1];
    int n;
    string s;
  } texts_t;

  import "DPI-C" function void read_rows(
      input shortint two[2:1][0:2], input byte three[0:1][1:0][0:2]);
  import "DPI-C" function void fill_ranges(
      output int down[3:0], output int around_zero[-1:1], output int one[5:5]);
  import "DPI-C" function void pass_scalars(
      input logic v[0:3], input bit b[1:0], output logic w[3:0]);
  import "DPI-C" function void pass_packed_elements(
      input bit [36:0] v[1:0], inout logic [3:0] w[0:2]);
  import "DPI-C" function void pass_triple(inout triple_t t);
  import "DPI-C" function void pass_items(inout item_t r[1:0]);
  import "DPI-C" function void pass_texts(input texts_t i, output texts_t o);
  import "DPI-C" function void pass_text_array(
      input string i[2:0], output string o[2:0], inout string io[2:0]);
  import "DPI-C" function void pass_open_texts(
      input string i[], inout string io[]);
  import "DPI-C" function int first_failure();

  shortint two[2:1][0:2];
  byte three[0:1][1:0][0:2];
  int down[3:0];
  int around_zero[-1:1];
  int one[5:5];
  logic v[0:3];
  bit b[1:0];
  logic w[3:0];
  bit [36:0] wide[1:0];
  logic [3:0] narrow[0:2];
  triple_t triple;
  item_t items[1:0];
  texts_t texts_in, texts_out;
  string in_texts[2:0], out_texts[2:0], inout_texts[2:0], first_texts[2:0];
  string open_in[5:7], open_inout[7:5];

  function automatic void check(
      string what, logic [63:0] got, logic [63:0] want);
    if (got !== want) $fatal(1, "%s was %h, expected %h", what, got, want);
  endfunction

  function automatic void check_text(string what, string got, string want);
    if (got != want) $fatal(1, "%s was '%s', expected '%s'", what, got, want);
  endfunction

  initial begin
    foreach (two[i, j]) two[i][j] = shortint'(i * 10 + j);
    foreach (three[i, j, k]) three[i][j][k] = byte'(i * 64 + j * 16 + k);
    read_rows(two, three);

    fill_ranges(down, around_zero, one);
    foreach (down[k]) check("an element of [3:0]", down[k], 100 + k);
    foreach (around_zero[k])
      check("an element of [-1:1]", around_zero[k], 201 + k);
    check("the element of [5:5]", one[5], 300);

    v = '{1'b0, 1'b1, 1'bz, 1'bx};
    b[0] = 1'b1;
    b[1] = 1'b0;
    pass_scalars(v, b, w);
    check("scalar 0", {63'b0, w[0]}, {63'b0, 1'bx});
    check("scalar 1", {63'b0, w[1]}, {63'b0, 1'bz});
    check("scalar 2", w[2], 1);
    check("scalar 3", w[3], 0);

    wide[0] = 37'h0A_11112222;
    wide[1] = 37'h15_33334444;
    narrow = '{4'h1, 4'b1x0z, 4'h3};
    pass_packed_elements(wide, narrow);
    check("packed element 0", narrow[0], 4'h1);
    check("packed element 1", narrow[1], {60'b0, 4'b1x0z});
    check("packed element 2", narrow[2], {60'b0, 4'bz011});

    // Byte [k] of each element is k but for the lowest, the element's index.
    triple.a = 11;
    triple.c = -13;
    for (int k = 2; k <= 65; k++) triple.b[k] = {40'h06_05_04_03_02, k[7:0]};
    pass_triple(triple);
    check("the first member", triple.a, 12);
    check("the last member", triple.c, 64'hFFFF_FFFF_FFFF_FFF2);
    check("the lowest element", triple.b[2], 48'h06_05_04_03_02_EE);
    check("the highest element", triple.b[65], 48'hDD_05_04_03_02_41);
    for (int k = 3; k <= 64; k++)
      check("an element between", triple.b[k], {40'h06_05_04_03_02, k[7:0]});

    for (int i = 0; i <= 1; i++) begin
      items[i].b = byte'(1 + i);
      items[i].r = 0.5 + i;
      for (int j = 0; j <= 2; j++) items[i].s[j] = shortint'(i * 100 + j);
      items[i].l = 64'h0123_4567_89AB_CDE0 + i;
      items[i].e = byte'(5 + i);
    end
    pass_items(items);
    if (items[0].r != 0.5 || items[1].r != 7.25)
      $fatal(1, "the reals were %f and %f, expected 0.5 and 7.25",
             items[0].r, items[1].r);
    check("an array element of a structure", items[1].s[2], 1234);
    check("an element left alone", items[1].s[0], 100);
    check("the last member of an item", items[0].e, 77);

    texts_in = '{t: '{"t0", ""}, n: 3, s: "deep"};
    pass_texts(texts_in, texts_out);
    check_text("text 0 of a structure", texts_out.t[0], "u0");
    check_text("text 1 of a structure", texts_out.t[1], "u1");
    check_text("the text member", texts_out.s, "out 3");
    check("the number beside the texts", texts_out.n, 3);
    texts_in.n = 7;
    first_texts[0] = texts_out.s;
    pass_texts(texts_in, texts_out);
    check_text("the text member kept", first_texts[0], "out 3");
    check_text("the text member replaced", texts_out.s, "out 7");
    check("the number replaced", texts_out.n, 7);

    in_texts[0] = "zero";
    in_texts[1] = "one";
    in_texts[2] = "two";
    inout_texts = in_texts;
    pass_text_array(in_texts, out_texts, inout_texts);
    first_texts = out_texts;
    in_texts[0] = "ZERO";
    pass_text_array(in_texts, out_texts, inout_texts);
    check_text("an output element kept", first_texts[0], "zero.");
    check_text("an output element replaced", out_texts[0], "ZERO.");
    check_text("the highest output element", out_texts[2], "two.");
    check_text("an inout element left alone", inout_texts[1], "one");
    check_text("an inout element replaced", inout_texts[2], "replaced");

    open_in = '{"five", "six", "seven"};
    open_inout = '{"c", "b", "a"};
    pass_open_texts(open_in, open_inout);
    check_text("open element 5", open_inout[5], "a");
    check_text("open element 6", open_inout[6], "six again");
    check_text("open element 7", open_inout[7], "c");

    if (first_failure() !== 0)
      $fatal(1, "the foreign side's check %0d failed", first_failure());
    $display("All checks passed");
  end
endmodule
