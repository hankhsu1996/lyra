// @includes: assignment_pattern.sv
//
// The assignment pattern conversion prints an associative array as its
// entries, each under the index it is stored at (LRM 21.2.1.6). An array
// declared with a wildcard index type holds entries the same way, ordered
// numerically by the index, which is unsigned whatever expression gave it and
// is as wide as its value needs (LRM 7.8.1).
//
// A type reached through another is the same question, because a structure
// prints each of its members under the name it declares for it, and an array
// each of its entries. The spelling of the pattern is the tool's, so each text
// is held to being one of the legal spellings of the value written here in
// full.
module Top;
  import assignment_pattern::Spells;

  typedef struct {
    int holds [*];
    int weight;
  } Wrapper;

  int     bare [*];
  Wrapper wrapped;
  int     nested [string][*];
  string  words [*];
  int     empty [*];
  int     wide [*];

  string bare_text;
  string wrapped_text;
  string nested_text;
  string words_text;
  string empty_text;
  string wide_text;
  string computed_text;
  string format = "%p";
  byte signed below = -8'sd1;

  initial begin
    bare[300] = 7;
    bare[8'd5] = 100;
    bare[0] = 3;

    wrapped.weight = 2;
    wrapped.holds[1] = 10;

    nested["a"][2] = 20;
    nested["b"][4] = 40;

    words[9] = "nine";
    words[below] = "below";

    wide[80'd18446744073709551616] = 1;
    wide[64'd18446744073709551615] = 2;

    bare_text = $sformatf("%p", bare);
    wrapped_text = $sformatf("%p", wrapped);
    nested_text = $sformatf("%p", nested);
    words_text = $sformatf("%p", words);
    empty_text = $sformatf("%p", empty);
    wide_text = $sformatf("%p", wide);
    computed_text = $sformatf(format, wrapped);
  end

  final begin
    if (!Spells(bare_text, "'{0:3, 5:100, 300:7}"))
      $fatal(1, "bare_text was %s, expected '{0:3, 5:100, 300:7}", bare_text);
    if (!Spells(wrapped_text, "'{holds:'{1:10}, weight:2}"))
      $fatal(1, "wrapped_text was %s, expected '{holds:'{1:10}, weight:2}",
             wrapped_text);
    if (!Spells(nested_text, "'{\"a\":'{2:20}, \"b\":'{4:40}}"))
      $fatal(1, "nested_text was %s", nested_text);
    if (!Spells(words_text, "'{9:\"nine\", 255:\"below\"}"))
      $fatal(1, "words_text was %s", words_text);
    if (!Spells(empty_text, "'{}"))
      $fatal(1, "empty_text was %s, expected '{}", empty_text);
    if (!Spells(wide_text,
                "'{18446744073709551615:2, 18446744073709551616:1}"))
      $fatal(1, "wide_text was %s", wide_text);
    if (!Spells(computed_text, "'{holds:'{1:10}, weight:2}"))
      $fatal(1, "computed_text was %s", computed_text);
    $display("All checks passed");
  end
endmodule
