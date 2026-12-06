// A constraint may read a character of a string at an index the call chooses
// (LRM 18.4: an index may read random variables as any operand may), and holds
// of the character at the index the answer takes. An index past the string
// reads as 0 (LRM 6.16).
module Top;
  class Spelled;
    string word = "abc";
    rand bit [1:0] k;
    constraint c { word[k] == "b"; }
  endclass

  class Beyond;
    string word = "abc";
    rand bit [2:0] k;
    constraint c { word[k] == 0; }
  endclass

  initial begin
    Spelled spelled;
    Beyond beyond;
    int answered;
    spelled = new;
    beyond = new;
    for (int n = 0; n < 10; n++) begin
      spelled.k = 0;
      answered = spelled.randomize();
      if (answered !== 1) $fatal(1, "a character's call answered %0d", answered);
      if (spelled.k !== 1) $fatal(1, "a character's index is %0d", spelled.k);

      beyond.k = 0;
      answered = beyond.randomize();
      if (answered !== 1) $fatal(1, "a past-end character's call answered %0d", answered);
      if (beyond.k < 3) $fatal(1, "a past-end character's index is %0d", beyond.k);
    end
    $display("All checks passed");
  end
endmodule
