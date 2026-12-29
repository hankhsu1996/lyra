// @rejected:
//
// Dynamic types shall not be used in untagged unions (LRM 7.3.2), and a
// variable of type string is dynamic (LRM 6.16). It is so a level down too,
// where the member is a structure holding the string, so a conforming tool
// rejects this program.
module Top;
  typedef struct {
    string text;
    int length;
  } named_t;
  typedef union {
    int number;
    named_t name;
  } either_t;

  either_t either;

  initial begin
    either.number = 3;
    $display("the program the standard rejects ran with %0d", either.number);
  end
endmodule
