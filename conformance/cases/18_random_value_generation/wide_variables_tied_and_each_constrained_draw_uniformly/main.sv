// A call draws every combination of values its constraints allow equally
// often (LRM 18.5.9) where one constraint ties two wide variables together and
// others constrain each of the two. The tie is written in the ways a program
// writes one: a variable equal to another, in one object and across two; to
// another plus one; to another with or without one added, as a bit says; to
// another with its halves exchanged; to the product of two others, alone, less
// one, under a second equality, and through a bit that holds a third variable;
// and two variables that share no set bit. Each class allows far more
// combinations than a call could list, and the draws are counted by a bit whose
// share of them is known, within about six standard deviations, but for the
// class of the second equality, whose draws are only held to its constraints.
module Top;
  localparam bit [47:0] Middle = 48'h1234_5678_9abc;
  localparam bit [47:0] Chosen = 48'h0000_0000_1230;

  // Where sel is 1 the whole combination is fixed, so nearly every draw has
  // sel 0 and any value of a, in every class that has sel but Apart.
  class Equal;
    rand bit [47:0] a, b;
    rand bit above, sel;
    constraint tie { b == a; }
    constraint on_b { sel -> (b == Chosen); }
    constraint on_a { above == (a > Middle); }
  endclass

  // One control bit stands in the constraints of both variables.
  class SharedControl;
    rand bit [47:0] a, b;
    rand bit above;
    constraint tie { b == a; }
    constraint on_b { above -> (b != 48'hffff_0000_0000); }
    constraint on_a { above == (a > Middle); }
  endclass

  class Inner;
    rand bit [47:0] b;
    rand bit sel;
    constraint on_b { sel -> (b == Chosen); }
  endclass

  class Outer;
    rand bit [47:0] a;
    rand bit above;
    rand Inner inner = new;
    constraint tie { inner.b == a; }
    constraint on_a { above == (a > Middle); }
  endclass

  class Next;
    rand bit [47:0] a, b;
    rand bit above, sel;
    constraint tie { b == a + 1; }
    constraint on_b { sel -> (b == Chosen); }
    constraint on_a { above == (a > Middle); }
  endclass

  class Exchanged;
    rand bit [47:0] a, b;
    rand bit above, sel;
    constraint tie { b == {a[23:0], a[47:24]}; }
    constraint on_b { sel -> (b == Chosen); }
    constraint on_a { above == (a > Middle); }
  endclass

  // Neither variable is computed from the other: each pair of bits is one of
  // three, so the top bit of a is set in a third of the combinations.
  class Apart;
    rand bit [47:0] a, b;
    rand bit above, sel;
    constraint tie { (a & b) == 0; }
    constraint on_b { sel -> (b == Chosen); }
    constraint on_a { above == (a > Middle); }
  endclass

  // Each constraint of b reads four of its bits. Of the 2**48 values of b,
  // those up to Middle all stay, and of those above it the ones no digit of
  // which is f, about 119.8 million million beside 20.0, so above is 1 in 857 of
  // a thousand combinations.
  class Sliced;
    rand bit [47:0] a, b;
    rand bit above, plus;
    int part[12];
    constraint tie { plus -> (b == a + 1); !plus -> (b == a); }
    constraint on_b { foreach (part[i]) above -> (b[4*i +: 4] != 4'hf); }
    constraint on_a { above == (a > Middle); }
  endclass

  // Every a goes with every b.
  class Product;
    rand bit [31:0] a, b, c;
    constraint tie { a * b == c; }
  endclass

  class LessOne;
    rand bit [31:0] a, b, c;
    constraint tie { a * b == c + 1; }
  endclass

  // c is given by the first constraint, and the second says each bit set in it
  // is set in x, y or z.
  class Covered;
    rand bit [31:0] a, b, c, x, y, z;
    constraint cover_it { c == (c & (x | y | z)); }
    constraint tie { c == a * b; }
  endclass

  // The top bit of a product of two free variables is set as often as not. It
  // leaves x one value where it is set and three where it is not, so it is set
  // in a quarter of the combinations.
  class Guarding;
    rand bit [31:0] a, b, x;
    rand bit past;
    constraint tie { past == ((a * b) > 32'h7fff_ffff); }
    constraint on_x { past -> (x == 5); !past -> (x inside {[5:7]}); }
  endclass

  function automatic bit near(int count, int n, int part, int whole);
    real p = real'(part) / whole;
    real mean = n * p;
    real margin = 6.0 * $sqrt(n * p * (1.0 - p));
    return count >= mean - margin && count <= mean + margin;
  endfunction

  int calls;
  int failures;
  int equal_top, shared_top, outer_top, next_top, exchanged_top, apart_top;
  int sliced_above;
  int product_a_top, product_b_low;
  int less_one_a_top, less_one_b_low;
  int guarding_past;

  initial begin
    Equal equal;
    SharedControl shared_control;
    Outer outer;
    Next next;
    Exchanged exchanged;
    Apart apart;
    Sliced sliced;
    Product product;
    LessOne less_one;
    Covered covered;
    Guarding guarding;
    equal = new;
    shared_control = new;
    outer = new;
    next = new;
    exchanged = new;
    apart = new;
    sliced = new;
    product = new;
    less_one = new;
    covered = new;
    guarding = new;
    for (int n = 0; n < 1000; n++) begin
      calls += equal.randomize();
      if (equal.b !== equal.a || equal.above !== (equal.a > Middle)
          || (equal.sel && equal.b !== Chosen))
        failures++;
      equal_top += int'(equal.a[47]);

      calls += shared_control.randomize();
      if (shared_control.b !== shared_control.a
          || shared_control.above !== (shared_control.a > Middle)
          || (shared_control.above && shared_control.b === 48'hffff_0000_0000))
        failures++;
      shared_top += int'(shared_control.a[47]);

      calls += outer.randomize();
      if (outer.inner.b !== outer.a || outer.above !== (outer.a > Middle)
          || (outer.inner.sel && outer.inner.b !== Chosen))
        failures++;
      outer_top += int'(outer.a[47]);

      calls += next.randomize();
      if (next.b !== next.a + 48'd1 || next.above !== (next.a > Middle)
          || (next.sel && next.b !== Chosen))
        failures++;
      next_top += int'(next.a[47]);

      calls += exchanged.randomize();
      if (exchanged.b !== {exchanged.a[23:0], exchanged.a[47:24]}
          || exchanged.above !== (exchanged.a > Middle)
          || (exchanged.sel && exchanged.b !== Chosen))
        failures++;
      exchanged_top += int'(exchanged.a[47]);

      calls += apart.randomize();
      if ((apart.a & apart.b) !== 48'd0 || apart.above !== (apart.a > Middle)
          || (apart.sel && apart.b !== Chosen))
        failures++;
      apart_top += int'(apart.a[47]);

      calls += product.randomize();
      if (product.c !== product.a * product.b) failures++;
      product_a_top += int'(product.a[31]);
      product_b_low += int'(product.b[0]);

      calls += less_one.randomize();
      if (less_one.c + 32'd1 !== less_one.a * less_one.b) failures++;
      less_one_a_top += int'(less_one.a[31]);
      less_one_b_low += int'(less_one.b[0]);

      calls += covered.randomize();
      if (covered.c !== covered.a * covered.b
          || (covered.c & ~(covered.x | covered.y | covered.z)) !== 32'd0)
        failures++;

      calls += guarding.randomize();
      if (guarding.past !== ((guarding.a * guarding.b) > 32'h7fff_ffff)
          || guarding.x < 5 || guarding.x > (guarding.past ? 5 : 7))
        failures++;
      guarding_past += int'(guarding.past);

      calls += sliced.randomize();
      if (sliced.b !== sliced.a + 48'(sliced.plus)
          || sliced.above !== (sliced.a > Middle))
        failures++;
      if (sliced.above) begin
        for (int i = 0; i < 12; i++) if (sliced.b[4*i +: 4] === 4'hf) failures++;
      end
      sliced_above += int'(sliced.above);
    end
  end

  final begin
    if (calls !== 11000) $fatal(1, "%0d of 11000 calls succeeded", calls);
    if (failures !== 0) $fatal(1, "%0d draws broke their constraints", failures);
    if (!near(equal_top, 1000, 1, 2)) $fatal(1, "equal: %0d of 1000", equal_top);
    if (!near(shared_top, 1000, 1, 2)) $fatal(1, "shared control: %0d of 1000", shared_top);
    if (!near(outer_top, 1000, 1, 2)) $fatal(1, "two objects: %0d of 1000", outer_top);
    if (!near(next_top, 1000, 1, 2)) $fatal(1, "plus one: %0d of 1000", next_top);
    if (!near(exchanged_top, 1000, 1, 2)) $fatal(1, "exchanged: %0d of 1000", exchanged_top);
    if (!near(apart_top, 1000, 1, 3)) $fatal(1, "apart: %0d of 1000", apart_top);
    if (!near(sliced_above, 1000, 857, 1000))
      $fatal(1, "sliced: %0d of 1000", sliced_above);
    if (!near(product_a_top, 1000, 1, 2)) $fatal(1, "product a: %0d of 1000", product_a_top);
    if (!near(product_b_low, 1000, 1, 2)) $fatal(1, "product b: %0d of 1000", product_b_low);
    if (!near(less_one_a_top, 1000, 1, 2))
      $fatal(1, "less one a: %0d of 1000", less_one_a_top);
    if (!near(less_one_b_low, 1000, 1, 2))
      $fatal(1, "less one b: %0d of 1000", less_one_b_low);
    if (!near(guarding_past, 1000, 1, 4))
      $fatal(1, "guarding: %0d of 1000", guarding_past);
    $display("All checks passed");
  end
endmodule
