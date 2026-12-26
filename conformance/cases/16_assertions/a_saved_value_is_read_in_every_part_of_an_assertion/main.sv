// What a procedural assertion saves where it is reached is a constant of the
// attempt (LRM 16.14.6.1), so each attempt reads its own: at the first tick and
// at any later one, in an operand evaluated beside another, in a call a match
// makes (LRM 16.11), in what a repetition or an until waits for, in a disable
// condition (LRM 16.12), in an abort condition (LRM 16.12.14) and in both arms
// of the action block. The loop saves its index, a string, a wide packed
// value and a constant cast of a static variable, all of which say
// which iteration they are of. Every attempt has its answer before the run
// ends, and what each is to come to is worked out from the data alone.
module Top;
  localparam int kTicks = 40;
  localparam int kStarts = 30;
  localparam int kForms = 11;

  logic clk = 0;
  int n = 0;
  logic [3:0] data[kTicks];
  logic [3:0] v;
  assign v = data[n];
  logic [3:0] stop[kTicks];
  logic [3:0] stops;
  assign stops = stop[n];

  int passes[kForms][4];
  int fails[kForms][4];
  int calls[4];
  int held;

  function automatic string name_of(int i);
    return i % 2 == 0 ? {"even ", "of a name longer than the other is ", "0"}
                      : "odd";
  endfunction

  function automatic void called(int i);
    calls[i]++;
  endfunction

  initial begin
    foreach (data[k]) begin
      data[k] = 4'(k * 7 + k / 3);
      stop[k] = 4'((k * 5 + 3) / 4) & 4'((k * 3) / 2);
    end
  end

  always @(posedge clk) begin
    if (n < kStarts) begin
      for (int i = 0; i < 4; i++) begin
        automatic string name = name_of(i);
        automatic logic [299:0] wide = 300'(4'b0001 << i) << 200;
        held = i;
        p_first: assert property (v[i] ##1 v[0]) passes[0][i]++;
          else fails[0][i]++;
        p_later: assert property (v[0] |=> ##1 v[i]) passes[1][i]++;
          else fails[1][i]++;
        p_beside: assert property (
          (v[1] |=> v[i]) and (##[1:2] v[i] or ##2 v[3]))
          passes[2][i]++;
          else fails[2][i]++;
        p_nested: assert property (v[0] |=> (v[i] |=> v[i]) or v[2])
          passes[3][i]++;
          else fails[3][i]++;
        p_call: cover property ((v[i], called(i)) ##1 v[i]) passes[4][i]++;
        p_until: assert property (nexttime (v[0] until_with v[i]))
          passes[5][i]++;
          else fails[5][i]++;
        p_disable: assert property (disable iff (stops[i])
          v[0] ##1 v[1] ##1 v[2])
          passes[6][i]++;
          else fails[6][i]++;
        p_abort: assert property (sync_accept_on (stops[i])
          ##1 v[1] ##1 v[2])
          passes[7][i]++;
          else fails[7][i]++;
        p_string: assert property (v[0] |=> name == "odd" || v[1])
          passes[8][const'(held)]++;
          else fails[8][const'(held)]++;
        p_wide: assert property (v[1] |=> (v & wide[200 +: 4]) != 0)
          passes[9][$clog2(wide[200 +: 4])]++;
          else fails[9][$clog2(wide[200 +: 4])]++;
        p_cast: assert property (1 |=> v[const'(held)])
          passes[10][i]++;
          else fails[10][i]++;
      end
    end
    n <= n + 1;
  end

  // What the attempt of `form` begun at the tick `k` for `i` comes to: 1 a
  // pass, 0 a fail, -1 neither.
  function automatic int answer(int form, int k, int i);
    logic [3:0] d0 = data[k];
    logic [3:0] d1 = data[k + 1];
    logic [3:0] d2 = data[k + 2];
    case (form)
      0: return int'(d0[i] && d1[0]);
      1: return int'(!d0[0] || d2[i]);
      2: return int'((!d0[1] || d1[i]) && (d1[i] || d2[i] || d2[3]));
      3: return int'(!d0[0] || !d1[i] || d2[i] || d1[2]);
      4: return d0[i] && d1[i] ? 1 : -1;
      5: begin
        for (int t = k + 1; t < kTicks - 1; t++) begin
          if (!data[t][0]) return 0;
          if (data[t][i]) return 1;
        end
        return -1;
      end
      // The disable condition is read as it stands once the assignments of the
      // tick are made (LRM 16.12), and those have moved on to the next value.
      6: begin
        for (int t = 0; t < 3; t++) begin
          if (stop[k + t + 1][i]) return -1;
          if (!data[k + t][t]) return 0;
        end
        return 1;
      end
      7: begin
        if (stop[k][i]) return 1;
        if (stop[k + 1][i]) return 1;
        if (!d1[1]) return 0;
        return int'(stop[k + 2][i] || d2[2]);
      end
      8: return int'(!d0[0] || i % 2 == 1 || d1[1]);
      9: return int'(!d0[1] || d1[i]);
      default: return int'(d1[i]);
    endcase
  endfunction

  initial begin
    repeat (kTicks - 1) begin
      #5 clk = 1;
      #5 clk = 0;
    end
    #1 check();
  end

  task automatic check();
    for (int i = 0; i < 4; i++) begin
      int called_for = 0;
      for (int k = 0; k < kStarts; k++) called_for += int'(data[k][i]);
      if (calls[i] != called_for)
        $fatal(1, "%0d calls for i=%0d, expected %0d", calls[i], i, called_for);
      for (int form = 0; form < kForms; form++) begin
        int pass = 0;
        int fail = 0;
        for (int k = 0; k < kStarts; k++) begin
          case (answer(form, k, i))
            1: pass++;
            0: fail++;
            default: ;
          endcase
        end
        if (passes[form][i] != pass || fails[form][i] != fail)
          $fatal(1, "form %0d for i=%0d: %0d pass and %0d fail, expected %0d %0d",
                 form, i, passes[form][i], fails[form][i], pass, fail);
      end
    end
    $display("All checks passed");
    $finish;
  endtask
endmodule
