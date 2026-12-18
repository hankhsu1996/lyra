// The predefined coverage methods are provided for a covergroup and for each of
// its coverpoints and crosses without being declared in them (LRM 19.8), so a
// bin, a coverpoint, a cross or an argument may take one of their names
// (A.2.11). A called name is the method; any other use of the name is the item
// or the argument.
module Top;
  covergroup items_named(int get_inst_coverage)
      with function sample(int start, int stop);
    stop: coverpoint start {
      bins get_coverage = {1};
      bins start[] = {[2:get_inst_coverage]};
    }
    start: coverpoint stop {
      bins set_inst_name = {0};
      bins sample = {1};
    }
    set_inst_name: cross stop, start;
  endgroup

  real stop_after_one, start_after_one, stop_while_stopped, stop_after_restart;
  real stop_of_the_type;

  initial begin
    static items_named g = new(4);
    g.set_inst_name("named");
    g.set_inst_name.start();
    g.start();

    g.sample(1, 0);
    stop_after_one = g.stop.get_inst_coverage();
    start_after_one = g.start.get_inst_coverage();

    g.stop.stop();
    g.sample(2, 1);
    stop_while_stopped = g.stop.get_inst_coverage();

    g.stop.start();
    g.sample(3, 1);
    stop_after_restart = g.stop.get_inst_coverage();
    stop_of_the_type = items_named::stop::get_coverage();
  end

  final begin
    if (stop_after_one != 25.0)
      $fatal(1, "stop covered %0f after one sample, expected 25", stop_after_one);
    if (start_after_one != 50.0)
      $fatal(1, "start covered %0f after one sample, expected 50", start_after_one);
    if (stop_while_stopped != 25.0)
      $fatal(1, "stop covered %0f while stopped, expected 25", stop_while_stopped);
    if (stop_after_restart != 50.0)
      $fatal(1, "stop covered %0f after restarting, expected 50", stop_after_restart);
    if (stop_of_the_type != 50.0)
      $fatal(1, "the type's stop covered %0f, expected 50", stop_of_the_type);
    $display("All checks passed");
  end
endmodule
