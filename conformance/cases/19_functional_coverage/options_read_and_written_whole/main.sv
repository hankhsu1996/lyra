// A covergroup's, a coverpoint's and a cross's `option` and `type_option` are
// structures the standard declares (LRM 19.10), read whole as any aggregate
// is: compared, printed, chosen by a conditional, and copied into a variable
// of their type (LRM 11.2.2). What is read is what the options are then -- the
// defaults the standard gives, what the definition set, what was assigned
// since (LRM 19.7) -- and a copy is an ordinary structure, written member by
// member without touching the options it came from. A cross's type options
// hold nothing only the definition may set, so they are written whole as well,
// by assignment and through a `ref` argument (LRM 13.5.2). A member of the
// type options is written by any procedure, an `always_comb` among them, whose
// implicit list holds what it is written from (LRM 9.2.2.2.1), and read by any
// function a procedure calls.
module Top;
  bit [1:0] a_var, b_var;
  bit pick;

  covergroup cg;
    option.comment = "group";
    type_option.weight = 4;
    a: coverpoint a_var {
      option.auto_bin_max = 2;
      type_option.goal = 90;
    }
    b: coverpoint b_var;
    c: cross a, b {
      option.at_least = 3;
      type_option.comment = "cross";
    }
  endgroup

  cg g1 = new, g2 = new;

  var type(cg::type_option) group_type_options;
  var type(cg::a::type_option) point_type_options;
  var type(cg::c::type_option) cross_type_options;

  task automatic name_the_cross_type(ref type(cg::c::type_option) options);
    options.comment = "named";
  endtask

  int point_weight = 3;
  always_comb cg::b::type_option.weight = point_weight;

  function automatic int group_weight();
    return cg::type_option.weight;
  endfunction

  initial begin
    // Instance options, compared and printed whole.
    if (g1.a.option != g2.a.option)
      $fatal(1, "two instances' coverpoint options differ before any is set");
    if ($sformatf("%p", g1.c.option) != $sformatf("%p", g2.c.option))
      $fatal(1, "two instances' cross options print differently");
    g2.option.name = g1.option.name;
    if (g1.option != g2.option)
      $fatal(1, "two instances given one name have different options");
    g2.option.weight = 5;
    if (g1.option == g2.option)
      $fatal(1, "an instance's weight set apart did not change its options");
    pick = 1;
    if ((pick ? g2.option : g1.option) != g2.option)
      $fatal(1, "the conditional chose the options it was not asked for");
    g1.b.option.goal = 50;
    if (g1.b.option == g2.b.option)
      $fatal(1, "a coverpoint's goal set apart did not change its options");

    // Type options, copied and read member by member.
    group_type_options = cg::type_option;
    if (group_type_options.weight != 4 || group_type_options.goal != 100 ||
        group_type_options.comment != "" || group_type_options.strobe != 0 ||
        group_type_options.merge_instances != 0 ||
        group_type_options.distribute_first != 0 ||
        group_type_options.real_interval != 1.0)
      $fatal(1, "the covergroup's type options read %p", group_type_options);
    if (group_weight() != 4)
      $fatal(1, "a function read the covergroup's weight as %0d",
             group_weight());
    point_type_options = cg::a::type_option;
    if (point_type_options.weight != 1 || point_type_options.goal != 90 ||
        point_type_options.comment != "" ||
        point_type_options.real_interval != 1.0)
      $fatal(1, "a coverpoint's type options read %p", point_type_options);
    if (g1.a.type_option != cg::a::type_option)
      $fatal(1, "a coverpoint's type options differ through an instance");

    // A copy is a structure of its own.
    point_type_options.real_interval = 0.5;
    if (cg::a::type_option.real_interval != 1.0)
      $fatal(1, "writing a copy changed the options it came from");

    // A cross's type options, written whole.
    cross_type_options = cg::c::type_option;
    if (cross_type_options.weight != 1 || cross_type_options.goal != 100 ||
        cross_type_options.comment != "cross")
      $fatal(1, "a cross's type options read %p", cross_type_options);
    cross_type_options.weight = 7;
    cg::c::type_option = cross_type_options;
    if (cg::c::type_option.weight != 7 || cg::c::type_option.comment != "cross")
      $fatal(1, "a cross's type options written whole read %p",
             cg::c::type_option);
    name_the_cross_type(cg::c::type_option);
    if (g2.c.type_option.comment != "named" || g2.c.type_option.weight != 7)
      $fatal(1, "a cross's type options written through a ref read %p",
             g2.c.type_option);

    // A member written by an `always_comb`, again when what it reads changes.
    #1;
    if (cg::b::type_option.weight != 3)
      $fatal(1, "a coverpoint's weight written by an always_comb read %0d",
             cg::b::type_option.weight);
    point_weight = 6;
    #1;
    if (cg::b::type_option.weight != 6)
      $fatal(1, "a coverpoint's weight written by an always_comb read %0d",
             cg::b::type_option.weight);

    $display("All checks passed");
  end
endmodule
