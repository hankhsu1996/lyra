// %m reads nothing of the input and stores the hierarchical name of the scope
// the call is written in, as %m writes it: the design element, subroutine or
// named block (LRM 21.3.4.3, 21.2.1.5). The conversions after it read the
// input where it stood, and $fscanf names its scope as $sscanf does.
module Top;
  string module_path;
  int after_path;

  string block_path;

  string file_path;
  int in_file;
  int fd;

  Leaf leaf ();

  initial begin
    void'($sscanf("42", "%m %d", module_path, after_path));
    begin : named
      void'($sscanf("unread", "%m", block_path));
    end
    fd = $fopen("path.txt", "w");
    $fwrite(fd, "7");
    $fclose(fd);
    fd = $fopen("path.txt", "r");
    void'($fscanf(fd, "%d%m", in_file, file_path));
    $fclose(fd);
    leaf.name_it();
  end

  final begin
    if (module_path != "Top" || after_path !== 42)
      $fatal(1, "%%m then %%d in the module read '%s' and %0d", module_path,
             after_path);
    if (block_path != "Top.named")
      $fatal(1, "%%m in a named block read '%s'", block_path);
    if (in_file !== 7 || file_path != "Top")
      $fatal(1, "$fscanf %%d then %%m read %0d and '%s'", in_file, file_path);
    if (leaf.path != "Top.leaf.name_it")
      $fatal(1, "%%m in a task of an instance read '%s'", leaf.path);
    $display("All checks passed");
  end
endmodule

module Leaf;
  string path;

  task name_it;
    void'($sscanf("unread", "%m", path));
  endtask
endmodule
