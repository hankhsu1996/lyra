// Declarations at the compilation-unit level, included by two files. Each file
// that includes them declares them again, in its own compilation-unit scope.
int calls = 0;

function automatic void count();
  calls++;
endfunction
