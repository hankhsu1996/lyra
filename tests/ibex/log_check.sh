#!/bin/sh
# Judges a finished run of Ibex's `hello_test`, which ends by no check of its
# own: the core wrote through the simulator's control device exactly what the C
# source prints. That is a greeting and two numbers, then a line for each of the
# five timer interrupts it waits for. Run from the directory the run started in.
diff - ibex_simple_system.log <<'EOF'
Hello simple system
DEADBEEF
BAADF00D
Tick!
Tock!
Tick!
Tock!
Tick!
EOF
