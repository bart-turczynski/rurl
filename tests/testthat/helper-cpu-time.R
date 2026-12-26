# The processor seconds of this R process that `expr` takes. A limit on a
# function that must be linear reads these and not the clock: a busy machine
# stretches the clock, and a test that compares it fails there without a fault
# in the code.
cpu_seconds <- function(expr) {
  sum(system.time(expr)[c("user.self", "sys.self")])
}
