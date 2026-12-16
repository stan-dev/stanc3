// Each iteration adds `x[i] ~ std_normal()` and then calls `report_lp()`, a
// user function that prints `target()`. Merging the densities would change the
// value of `target()` that each call prints.
// Desired outcome: left as a loop.
// A call statement to an `_lp` function counts as a read of `target`, the same
// as a call to `target()` inside an expression.
functions {
  void report_lp() {
    print(target());
  }
}
data {
  int<lower=0> N;
  vector[N] x;
}
model {
  for (i in 1 : N) {
    x[i] ~ std_normal();
    report_lp();
  }
}
