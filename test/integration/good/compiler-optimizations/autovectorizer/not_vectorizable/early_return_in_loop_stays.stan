// A density added to target in a loop that can return from the function in
// any iteration. The loop adds the density only for the elements up to the
// first y[n] > 3, so a hoisted `target += normal_lpdf(y[1:rows(y)] | mu, 1)`
// would add the density of every element.
// Desired outcome: left as a loop. A `return` ends the loop early, like a
// `break`, so no statement after the `return` moves and nothing in the loop
// is summed over every iteration.
functions {
  real f_lp(vector y, real mu) {
    for (n in 1 : rows(y)) {
      target += normal_lpdf(y[n] | mu, 1);
      if (y[n] > 3) {
        return 0;
      }
    }
    return 1;
  }
}
data {
  int<lower=1> N;
  vector[N] y;
}
parameters {
  real mu;
}
model {
  real r = f_lp(y, mu);
}
