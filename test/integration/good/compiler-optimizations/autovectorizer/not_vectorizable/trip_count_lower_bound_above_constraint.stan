// An integer counter incremented over 3:N, where the data constraint on N is
// lower=0. N = 0 and N = 1 satisfy the constraint, and the loop then runs
// zero times, so count stays 0.
// The trip count upper - (lower - 1) is N - 2, which is -2 or -1 for those N.
// A hoisted `count += (N - (3 - 1)) * 1` makes count negative, and the model
// compiles to the wrong log density.
// The constraint on N does not prove N >= 2. With `int<lower=3> N` the loop
// runs at least once, and `count = fma((N - 2), 1, count)` is correct.
// Desired outcome: left as a loop. The count times the increment is only
// correct when upper >= lower - 1 is proved.
data {
  int<lower=0> N;
}
parameters {
  real alpha;
}
model {
  int count = 0;
  for (n in 3 : N) {
    count += 1;
  }
  target += count * alpha;
  alpha ~ normal(0, 1);
}
