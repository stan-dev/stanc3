// A real accumulator `s` incremented by `w`, which does not use the loop
// variable, over 1:N with the data constraint lower=0. The summed form is
// the trip count times `w`. The bounds do not prove the loop runs at least
// once, so the summed update moves in front of the loop under a test that
// the loop runs at least once.
// Desired outcome: fully vectorized,
//   `if (1 <= N) { s += (N - (1 - 1)) * w; }` and no loop.
data {
  int<lower=0> N;
  real w;
}
parameters {
  real mu;
}
model {
  real s = 0;
  for (n in 1 : N) {
    s += w;
  }
  mu ~ normal(s, 1);
}
