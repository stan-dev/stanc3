// A triangular loop nest: the inner loop runs over 1:i, where i is the outer
// loop variable. No constraint mentions i, but inside the outer loop over
// 1:N, i is at least 1. That proves i >= 1 - 1 for the inner loop.
// Desired outcome: partially vectorized. The inner loop becomes
// `running += sum(x[1:i])`. The outer loop stays, because `running` is a
// local of the outer loop body.
data {
  int<lower=0> N;
  vector[N] x;
}
parameters {
  real mu;
}
model {
  vector[N] partial;
  for (i in 1 : N) {
    real running = 0;
    for (j in 1 : i) {
      running += x[j];
    }
    partial[i] = running;
  }
  target += normal_lpdf(partial | mu, 1);
}
