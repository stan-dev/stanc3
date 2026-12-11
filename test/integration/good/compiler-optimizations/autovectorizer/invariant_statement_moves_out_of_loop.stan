// An outer loop over i whose body is an inner loop `mu[n] = 2 * x[n]` that
// does not use i. The inner loop becomes `mu[1:N] = 2 * x[1:N]`, which gives
// the same mu in every iteration of the outer loop. The constraint lower=1 on
// N proves the outer loop runs at least once, so running the statement once
// in front of the outer loop gives the same mu.
// Desired outcome: fully vectorized, `mu[1:N] = 2 * x[1:N]` and no loop.
data {
  int<lower=1> N;
  vector[N] x;
}
model {
  vector[N] mu;
  for (i in 1 : N) {
    for (n in 1 : N) {
      mu[n] = 2 * x[n];
    }
  }
  target += normal_lpdf(mu | 0, 1);
}
