// A density whose arguments do not depend on the loop variable, added over
// 1:N with the data constraint lower=0. N = 0 satisfies the constraint, and
// the loop then runs zero times and never evaluates the density.
// The trip count N - (1 - 1) is 0, so the count is right. But a hoisted
// `target += (N - (1 - 1)) * normal_lpdf(0.5 | mu, sigma)` still evaluates
// the density once. With N = 0 and sigma = -1 the density rejects sigma
// where the loop would not, and an infinite density gives 0 * inf = NaN.
// The count times the increment moves in front of the loop under a test that
// the loop runs at least once, so the density is evaluated only when the loop
// would evaluate it.
// Desired outcome: fully vectorized,
//   `if (1 <= N) { target += (N - (1 - 1)) * normal_lpdf(0.5 | mu, sigma); }`
//   and no loop.
data {
  int<lower=0> N;
  real sigma;
}
parameters {
  real mu;
}
model {
  for (n in 1 : N) {
    target += normal_lpdf(0.5 | mu, sigma);
  }
  mu ~ normal(0, 1);
}
