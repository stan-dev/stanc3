// A density whose arguments do not depend on the loop variable. Every
// iteration adds the same value. The loop becomes one call scaled by the
// number of iterations.
// The product evaluates the density once, so the loop must run at least once.
// The constraint lower=1 on N proves N >= 1.
// Desired outcome: fully vectorized.
//   `target += (N - (1 - 1)) * normal_lpdf(0.5, mu, sigma)`
data {
  int<lower=1> N;
}
parameters {
  real mu;
  real<lower=0> sigma;
}
model {
  for (n in 1 : N) {
    target += normal_lpdf(0.5 | mu, sigma);
  }
}
