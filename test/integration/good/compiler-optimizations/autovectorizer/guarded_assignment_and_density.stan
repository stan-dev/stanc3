// No constraint relates first to N. When first > N the loop skips both
// statements, even if sigma would be invalid for the density.
// Desired outcome: one if (N >= first) around the slice assignment and
// the density, in that order.
data {
  int<lower=0> N;
  int<lower=1> first;
  vector[N] x;
  real sigma;
}
parameters {
  real alpha;
}
model {
  vector[N] mu = rep_vector(0, N);
  for (n in first:N) {
    mu[n] = alpha + x[n];
    target += normal_lpdf(x[n] | mu[n], sigma);
  }
}
