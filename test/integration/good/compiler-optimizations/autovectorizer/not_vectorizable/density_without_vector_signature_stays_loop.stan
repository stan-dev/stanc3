// Each iteration adds `hypergeometric_lpmf(successes[k] | draws, good, bad)`.
// Every argument widens, but `hypergeometric_lpmf` has no signature that
// takes an integer array as the outcome.
// Desired outcome: left as a loop.
data {
  int<lower=0> K;
  array[K] int<lower=0> successes;
  int<lower=0> draws;
  int<lower=0> good;
  int<lower=0> bad;
}
parameters {
  real mu;
}
model {
  for (k in 1 : K) {
    target += hypergeometric_lpmf(successes[k] | draws, good, bad);
  }
  mu ~ normal(0, 1);
}
