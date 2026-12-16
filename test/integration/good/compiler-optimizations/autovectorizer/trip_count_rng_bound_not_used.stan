// M and N are checked against separate draws of poisson_rng(5).
// Desired outcome: guard the vectorized increment with if (N >= M).
// The guard uses the variables and never repeats either random draw.
transformed data {
  int<upper=poisson_rng(5)> M = 0;
  int<lower=poisson_rng(5)> N = 20;
}
parameters {
  real alpha;
}
model {
  int count = 0;
  for (n in M : N) {
    count += 1;
  }
  target += count * alpha;
}
