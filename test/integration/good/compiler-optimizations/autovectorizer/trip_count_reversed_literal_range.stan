// The loop over 3:1 runs zero times. Multiplying by 1 - (3 - 1) without a
// guard would subtract the density from target.
// Desired outcome: partial evaluation folds the guard to if (0).
parameters {
  real mu;
}
model {
  for (n in 3 : 1) {
    target += normal_lpdf(0 | mu, 1);
  }
  mu ~ normal(0, 1);
}
