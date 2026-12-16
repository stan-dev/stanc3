// The loop bounds are function arguments. For the call below, lo = 5 and
// hi = 1, so the function returns 0 without evaluating the density.
// Desired outcome: guard the scaled density with if (hi >= lo).
functions {
  real repeated_normal_lpdf(real y, real mu, int lo, int hi) {
    real lp = 0;
    for (n in lo : hi) {
      lp += normal_lpdf(y | mu, 1);
    }
    return lp;
  }
}
parameters {
  real mu;
}
model {
  target += repeated_normal_lpdf(0 | mu, 5, 1);
  mu ~ normal(0, 1);
}
