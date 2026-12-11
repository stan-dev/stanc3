// A user-defined density accumulates the same density over lo:hi, where lo
// and hi are function arguments. Function arguments carry no constraints, and
// the model block calls the function with lo = 5 and hi = 1, so the loop runs
// zero times and the function returns 0.
// The trip count upper - (lower - 1) is hi - (lo - 1) = -3. A hoisted
// `lp += (hi - (lo - 1)) * normal_lpdf(y | mu, 1)` makes lp three times the
// negative density, and the model compiles to the wrong log density.
// Desired outcome: left as a loop. The count times the increment is only
// correct when upper >= lower - 1 is proved, and nothing in the function
// proves hi >= lo - 1.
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
