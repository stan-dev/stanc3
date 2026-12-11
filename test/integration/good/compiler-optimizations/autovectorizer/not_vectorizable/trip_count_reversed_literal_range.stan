// A loop over the literal range 3:1 adds the same density in each iteration.
// A Stan loop whose upper bound is below its lower bound runs zero times, so
// the loop adds nothing to target.
// The trip count upper - (lower - 1) is 1 - 2 = -1. A hoisted
// `target += (1 - (3 - 1)) * normal_lpdf(0 | mu, 1)` subtracts the density
// once instead of adding nothing, and the model compiles to the wrong log
// density.
// Desired outcome: left as a loop. The count times the increment is only
// correct when upper >= lower - 1 is proved.
parameters {
  real mu;
}
model {
  for (n in 3 : 1) {
    target += normal_lpdf(0 | mu, 1);
  }
  mu ~ normal(0, 1);
}
