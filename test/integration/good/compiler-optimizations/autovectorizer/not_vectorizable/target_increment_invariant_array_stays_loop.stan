// The loop adds the real array `a` to target on every iteration. `a` does
// not use the loop variable, so the summed form would be the trip count times
// `a`. Stan has no `int * array[] real`, so `(N - (1 - 1)) * a` does not
// typecheck.
// Desired outcome: left as a loop.
data {
  int<lower=1> N;
  array[3] real a;
}
parameters {
  real mu;
}
model {
  for (n in 1 : N) {
    target += a;
  }
  mu ~ normal(0, 1);
}
