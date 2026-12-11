// A profile block writes `v[n]` and the next statement reads `v[n]` in a
// density. Both accesses select element n in iteration n, so the dependence
// stays within one iteration and both statements widen in source order.
// Desired outcome: fully vectorized.
//   `profile("mu") { v[1:N] = x[1:N] + 1; }` then
//   `target += normal_lpdf(y[1:N] | v[1:N], sigma)`
data {
  int<lower=0> N;
  vector[N] x;
  vector[N] y;
}
parameters {
  real<lower=0> sigma;
}
model {
  vector[N] v;
  for (n in 1 : N) {
    profile("mu") {
      v[n] = x[n] + 1;
    }
    target += normal_lpdf(y[n] | v[n], sigma);
  }
}
