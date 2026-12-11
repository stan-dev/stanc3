// The loop adds `normal_lpdf(w[n] | mu, sigma)` over 1:N, where `w` is a
// transformed data vector declared with size N. The declared size of a data
// or transformed data variable never changes, so partial evaluation knows
// that `w[1:N]` is all of `w`.
// Desired outcome: fully vectorized, with the slice written as `w`.
//   `target += normal_lpdf(w | mu, sigma)`
data {
  int<lower=0> N;
}
transformed data {
  vector[N] w;
  w = rep_vector(1.5, N);
}
parameters {
  real mu;
  real<lower=0> sigma;
}
model {
  for (n in 1 : N) {
    target += normal_lpdf(w[n] | mu, sigma);
  }
}
