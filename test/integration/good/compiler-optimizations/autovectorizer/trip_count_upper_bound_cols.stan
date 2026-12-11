// The loop runs over 1:cols(x). No constraint mentions `cols(x)`, but a
// column count is at least 0. That proves cols(x) >= 1 - 1.
// Desired outcome: fully vectorized.
//   `target += normal_lpdf(x[1, 1:cols(x)] | mu, sigma)`
data {
  int<lower=0> K;
  matrix[2, K] x;
}
parameters {
  real mu;
  real<lower=0> sigma;
}
model {
  for (k in 1 : cols(x)) {
    target += normal_lpdf(x[1, k] | mu, sigma);
  }
}
