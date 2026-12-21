// A matrix with zero columns gives an empty range.
// Desired outcome: if (1 <= cols(x)) guards the vectorized density on
// x[1, 1:cols(x)].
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
