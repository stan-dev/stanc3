// The range 3:N is empty for N = 2.
// Desired outcome: if (3 <= N) guards the vectorized density on y[3:N].
data {
  int<lower=2> N;
  vector[N] y;
}
parameters {
  real mu;
  real<lower=0> sigma;
}
model {
  for (n in 3 : N) {
    target += normal_lpdf(y[n] | mu, sigma);
  }
}
