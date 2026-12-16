// Every iteration adds the same density. The guard also applies when
// the data constrain N to be positive.
// Desired outcome: if (1 <= N) { target += N * normal_lpdf(0.5 | mu, sigma); }
data {
  int<lower=1> N;
}
parameters {
  real mu;
  real<lower=0> sigma;
}
model {
  for (n in 1 : N) {
    target += normal_lpdf(0.5 | mu, sigma);
  }
}
