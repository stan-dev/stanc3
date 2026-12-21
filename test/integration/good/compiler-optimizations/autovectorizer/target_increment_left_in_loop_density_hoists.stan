// The first statement adds a `log_mix` term to `target`, which has no vector
// form, so the statement stays in the loop. The density in the second statement
// also adds to `target`. Increments of `target` commute, so the density moves
// in front of the loop.
// Desired outcome: partially vectorized.
//   `target += normal_lupdf(y | mu, sigma)` then
//   `for (n in 1:N) target += log_mix(0.5, x[n], mu);`
data {
  int<lower=1> N;
  vector[N] x;
  vector[N] y;
}
parameters {
  real mu;
  real<lower=0> sigma;
}
model {
  for (n in 1 : N) {
    target += log_mix(0.5, x[n], mu);
    y[n] ~ normal(mu, sigma);
  }
}
