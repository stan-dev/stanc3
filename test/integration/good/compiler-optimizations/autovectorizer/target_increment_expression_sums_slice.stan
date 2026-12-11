// Each iteration adds `-0.5 * square(y[n] - mu)` to target. The increment is
// not a density call, so the summed form is `sum` of the widened expression.
// Desired outcome: fully vectorized.
//   `target += sum(-0.5 * square(y[1:N] - mu))`
data {
  int<lower=0> N;
  vector[N] y;
}
parameters {
  real mu;
}
model {
  for (n in 1 : N) {
    target += -0.5 * square(y[n] - mu);
  }
}
