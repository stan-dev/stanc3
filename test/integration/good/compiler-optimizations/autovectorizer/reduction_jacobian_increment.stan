// A transformed parameters loop assigns `x[n] = exp(z[n])` and adds `z[n]` to
// the Jacobian term. `jacobian += e` is an increment of the same accumulator
// as `target += e`, so the increments can become one vector statement.
// Desired outcome: fully vectorized.
//   `x[1:N] = exp(z[1:N])` then `jacobian += sum(z[1:N])`
data {
  int<lower=0> N;
}
parameters {
  vector[N] z;
}
transformed parameters {
  vector[N] x;
  for (n in 1 : N) {
    x[n] = exp(z[n]);
    jacobian += z[n];
  }
}
model {
  x ~ normal(0, 1);
}
