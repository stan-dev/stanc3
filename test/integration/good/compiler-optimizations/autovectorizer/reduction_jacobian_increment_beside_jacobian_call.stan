// A transformed parameters loop adds `z[n]` to the Jacobian term and then
// calls `add_jacobian(z[n])`, a user function that adds to the Jacobian term
// too. The call cannot become a vector statement. Both statements only add to
// the accumulator, and sums commute, so the increment can still be summed in
// front of the loop.
// Desired outcome: partially vectorized.
//   `jacobian += sum(z[1:N])` then `for (n in 1:N) { add_jacobian(z[n]); }`
functions {
  void add_jacobian(real v) {
    jacobian += v;
  }
}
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
    add_jacobian(z[n]);
  }
}
model {
  x ~ normal(0, 1);
}
