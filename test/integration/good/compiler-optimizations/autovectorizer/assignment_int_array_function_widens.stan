// The loop assigns `a[i] = abs(b[i])` where `a` and `b` are integer arrays.
// `abs` has a signature that takes an integer array and returns an integer
// array, so the widened call has the type of the slice of `a`.
// Desired outcome: fully vectorized.
//   `a[1:N] = abs(b[1:N])`
data {
  int<lower=0> N;
  array[N] int b;
}
transformed data {
  array[N] int a;
  for (i in 1 : N) {
    a[i] = abs(b[i]);
  }
}
parameters {
  real mu;
}
model {
  mu ~ normal(sum(a), 1);
}
