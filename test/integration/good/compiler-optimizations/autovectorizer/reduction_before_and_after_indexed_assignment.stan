// The first sum needs the old values of x and the second needs the new ones.
// The loop should become three statements in this order.
//   sum_before += sum(x);
//   x[:] = y;
//   sum_after += sum(x);
data {
  int<lower=0> N;
  vector[N] x0;
  vector[N] y;
}
model {
  vector[N] x = x0;
  real sum_before = 0;
  real sum_after = 0;
  for (n in 1 : N) {
    sum_before += x[n];
    x[n] = y[n];
    sum_after += x[n];
  }
  target += sum_after - sum_before;
}
