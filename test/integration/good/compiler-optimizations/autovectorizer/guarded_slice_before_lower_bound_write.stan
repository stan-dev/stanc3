// The loop reads start once. Moving start = N before the slice would skip
// all but the last element, even when the original range starts at 1.
// Desired outcome: guard the slice with if (start <= N) and leave the
// assignment to start in the residual loop.
data {
  int<lower=0> N;
  int<lower=1> first;
  vector[N] x;
}
parameters {
  real alpha;
}
model {
  int start = first;
  vector[N] y = rep_vector(0, N);
  for (n in start:N) {
    start = N;
    y[n] = 2 * x[n];
  }
  target += dot_product(y, x) * alpha;
}
