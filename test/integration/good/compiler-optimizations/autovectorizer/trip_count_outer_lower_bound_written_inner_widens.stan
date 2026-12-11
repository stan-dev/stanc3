// The outer loop runs over first:N and the body assigns `first`. Inside the
// body the outer loop variable `i` is still at most N, because the body does
// not assign N. Nothing is known about `i` from below. The inner loop runs
// over i:N, and i <= N proves N >= i - 1.
// Desired outcome: partially vectorized. The inner loop becomes
// `y[i:N] = x[i:N]`. The outer loop stays, because no constraint bounds
// `first`.
data {
  int<lower=1> N;
  vector[N] x;
}
parameters {
  real<lower=0> sigma;
}
model {
  int first = 1;
  vector[N] y = rep_vector(0, N);
  for (i in first : N) {
    first = 1;
    for (j in i : N) {
      y[j] = x[j];
    }
  }
  target += normal_lpdf(y | 0, sigma);
}
