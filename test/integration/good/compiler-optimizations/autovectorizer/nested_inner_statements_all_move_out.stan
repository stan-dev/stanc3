// The inner loop assigns `a[j] = b[j]` and `c[j] = d[j]`. Both become vector
// statements, and neither uses the outer loop variable. The outer loop runs
// at least once, so both statements move in front of the outer loop and
// nothing is left of the loop nest.
// Desired outcome: fully vectorized.
//   `a[1:M] = b[1:M]` then `c[1:M] = d[1:M]`
data {
  int<lower=1> N;
  int<lower=0> M;
  vector[M] b;
  vector[M] d;
}
parameters {
  real<lower=0> sigma;
}
model {
  vector[M] a;
  vector[M] c;
  for (i in 1 : N) {
    for (j in 1 : M) {
      a[j] = b[j];
      c[j] = d[j];
    }
  }
  target += normal_lpdf(a | c, sigma);
}
