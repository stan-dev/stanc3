// The inner loop assigns `a[j] = b[j]` and `m[j, i] = b[j]`. Both become
// vector statements. `a[1:M] = b[1:M]` does not use the outer loop variable
// and moves in front of the outer loop. `m[1:M, i] = b[1:M]` assigns column
// `i`, and the pass only widens int and real elements, so the column
// assignment stays in the outer loop.
// Desired outcome: partially vectorized.
//   `a[1:M] = b[1:M]` then `for (i in 1:N) { m[1:M, i] = b[1:M]; }`
data {
  int<lower=1> N;
  int<lower=0> M;
  vector[M] b;
}
parameters {
  real<lower=0> sigma;
}
model {
  vector[M] a;
  matrix[M, N] m;
  for (i in 1 : N) {
    for (j in 1 : M) {
      a[j] = b[j];
      m[j, i] = b[j];
    }
  }
  target += normal_lpdf(a | 0, sigma);
  target += normal_lpdf(to_vector(m) | 0, sigma);
}
