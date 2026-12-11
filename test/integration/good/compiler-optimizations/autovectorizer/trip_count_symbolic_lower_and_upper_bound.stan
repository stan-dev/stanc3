// M is checked against both a lower bound K and an upper bound N, neither a
// literal. The loop over K:M uses the lower bound to prove M >= K, and the
// loop over M:N uses the upper bound to prove M <= N.
// Desired outcome: both loops vectorized, to
// `target += normal_lpdf(y[K:M] | mu, 1)` and
// `target += normal_lpdf(z[M:N] | mu, 1)`, which partial evaluation prints as
// `z[M:]` since z has N elements.
data {
  int<lower=1> K;
  int<lower=K> N;
  int<lower=K, upper=N> M;
  vector[N] y;
  vector[N] z;
}
parameters {
  real mu;
}
model {
  for (n in K : M) {
    target += normal_lpdf(y[n] | mu, 1);
  }
  for (n in M : N) {
    target += normal_lpdf(z[n] | mu, 1);
  }
}
