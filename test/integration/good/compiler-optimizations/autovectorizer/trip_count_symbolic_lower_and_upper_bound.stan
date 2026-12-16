// K <= M <= N holds for every valid input.
// Desired outcome: guard the two vectorized densities separately. The
// first uses y[K:M] when K <= M and the second uses z[M:N] when M <= N.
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
