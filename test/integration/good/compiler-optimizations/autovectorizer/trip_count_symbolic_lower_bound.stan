// N is checked against the lower bound K, which is not a literal. The loop
// over K:N runs N - (K - 1) times, and the constraint N >= K proves that count
// is at least 1.
// Desired outcome: vectorized to `target += normal_lpdf(y[K:N] | mu, 1)`,
// which partial evaluation prints as `y[K:]` since y has N elements.
data {
  int<lower=1> K;
  int<lower=K> N;
  vector[N] y;
}
parameters {
  real mu;
}
model {
  for (n in K : N) {
    target += normal_lpdf(y[n] | mu, 1);
  }
}
