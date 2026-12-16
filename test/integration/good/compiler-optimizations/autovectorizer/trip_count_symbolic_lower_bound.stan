// N has a symbolic lower bound K.
// Desired outcome: if (N >= K) guards the vectorized density on y[K:N],
// which partial evaluation prints as y[K:] since y has N elements.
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
