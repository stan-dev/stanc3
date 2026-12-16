// The inner assignment is independent of the outer loop variable.
// Desired outcome: move mu[1:N] = 2 * x[1:N] before the outer loop,
// preserving both guards and leaving no loop.
data {
  int<lower=1> N;
  vector[N] x;
}
model {
  vector[N] mu;
  for (i in 1 : N) {
    for (n in 1 : N) {
      mu[n] = 2 * x[n];
    }
  }
  target += normal_lpdf(mu | 0, 1);
}
