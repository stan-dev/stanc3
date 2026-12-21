// The inner assignment does not read i and comes before any possible break.
// Desired outcome: move the guarded slice assignment before the outer loop.
// The outer loop keeps its conditional break.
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
    if (i > 3) {
      break;
    }
  }
}
