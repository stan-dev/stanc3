// An outer loop holds an inner loop `mu[n] = 2 * x[n]` and then a `break`.
// The inner loop has no `break` of its own, so the inner loop is vectorized
// as usual to `mu[1:N] = 2 * x[1:N]`. That statement does not use i and comes
// before the `break`, and the constraint lower=1 on N proves the outer loop
// runs at least once, so the statement moves in front of the outer loop.
// Desired outcome: partially vectorized. `mu[1:N] = 2 * x[1:N]` comes before
// the outer loop, which keeps only the `break`.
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
