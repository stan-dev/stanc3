// The statement `z = 2 * y` does not use the loop variable, in a loop over
// 1:N with the data constraint lower=0. With N = 0 the loop never runs, and
// z keeps its first value. The bounds do not prove the loop runs at least
// once, so the statement moves in front of the loop under a test that the
// loop runs at least once.
// Desired outcome: fully vectorized, `if (1 <= N) { z = 2 * y; }` and no loop.
data {
  int<lower=0> N;
  vector[3] y;
}
model {
  vector[3] z = rep_vector(0, 3);
  for (i in 1 : N) {
    z = 2 * y;
  }
  target += normal_lpdf(z | 0, 1);
}
