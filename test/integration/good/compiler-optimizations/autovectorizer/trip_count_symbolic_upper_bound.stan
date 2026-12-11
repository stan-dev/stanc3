// M is checked against the upper bound N, which is not a literal. The loop
// over M:N runs N - (M - 1) times, and the constraint M <= N proves that count
// is at least 1, so the count times the increment needs no trip test.
// Desired outcome: vectorized to `count = fma((N - (M - 1)), 1, count)`, with
// no loop and no `if`.
data {
  int<lower=0> N;
  int<upper=N> M;
}
parameters {
  real alpha;
}
model {
  int count = 0;
  for (n in M : N) {
    count += 1;
  }
  target += count * alpha;
}
