// M has a symbolic upper bound N.
// Desired outcome: if (N >= M) guards the update to count, even though
// the data constraint guarantees the range is nonempty.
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
