// The outer loop changes M before entering the inner loop. With N = 4,
// the second iteration reaches i = 2 and M = 0, so count must not change.
// Desired outcome: keep the outer loop and guard the inner increment with
// if (M >= i) after M has been decremented.
data {
  int<lower=0> N;
}
parameters {
  real alpha;
}
model {
  int count = 0;
  int M = N;
  for (i in 1 : M) {
    M -= 2;
    for (j in i : M) {
      count += 1;
    }
  }
  target += count * alpha;
}
