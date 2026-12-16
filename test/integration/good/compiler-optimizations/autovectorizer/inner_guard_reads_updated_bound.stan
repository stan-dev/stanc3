// The inner assignment is invariant, but the guard reads last, which the
// outer loop changes. For N = 1 the inner loop never runs and z stays 0.
// Desired outcome: keep if (1 <= last) { z = alpha; } after last = i - 1
// inside the outer loop.
data {
  int<lower=0> N;
}
parameters {
  real alpha;
}
model {
  int last = N;
  real z = 0;
  for (i in 1:N) {
    last = i - 1;
    for (j in 1:last) {
      z = alpha;
    }
  }
  target += z;
}
