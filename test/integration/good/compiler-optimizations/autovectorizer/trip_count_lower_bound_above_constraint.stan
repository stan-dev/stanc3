// With N = 0 or N = 1, the expression N - 2 is negative. The original loop
// does not run for either input, and count stays 0.
// Desired outcome: increment count by N - 2 only under if (3 <= N).
data {
  int<lower=0> N;
}
parameters {
  real alpha;
}
model {
  int count = 0;
  for (n in 3 : N) {
    count += 1;
  }
  target += count * alpha;
  alpha ~ normal(0, 1);
}
