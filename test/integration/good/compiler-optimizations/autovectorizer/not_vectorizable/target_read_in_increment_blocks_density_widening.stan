// Each iteration adds `target()` to the accumulator `s` and then adds
// `y[n] ~ normal(mu, 1)` to target. The increment of `s` reads the value of
// target that the densities of the earlier iterations built up. Merging the
// densities would change the value each increment reads.
// Desired outcome: left as a loop.
// A read of `target()` inside the increment of another accumulator counts as
// a read of target, the same as a read in any other statement.
data {
  int<lower=0> N;
  vector[N] y;
}
parameters {
  real mu;
}
model {
  real s = 0;
  for (n in 1 : N) {
    s += target();
    y[n] ~ normal(mu, 1);
  }
  print(s);
}
