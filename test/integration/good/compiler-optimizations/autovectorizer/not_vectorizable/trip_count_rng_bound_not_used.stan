// M and N are checked against two separate draws of poisson_rng(5). The two
// bounds are the same expression but not the same value, so M <= N does not
// follow from them.
// Desired outcome: left as a loop. A bound that cannot be evaluated again to
// the same value proves nothing.
transformed data {
  int<upper=poisson_rng(5)> M = 0;
  int<lower=poisson_rng(5)> N = 20;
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
