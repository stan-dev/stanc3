// K is 0 at loop entry. Its lower bound is checked only after K becomes 2.
// Desired outcome: if (K >= 3) skips the increment, so print(s) prints 0.
transformed data {
  int<lower=2> K = 0;
  real s = 0;
  for (n in 3 : K) {
    s += 1;
  }
  K = 2;
  print(s);
}
parameters {
  real mu;
}
model {
  mu ~ normal(0, 1);
}
