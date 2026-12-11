// A transformed data counter incremented over 3:K, where K is declared
// int<lower=2> but holds 0 when the loop runs. The constraint on K is checked
// only at the end of the transformed data block, after K = 2, so the check
// passes. The loop runs zero times, so s stays 0.
// The trip count upper - (lower - 1) is K - 2 = -2. A hoisted
// `s += (K - (3 - 1)) * 1` makes s equal to -2.
// Inside transformed data, the constraint of a transformed data variable does
// not hold yet, so it cannot prove K >= 2.
// Desired outcome: left as a loop. The count times the increment is only
// correct when upper >= lower - 1 is proved.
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
