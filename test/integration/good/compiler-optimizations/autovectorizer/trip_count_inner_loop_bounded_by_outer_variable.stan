// The inner loop ends at the current value of the outer loop variable.
// Desired outcome: keep if (1 <= i) { running += sum(x[1:i]); } inside
// the outer loop, where running is declared.
data {
  int<lower=0> N;
  vector[N] x;
}
parameters {
  real mu;
}
model {
  vector[N] partial;
  for (i in 1 : N) {
    real running = 0;
    for (j in 1 : i) {
      running += x[j];
    }
    partial[i] = running;
  }
  target += normal_lpdf(partial | mu, 1);
}
