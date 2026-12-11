// The loop body is a profile block around the recurrence
// `y[n] = y[n - 1] + x[n]`. Iteration n reads the element that iteration
// n - 1 wrote, so the statement cannot become a vector statement. The profile
// block stays in the loop with the statement.
// Desired outcome: left as a loop.
data {
  int<lower=2> N;
  vector[N] x;
}
parameters {
  real<lower=0> sigma;
}
model {
  vector[N] y = rep_vector(0, N);
  for (n in 2 : N) {
    profile("recurrence") {
      y[n] = y[n - 1] + x[n];
    }
  }
  target += normal_lpdf(y | 0, sigma);
}
