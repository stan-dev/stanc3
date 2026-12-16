// The outer loop reads first on entry and writes it inside the loop.
// Desired outcome: leave that assignment in the outer loop and vectorize
// the inner loop to if (N >= i) { y[i:N] = x[i:N]; }.
data {
  int<lower=1> N;
  vector[N] x;
}
parameters {
  real<lower=0> sigma;
}
model {
  int first = 1;
  vector[N] y = rep_vector(0, N);
  for (i in first : N) {
    first = 1;
    for (j in i : N) {
      y[j] = x[j];
    }
  }
  target += normal_lpdf(y | 0, sigma);
}
