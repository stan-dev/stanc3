// The outer loop assigns both first and last. The inner loop must use the
// value of last after the assignment.
// Desired outcome: keep the outer loop and guard y[i:last] = x[i:last] with
// if (last >= i) inside it.
data {
  int<lower=1> N;
  vector[N] x;
}
parameters {
  real<lower=0> sigma;
}
model {
  int first = 1;
  int last = N;
  vector[N] y = rep_vector(0, N);
  for (i in first : last) {
    first = 1;
    last = N;
    for (j in i : last) {
      y[j] = x[j];
    }
  }
  target += normal_lpdf(y | 0, sigma);
}
