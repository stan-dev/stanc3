// The outer loop runs over first:last and the body assigns both `first` and
// `last`. Inside the body nothing is known about the outer loop variable `i`.
// The inner loop runs over i:last, and no bound relates `i` to `last`, so
// the trip count of the inner loop is not proved to be at least 0.
// Desired outcome: left as loops.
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
