// A density with a gather alpha[county[n]] in a loop that starts at 2.
// Desired outcome: if (N >= 2) guards both the outcome slice y[2:N] and
// the gather alpha[county[2:N]].
data {
  int<lower=1> N;
  int<lower=1> J;
  array[N] int<lower=1, upper=J> county;
  vector[N] y;
}
parameters {
  vector[J] alpha;
  real<lower=0> sigma;
}
model {
  for (n in 2 : N) {
    target += normal_lpdf(y[n] | alpha[county[n]], sigma);
  }
}
