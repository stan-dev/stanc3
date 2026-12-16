// Neither inner assignment uses i. Both move out of the outer loop together.
// Desired outcome: guard the two slice assignments with N >= 1 and M >= 1
// and leave no loop. In particular M = 0 skips both assignments.
data {
  int<lower=1> N;
  int<lower=0> M;
  vector[M] b;
  vector[M] d;
}
parameters {
  real<lower=0> sigma;
}
model {
  vector[M] a;
  vector[M] c;
  for (i in 1 : N) {
    for (j in 1 : M) {
      a[j] = b[j];
      c[j] = d[j];
    }
  }
  target += normal_lpdf(a | c, sigma);
}
