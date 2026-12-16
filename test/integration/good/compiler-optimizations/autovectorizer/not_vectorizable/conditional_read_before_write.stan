// When x[n] is positive, print the original value of mu[n]. Moving the
// assignment before the loop would print x[n] instead.
data {
  int<lower=0> N;
  vector[N] x;
  vector[N] y;
}
model {
  vector[N] mu = y;
  for (n in 1 : N) {
    if (x[n] > 0) {
      print(mu[n]);
    }
    mu[n] = x[n];
  }
  target += sum(mu);
}
