// The first statement writes `a[k + 1]`, which does not depend on `n`, so the
// statement stays in the loop. The second statement reads `a[k]`. The loop
// never writes `k`, so within one iteration the two accesses touch different
// elements, and across iterations `a[k]` never changes. The read does not have
// to wait for the earlier statement.
// Desired outcome: partially vectorized.
//   `b[1:N] = a[k] * x[1:N]` then `for (n in 1:N) a[k + 1] = x[n];`
data {
  int<lower=1> N;
  int<lower=1, upper=N + 1> k;
  vector[N] x;
}
model {
  vector[N + 2] a = rep_vector(0, N + 2);
  vector[N] b;
  for (n in 1 : N) {
    a[k + 1] = x[n];
    b[n] = a[k] * x[n];
  }
  target += sum(a) + sum(b);
}
