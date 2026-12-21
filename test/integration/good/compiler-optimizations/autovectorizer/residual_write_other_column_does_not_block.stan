// The first statement writes `a[n, 1]` with a user-defined function, which
// does not widen, so the statement stays in the loop. The second statement
// reads `a[n, 2]`. Both touch `a`, but never the same element, so the read
// does not have to wait for the earlier statement.
// Desired outcome: partially vectorized.
//   `b[1:N] = a[1:N, 2]` then `for (n in 1:N) a[n, 1] = twice(x[n]);`
functions {
  real twice(real v) {
    return 2 * v;
  }
}
data {
  int<lower=1> N;
  vector[N] x;
  matrix[N, 2] a0;
}
model {
  matrix[N, 2] a = a0;
  vector[N] b;
  for (n in 1 : N) {
    a[n, 1] = twice(x[n]);
    b[n] = a[n, 2];
  }
  target += sum(a) + sum(b);
}
