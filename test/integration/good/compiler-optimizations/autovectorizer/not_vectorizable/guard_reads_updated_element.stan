// With a[1, 2] = -1, the first iteration skips the increment and then
// makes a[1, 2] positive. The second iteration must test the guard again.
data {
  int<lower=0> N;
  matrix[N, 2] a0;
  vector[N] x;
}
model {
  matrix[N, 2] a = a0;
  for (n in 1 : N) {
    if (a[1, 2] > 0) {
      target += x[n];
    }
    a[n, 2] = exp(a[n, 2]);
  }
  target += sum(a);
}
