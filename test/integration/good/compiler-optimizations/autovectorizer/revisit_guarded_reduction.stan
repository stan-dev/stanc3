// Updating column 2 never changes a[1, 1]. We can test the condition
// once and sum x before updating the second column.
//   if (N >= 1) {
//     if (a[1, 1] > 0) {
//       target += sum(x);
//     }
//     a[:, 2] = exp(a[:, 2]);
//   }
data {
  int<lower=0> N;
  matrix[N, 2] a0;
  vector[N] x;
}
model {
  matrix[N, 2] a = a0;
  for (n in 1 : N) {
    if (a[1, 1] > 0) {
      target += x[n];
    }
    a[n, 2] = exp(a[n, 2]);
  }
  target += sum(a);
}
