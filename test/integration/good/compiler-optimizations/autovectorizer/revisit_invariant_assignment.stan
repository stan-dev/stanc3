// The copy into column 2 never touches a[1, 1]. We can set a[1, 1] to
// zero once and then copy x into column 2.
//   if (1 <= N) {
//     a[1, 1] = 0;
//     a[:, 2] = x;
//   }
data {
  int<lower=0> N;
  matrix[N, 2] a0;
  vector[N] x;
}
model {
  matrix[N, 2] a = a0;
  for (n in 1 : N) {
    a[1, 1] = 0;
    a[n, 2] = x[n];
  }
  target += sum(a);
}
