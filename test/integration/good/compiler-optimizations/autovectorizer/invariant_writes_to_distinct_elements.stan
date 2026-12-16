// Each iteration sets the same two elements to the same values.
// If N is zero, both elements must keep their initial values.
//   if (1 <= N) {
//     v[1] = 0;
//     v[2] = 1;
//   }
data {
  int<lower=0> N;
  vector[2] v0;
}
model {
  vector[2] v = v0;
  for (n in 1 : N) {
    v[1] = 0;
    v[2] = 1;
  }
  target += v[2] - v[1];
}
