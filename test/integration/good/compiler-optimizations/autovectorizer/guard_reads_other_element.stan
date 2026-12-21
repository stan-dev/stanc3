// Writing flags[1] cannot change the condition on flags[2].
// Both statements should move out of the loop under the same entry test.
//   if (1 <= N) {
//     flags[1] = 1;
//     if (flags[2]) y[:] = x;
//   }
data {
  int<lower=0> N;
  vector[N] x;
  int<lower=0, upper=1> enabled;
}
model {
  array[2] int flags = {0, enabled};
  vector[N] y = rep_vector(0.0, N);
  for (n in 1 : N) {
    flags[1] = 1;
    if (flags[2]) {
      y[n] = x[n];
    }
  }
  target += flags[1] + sum(y);
}
