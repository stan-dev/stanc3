// The in-place update of row 2 makes keys look changed, so the copy into
// v[keys[1, 1]] stays in the loop on the first visit. After the update has
// moved out, nothing in the loop writes keys and a second visit moves the
// copy as well.
//   if (1 <= N) {
//     keys[2, :] = abs(keys[2, :]);
//   }
//   if (1 <= N) {
//     v[keys[1, 1]] = v[keys[1, 1] + 1];
//   }
data {
  int<lower=1> N;
  array[2, N] int<lower=1, upper=N> keys0;
  vector[N + 1] v0;
}
model {
  array[2, N] int keys = keys0;
  vector[N + 1] v = v0;
  for (i in 1 : N) {
    v[keys[1, 1]] = v[keys[1, 1] + 1];
    keys[2, i] = abs(keys[2, i]);
  }
  target += sum(keys[2]) + sum(v);
}
