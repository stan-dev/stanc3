// The write to keys[1] leaves keys[2] unchanged. The two indices of v
// therefore stay one apart and both assignments can leave the loop.
data {
  int<lower=1, upper=2> k;
  vector[3] v0;
}
model {
  array[2] int keys = {0, k};
  vector[3] v = v0;
  for (i in 1 : 3) {
    keys[1] = 1;
    v[keys[2]] = v[keys[2] + 1];
  }
  target += keys[1] + sum(v);
}
