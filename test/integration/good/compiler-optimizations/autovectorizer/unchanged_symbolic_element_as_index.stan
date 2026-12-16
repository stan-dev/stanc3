// Writing keys[k] leaves keys[k + 1] unchanged, so both assignments can
// leave the loop. With k = 1 and v0 = [2, 3, 5]', v ends at [2, 5, 5]'.
data {
  int<lower=1, upper=2> k;
  vector[3] v0;
}
model {
  array[3] int keys = {2, 2, 1};
  vector[3] v = v0;
  for (i in 1 : 2) {
    keys[k] = 1;
    v[keys[k + 1]] = v[keys[k + 1] + 1];
  }
  target += keys[k] + sum(v);
}
