// The second iteration reads the key set by the first. With k = 1 and
// v0 = [2, 3, 5]', we update v[2] then v[1], ending at [5, 5, 5]'.
data {
  int<lower=1, upper=2> k;
  vector[3] v0;
}
model {
  array[3] int keys = {2, 2, 1};
  vector[3] v = v0;
  for (i in 1 : 2) {
    v[keys[k]] = v[keys[k] + 1];
    keys[k] = 1;
  }
  target += keys[k] + sum(v);
}
