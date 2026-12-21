// Writing flags[k] leaves flags[k + 1] unchanged, so one assignment suffices.
data {
  int<lower=1, upper=2> k;
  array[3] int initial_flags;
}
model {
  array[3] int flags = initial_flags;
  for (i in 1 : 2) {
    flags[k] = flags[k + 1];
  }
  target += flags[k];
}
