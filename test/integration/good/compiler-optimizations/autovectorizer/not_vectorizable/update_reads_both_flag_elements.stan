// The second iteration reads the value of flags[1] from the first iteration.
data {
  array[2] int initial_flags;
}
model {
  array[2] int flags = initial_flags;
  for (i in 1 : 2) {
    flags[1] = flags[1] + flags[2];
  }
  target += flags[1];
}
