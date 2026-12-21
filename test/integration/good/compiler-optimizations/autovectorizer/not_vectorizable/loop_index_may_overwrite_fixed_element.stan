// The write to flags[i] reaches flags[2] when i is 2.
data {
  array[2] int initial_flags;
}
model {
  array[2] int flags = initial_flags;
  for (i in 1 : 2) {
    flags[i] = flags[2];
  }
  target += sum(flags);
}
