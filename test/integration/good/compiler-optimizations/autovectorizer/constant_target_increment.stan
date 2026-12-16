// The reduction adds 2.5 for each iteration of the loop.
data {
  int<lower=0> N;
}
model {
  for (i in 1 : N) {
    target += 2.5;
  }
}
