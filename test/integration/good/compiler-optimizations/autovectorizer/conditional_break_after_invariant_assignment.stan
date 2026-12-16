// When stop is true, the loop sets z and breaks before it can set w.
data {
  int<lower=0> N;
  int<lower=0, upper=1> stop;
}
model {
  int z = 0;
  int w = 0;
  for (i in 1 : N) {
    if (stop) {
      z = 1;
      break;
    }
    w = 1;
  }
  target += z - w;
}
