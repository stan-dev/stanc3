// If N is zero, z stays zero and the loop adds nothing to target.
data {
  int<lower=0> N;
}
model {
  int z = 0;
  for (i in 1 : N) {
    z = 1;
    target += 2.5;
  }
  target += z;
}
