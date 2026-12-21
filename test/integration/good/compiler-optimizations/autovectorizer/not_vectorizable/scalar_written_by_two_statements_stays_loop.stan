// Each iteration first sets y to 2 and then, when c[i] is positive, to 1.
// After the loop y holds the value from the last iteration. With N = 2 and
// c = {1, 0} that value is 2. If `y = 2` moved in front of the loop, the
// loop would leave y at 1.
// Desired outcome: left as a loop. A statement does not move when another
// statement in the loop writes the same variable.
data {
  int<lower=1> N;
  array[N] int c;
}
parameters {
  real mu;
}
model {
  real y = 0;
  for (i in 1 : N) {
    y = 2;
    if (c[i] > 0) {
      y = 1;
    }
  }
  mu ~ normal(y, 1);
}
