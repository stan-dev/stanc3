// The first statement writes `a[n]` and has no vector form, so it stays in the
// loop. The second statement reads `a[n]` in the same iteration. Moving the
// second statement in front of the loop would read `a` before the loop writes
// it, so today the second statement stays too. A vector statement placed after
// the loop would keep the order.
// Dependences: true a->b {Eq}
// Desired outcome: partially vectorized.
//   `for (n in 1:N) a[n] = log_mix(0.5, x[n], 1.0);` then `b[1:N] = 2 * a`
data {
  int<lower=1> N;
  vector[N] x;
}
model {
  vector[N] a;
  vector[N] b;
  for (n in 1 : N) {
    a[n] = log_mix(0.5, x[n], 1.0);
    b[n] = 2 * a[n];
  }
  target += sum(a) + sum(b);
}
