// Both statements write `a[n]`. The first statement has no vector form and
// stays in the loop. Moving the second statement in front of the loop would
// let the first statement's value win, so today the second statement stays
// too. A vector statement placed after the loop would keep the order.
// Dependences: output a->a {Eq}
// Desired outcome: partially vectorized.
//   `for (n in 1:N) a[n] = log_mix(0.5, x[n], 1.0);` then `a[1:N] = 2 * x`
data {
  int<lower=1> N;
  vector[N] x;
}
model {
  vector[N] a;
  for (n in 1 : N) {
    a[n] = log_mix(0.5, x[n], 1.0);
    a[n] = 2 * x[n];
  }
  target += sum(a);
}
