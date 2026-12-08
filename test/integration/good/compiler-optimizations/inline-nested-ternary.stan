functions {
  real f(real x) {
    return x;
  }
}
data {
  real a;
}
generated quantities {
  real r = a > 0 ? (f(a) > 1 ? 1.0 : 2.0) : 3.0;
  int b = a > 0 && (f(a) > 1 && a < 10);
}
