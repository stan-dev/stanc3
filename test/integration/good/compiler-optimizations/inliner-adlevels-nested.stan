functions {
  vector fv(vector a) {
    return 2 * a;
  }
  real fr(real a, real b) {
    return a * b;
  }
  tuple(real, real) f(real a) {
    return (a, a);
  }
}
data {
  vector[2] dv;
}
parameters {
  real mu;
}
model {
  target += -0.5 * square(fr(mu, fv(dv)[1]));
  tuple(real, real) t = f(mu);
  target += -0.5 * t.2 ^ 2;
}
