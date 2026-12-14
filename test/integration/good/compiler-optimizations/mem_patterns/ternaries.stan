functions {
  vector f(vector a, real b) {
    return a * b;
  }
  vector f(vector a) {
    return a;
  }
}
data {
  vector[2] dv;
  int c;
}
parameters {
  real mu;
  vector[2] v;
  vector[2] w;
  array[2] real pa;
  vector[2] u;
}
model {
  target += c ? mu : dot_product(c ? v : dv, v);
  target += -0.5 * square((c ? to_array_1d(w) : pa)[2]);

  vector[2] x;
  x = c ? dv : f(dv, mu);
  vector[2] y;
  y = (c ? dv : rep_vector(mu, 2)) * 2;
  vector[2] z;
  z = u + (c ? dv : rep_vector(mu, 2));
  target += -0.5 * (dot_self(x) + dot_self(y) + dot_self(z));
}
