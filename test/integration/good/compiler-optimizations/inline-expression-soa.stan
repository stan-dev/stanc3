functions {
  matrix foo(matrix i) {
    return i * i;
  }
  real sum_sq(vector x) {
    real s = 0;
    for (i in 1 : 2) {
      s += x[i] ^ 2;
    }
    return s;
  }
}
parameters {
  matrix[10, 10] p;
  real mu11;
}
model {
  to_vector(foo(p + p)) ~ std_normal();
  target += -0.5 * sum_sq(rep_vector(mu11, 2));
}
