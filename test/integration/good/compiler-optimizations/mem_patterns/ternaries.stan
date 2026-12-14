data {
  vector[2] dv;
  int c;
}
parameters {
  real mu;
  vector[2] v;
  vector[2] w;
  array[2] real pa;
}
model {
  target += c ? mu : dot_product(c ? v : dv, v);
  target += -0.5 * square((c ? to_array_1d(w) : pa)[2]);
}
