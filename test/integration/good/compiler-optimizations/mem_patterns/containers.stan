data {
  real d;
  matrix[2, 2] dm;
}
parameters {
  real mu;
  array[2] vector[2] pav;
}
model {
  tuple(real, vector[2]) x = (d, rep_vector(mu, 2));
  tuple(real, matrix[2, 2]) y = (d, rep_matrix(mu, 2, 2) * dm);
  target += -0.5 * dot_self(x.2) - sum(y.2);
  target += -0.5 * square({rep_vector(mu, 2), pav[1]}[2][1]);
}
