data {
  int c;
  vector[2] dv9;
  vector[2] dv10;
}
parameters {
  vector[2] v9;
}
model {
  vector[2] x9 = dv9;
  target += normal_lpdf(c ? x9 : v9 | 0, 1);

  vector[2] x10;
  target += dv9;
  x10 = dv10;
  target += normal_lpdf(c ? x10 : v9 | 0, 1);
}
