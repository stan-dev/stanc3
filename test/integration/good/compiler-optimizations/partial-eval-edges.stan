functions {
  real half(int k) {
    return k / 2.0;
  }
  real half(real k) {
    return k;
  }
  real head_sum(vector y, int k) {
    return sum(y[1 : k]);
  }
}
data {
  int d;
  int N;
  matrix[2, 2] A;
  vector[3] w;
  int n;
}
generated quantities {
  real inf_val = 1.0 / 0.0;
  real ninf_val = -1.0 / 0.0;

  real q = (d * N + 1) %/% 2;
  real h = half(d * N + 1);

  matrix[2, 2] P = A * log(A);

  real hs = head_sum(w + 1, 0);

  real r = 0;
  {
    int k = 0;
    if (n < 0) {
      vector[5 %/% k] v = rep_vector(1, 5 %/% k);
      r = sum(v);
    }
  }
}
