// The outer loop variable i starts at most at M, but the outer body lowers M
// before the inner loop runs. With N = 4, the second outer iteration has i = 2
// and M = 0, so the inner loop over 2:0 runs zero times, while the count
// M - (i - 1) is -1.
// Desired outcome: the inner loop is left as a loop. The bounds of the outer
// loop say nothing about i inside the body once the body writes M.
data {
  int<lower=0> N;
}
parameters {
  real alpha;
}
model {
  int count = 0;
  int M = N;
  for (i in 1 : M) {
    M -= 2;
    for (j in i : M) {
      count += 1;
    }
  }
  target += count * alpha;
}
