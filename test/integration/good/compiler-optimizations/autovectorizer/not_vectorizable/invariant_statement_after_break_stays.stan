// The statement `mu = 2 * x` does not use the loop variable, but it comes
// after a `break` that can end the loop in the first iteration. With stop = 1
// the loop never assigns mu, so mu keeps its first value.
// Desired outcome: left as a loop. A statement moves in front of a loop that
// can leave early only when it comes before every `break` and `continue`.
data {
  int<lower=1> N;
  int<lower=0, upper=1> stop;
  vector[3] x;
}
model {
  vector[3] mu = rep_vector(0, 3);
  for (i in 1 : N) {
    if (stop) {
      break;
    }
    mu = 2 * x;
  }
  target += normal_lpdf(mu | 0, 1);
}
