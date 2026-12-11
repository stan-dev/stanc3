// An increment `s += 1` that does not use the loop variable, in a loop that
// can leave early. The loop adds 1 once for each iteration before the
// `break`, so s ends as min(N, 4).
// Running the increment once would give 1, and multiplying it by the trip
// count would give N.
// Desired outcome: left as a loop. An increment is not the same when run once
// as when run in every iteration, and a loop with a `break` has no trip count.
data {
  int<lower=1> N;
}
parameters {
  real mu;
}
model {
  real s = 0;
  for (i in 1 : N) {
    s += 1;
    if (i > 3) {
      break;
    }
  }
  target += s * mu;
  mu ~ normal(0, 1);
}
