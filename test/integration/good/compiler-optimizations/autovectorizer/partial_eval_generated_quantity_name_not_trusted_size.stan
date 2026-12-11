// The model block declares a local `x` with three elements and loops over
// its first two. The generated quantities block declares another `x` with two
// elements. A generated quantity is not in scope in the model block, so the
// size of the generated quantity says nothing about the local, and `x[1:2]`
// is not all of the local `x`.
// Desired outcome: fully vectorized, with the slice kept.
//   `target += std_normal_lupdf(x[1:2])`
model {
  vector[3] x = rep_vector(1.0, 3);
  for (i in 1 : 2) {
    x[i] ~ std_normal();
  }
}
generated quantities {
  vector[2] x;
}
