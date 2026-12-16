open Middle

(** The accumulators, whether the loop can exit early, and the dependences that
    decide which statements can move. *)
type loop_info

val hoist_invariant_assignments :
     string
  -> Expr.Typed.t
  -> Expr.Typed.t
  -> loop_info
  -> Dependence.accesses
  -> Stmt.Located.t
  -> Stmt.Located.t option
(** Select an invariant assignment such as [z = 1] for hoisting. *)

val vectorize_indexed_assignment :
     string
  -> Expr.Typed.t
  -> Expr.Typed.t
  -> loop_info
  -> Dependence.accesses
  -> Stmt.Located.t
  -> Stmt.Located.t option
(** Rewrite an assignment such as [y[i] = x[i]] as a slice assignment. *)

val vectorize_reduction :
     string
  -> Expr.Typed.t
  -> Expr.Typed.t
  -> loop_info
  -> Dependence.accesses
  -> Stmt.Located.t
  -> Stmt.Located.t option
(** Combine updates to an accumulator, [target] or [jacobian] over the loop
    range. *)

val optimize_loops :
     (   string
      -> Expr.Typed.t
      -> Expr.Typed.t
      -> loop_info
      -> Dependence.accesses
      -> Stmt.Located.t
      -> Stmt.Located.t option)
     list
  -> Program.Typed.t
  -> Program.Typed.t
(** Visit the innermost loops first. For each statement we can move, try
    [pass loopvar lower upper info accesses stmt] in order and use the first
    successful rewrite. Stop at the first possible early exit. Repeat the visit
    until the program stops changing. *)
