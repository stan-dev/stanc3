open Middle

(** One rewrite that [optimize_loops] tries on a statement of a loop body. *)
type pass

val hoist_invariant_assignments : pass
(** Select an invariant assignment such as [z = 1] for hoisting. *)

val vectorize_indexed_assignment : pass
(** Rewrite an assignment such as [y[i] = x[i]] as a slice assignment. *)

val vectorize_reduction : pass
(** Combine updates to an accumulator, [target] or [jacobian] over the loop
    range. *)

val optimize_loops : pass list -> Program.Typed.t -> Program.Typed.t
(** Visit the innermost loops first. For each statement we can move, try the
    passes in order and use the first successful rewrite. Stop at the first
    possible early exit. Repeat the visit until the program stops changing. *)

val vectorize_loops : Program.Typed.t -> Program.Typed.t
(** [optimize_loops] with the three passes above, in the order listed. *)
