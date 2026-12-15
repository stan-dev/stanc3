open Std
open Middle

type access_step = Subscript of Expr.Typed.t Index.t | TupleField of int
type 'e distance = Independent | Distance of 'e
type location = {variable: string; path: access_step list}
type accesses = {reads: location list; writes: location list}

module Location : sig
  val same_var : location -> location -> bool
  (** Compare the base variable names of two locations. *)
end

val variables_of : ?init:string Set.Poly.t -> location list -> string Set.Poly.t
val collect_expr_reads : location list -> Expr.Typed.t -> location list

val collect_accesses : (Expr.Typed.t, 'substatement) Stmt.Pattern.t -> accesses
(** Includes reads in index expressions; reads and writes are unordered. *)

val may_indices_overlap :
     string
  -> string Set.Poly.t
  -> Expr.Typed.t Index.t
  -> Expr.Typed.t Index.t
  -> Expr.Typed.t distance option
(** [may_indices_overlap loopvar immutable_vars first second] gives the distance
    at which two indices could select a common element in one dimension of a
    loop over [loopvar]. [immutable_vars] holds the variables with the same
    values at both accesses; the loop variable always changes. Each RNG call can
    give a different result. Pass [""] when no loop applies.

    [Some Independent] means the indices never select a common element.
    [Some (Distance d)] means they do only when [first] is used in iteration [n]
    and [second] in iteration [n + d]; [v[n]] and [v[n + 1]] give [Distance -1].
    [None] means they may meet at any distance, or the heuristics cannot tell.
*)

val may_overlap :
     string
  -> string Set.Poly.t
  -> access_step list
  -> access_step list
  -> Expr.Typed.t distance option
(** [may_overlap loopvar immutable_vars p q] gives the distance at which two
    reads or writes to the same variable could select a common element, by
    combining [may_indices_overlap] over each dimension. For example, [v[1:2]]
    and [v[2:3]] share element 2, so the result is [None]. *)

val is_overwritten : string Set.Poly.t -> location -> location -> bool
(** [is_overwritten written_vars previous write] proves that [write] covers
    [previous]. False means the previous definition must be retained.
    [written_vars] must include every variable written in the analyzed region.
*)
