open Std
open Middle

type access_step = Subscript of Expr.Typed.t Index.t | TupleField of int
type location = {variable: string; path: access_step list}
type accesses = {reads: location list; writes: location list}

module Location : sig
  val same_var : location -> location -> bool
  (** Compare the base variable names of two locations. *)
end

val collect_accesses : (Expr.Typed.t, 'substatement) Stmt.Pattern.t -> accesses
(** Includes reads in index expressions; reads and writes are unordered. *)

val may_overlap : access_step list -> access_step list -> bool
(** [may_overlap p q] checks whether two reads or writes to the same variable
    could select a common element. For example, [v[1:2]] and [v[2:3]] share
    element 2. For [v[i]] and [v[j]], the result is also true when the analysis
    cannot rule out [i = j]. *)

val is_overwritten : string Set.Poly.t -> location -> location -> bool
(** [is_overwritten written_vars previous write] proves that [write] covers
    [previous]. False means the previous definition must be retained.
    [written_vars] must include every variable written in the analyzed region.
*)
