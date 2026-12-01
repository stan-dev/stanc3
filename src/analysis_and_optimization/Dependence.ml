open Std
open Middle

type access_step = Subscript of Expr.Typed.t Index.t | TupleField of int
type access_path = access_step list
type location = {variable: string; path: access_path}
type accesses = {reads: location list; writes: location list}

module Location = struct
  let same_var (first : location) (second : location) =
    String.equal first.variable second.variable
end

let%test_unit "same_var compares only the base variable" =
  let x = {variable= "x"; path= [TupleField 1]} in
  assert (Location.same_var x {variable= "x"; path= [TupleField 2]});
  assert (not (Location.same_var x {variable= "y"; path= [TupleField 1]}))

let prepend_subscripts indices path =
  List.fold_right indices ~init:path ~f:(fun index rest ->
      Subscript index :: rest)

let%test_unit "prepend_subscripts places both indices before the field" =
  let i = Index.Single (Expr.Helpers.int 2)
  and j = Index.Single (Expr.Helpers.int 3) in
  assert (
    prepend_subscripts [i; j] [TupleField 1]
    = [Subscript i; Subscript j; TupleField 1])

let rec location_of_lvalue ((base, indices) : Expr.Typed.t Stmt.Pattern.lvalue)
    (suffix : access_path) =
  let path = prepend_subscripts indices suffix in
  match base with
  | LVariable variable -> {variable; path}
  | LTupleProjection (inner, field) ->
      location_of_lvalue inner (TupleField field :: path)

let%test_unit "location_of_lvalue keeps the path of t[2].1[3]" =
  let i = Index.Single (Expr.Helpers.int 2)
  and j = Index.Single (Expr.Helpers.int 3) in
  let lhs = Stmt.Pattern.(LTupleProjection ((LVariable "t", [i]), 1), [j]) in
  assert (
    location_of_lvalue lhs []
    = {variable= "t"; path= [Subscript i; TupleField 1; Subscript j]})

let rec collect_expr_reads reads (expr : Expr.Typed.t) =
  let rec collect_selection (base : Expr.Typed.t) path =
    match base.pattern with
    | Var variable ->
        List.fold_left path ~init:({variable; path} :: reads)
          ~f:(fun reads -> function
          | Subscript index -> Index.fold collect_expr_reads reads index
          | TupleField _ -> reads)
    | TupleProjection (base, field) ->
        collect_selection base (TupleField field :: path)
    | Indexed (base, indices)
      when List.is_empty path
           || not (List.exists indices ~f:Partial_evaluator.is_multi_index) ->
        collect_selection base (prepend_subscripts indices path)
    | _ ->
        (* A computed base or a subscript into a slice has no single base path.
           Visiting the operands preserves the base slice and subscript
           reads. *)
        Expr.Pattern.fold collect_expr_reads reads expr.pattern in
  match expr.pattern with
  | Var variable -> {variable; path= []} :: reads
  | Indexed (base, indices) ->
      collect_selection base (prepend_subscripts indices [])
  | TupleProjection (base, field) -> collect_selection base [TupleField field]
  | Lit _ | FunApp _ | TernaryIf _ | EAnd _ | EOr _ | Promotion _ ->
      Expr.Pattern.fold collect_expr_reads reads expr.pattern

let%test_unit "collect_expr_reads reads both a[i] and i" =
  let index = Index.Single (Expr.Helpers.variable "i") in
  let a =
    Expr.{pattern= Var "a"; meta= {Typed.Meta.empty with type_= UArray UInt}}
  in
  let read = Expr.Helpers.add_int_index a index in
  let reads = collect_expr_reads [] read in
  assert (
    Set.Poly.equal (Set.Poly.of_list reads)
      (Set.Poly.of_list
         [{variable= "a"; path= [Subscript index]}; {variable= "i"; path= []}]))

let collect_accesses (stmt : (Expr.Typed.t, 'substatement) Stmt.Pattern.t) =
  let reads = Stmt.Pattern.fold collect_expr_reads Fun.const [] stmt in
  let writes =
    match stmt with
    | Assignment (lhs, _, _) -> [location_of_lvalue lhs []]
    | Decl {decl_id; _} -> [{variable= decl_id; path= []}]
    | For {loopvar; _} -> [{variable= loopvar; path= []}]
    | TargetPE _ | JacobianPE _
     |NRFunApp
        ( ( UserDefined (_, (FnTarget | FnJacobian))
          | StanLib (_, (FnTarget | FnJacobian)) )
        , _ ) ->
        [{variable= "target"; path= []}]
    | _ -> [] in
  {reads; writes}

let rec may_indices_overlap (first_index : Expr.Typed.t Index.t)
    (second_index : Expr.Typed.t Index.t) : bool =
  let open Expr.Helpers in
  match (first_index, second_index) with
  | Single first, Single second -> (
      match (int_literal_value first, int_literal_value second) with
      | Some i, Some j -> i = j
      | _ -> (
          let rec parity (expr : Expr.Typed.t) =
            match expr.pattern with
            | Lit (Int, _) ->
                Option.map (int_literal_value expr) ~f:(fun n -> abs (n mod 2))
            | FunApp (Operator (PPlus | PMinus), [x]) -> parity x
            | FunApp (Operator (Plus | Minus), [x; y]) -> (
                match (parity x, parity y) with
                | Some i, Some j -> Some ((i + j) mod 2)
                | _ -> None)
            | FunApp (Operator Times, [x; y]) -> (
                match (parity x, parity y) with
                | Some 0, _ | _, Some 0 -> Some 0
                | Some 1, Some 1 -> Some 1
                | _ -> None)
            | _ -> None in
          match (parity first, parity second) with
          | Some i, Some j -> i = j
          | _ -> true))
  | MultiIndex array, other | other, MultiIndex array -> (
      match array_literal_elements array with
      | Some elements ->
          List.exists elements ~f:(fun e ->
              may_indices_overlap (Single e) other)
      | None ->
          (* An unknown index array can select any element. *)
          may_indices_overlap All other)
  | _ -> (
      let bounds = function
        | Index.Between (lo, hi) -> (int_literal_value lo, int_literal_value hi)
        | Upfrom lo -> (int_literal_value lo, None)
        | Single x ->
            let value = int_literal_value x in
            (value, value)
        | All | MultiIndex _ -> (None, None) in
      let lo1, hi1 = bounds first_index and lo2, hi2 = bounds second_index in
      (* The intersection runs from the largest known lower bound to the
         smallest known upper bound. *)
      match (Option.blend Int.max lo1 lo2, Option.blend Int.min hi1 hi2) with
      | Some lo, Some hi -> lo <= hi
      | _ -> true)

let%test_unit "may_indices_overlap includes a shared endpoint" =
  let open Expr.Helpers in
  let range = Index.Between (int 1, int 2) in
  assert (may_indices_overlap range (Single (int 2)));
  assert (not (may_indices_overlap range (Single (int 3))))

let%test_unit "indices {2, 4} overlap 4 and exclude 3" =
  let open Expr.Helpers in
  let indices = Index.MultiIndex (array_expr [int 2; int 4]) in
  assert (not (may_indices_overlap indices (Single (int 3))));
  assert (may_indices_overlap indices (Single (int 4)))

let rec may_overlap (first_path : access_path) (second_path : access_path) :
    bool =
  match (first_path, second_path) with
  | Subscript first_index :: first_tail, Subscript second_index :: second_tail
    ->
      may_indices_overlap first_index second_index
      && may_overlap first_tail second_tail
  | TupleField first :: first_tail, TupleField second :: second_tail ->
      first = second && may_overlap first_tail second_tail
  | _ -> true

let rec is_path_overwritten (written_vars : string Set.Poly.t)
    (previous_path : access_path) (write_path : access_path) : bool =
  match (previous_path, write_path) with
  | _, [] -> true
  | TupleField previous :: previous_tail, TupleField write :: write_tail ->
      previous = write
      && is_path_overwritten written_vars previous_tail write_tail
  | ( Subscript (Index.Single previous_index) :: previous_tail
    , Subscript (Index.Single write_index) :: write_tail ) ->
      Expr.Helpers.compare_ignore_meta write_index previous_index = 0
      && (not (Mir_utils.cannot_duplicate_expr write_index))
      && Set.Poly.disjoint written_vars
           (Mir_utils.expr_var_names_set write_index)
      && is_path_overwritten written_vars previous_tail write_tail
  | _ -> false

let%test_unit "a whole field overwrites its element" =
  let field = [TupleField 1] in
  let element = [TupleField 1; Subscript (Index.Single (Expr.Helpers.int 2))] in
  assert (not (is_path_overwritten Set.Poly.empty field element));
  assert (is_path_overwritten Set.Poly.empty element field)

let is_overwritten (written_vars : string Set.Poly.t) (previous : location)
    (write : location) : bool =
  Location.same_var previous write
  && is_path_overwritten written_vars previous.path write.path
