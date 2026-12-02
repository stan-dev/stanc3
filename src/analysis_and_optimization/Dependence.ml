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

let rec location_of_lvalue ((base, indices) : Expr.Typed.t Stmt.Pattern.lvalue)
    (suffix : access_path) =
  let path =
    List.fold_right indices ~init:suffix ~f:(fun index rest ->
        Subscript index :: rest) in
  match base with
  | LVariable variable -> {variable; path}
  | LTupleProjection (inner, field) ->
      location_of_lvalue inner (TupleField field :: path)

let%test_unit "location_of_lvalue keeps the path of t[2, 3].1[4]" =
  let i = Index.Single (Expr.Helpers.int 2)
  and j = Index.Single (Expr.Helpers.int 3)
  and k = Index.Single (Expr.Helpers.int 4) in
  let lhs = Stmt.Pattern.(LTupleProjection ((LVariable "t", [i; j]), 1), [k]) in
  assert (
    location_of_lvalue lhs []
    = { variable= "t"
      ; path= [Subscript i; Subscript j; TupleField 1; Subscript k] })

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
        let path =
          List.fold_right indices ~init:path ~f:(fun index rest ->
              Subscript index :: rest) in
        collect_selection base path
    | _ ->
        (* A computed base or a subscript into a slice has no single base path.
           Visiting the operands preserves the base slice and subscript
           reads. *)
        Expr.Pattern.fold collect_expr_reads reads expr.pattern in
  match expr.pattern with
  | Var variable -> {variable; path= []} :: reads
  | Indexed _ -> collect_selection expr []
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

type parity = Even | Odd | Unknown

let rec may_indices_overlap (first_index : Expr.Typed.t Index.t)
    (second_index : Expr.Typed.t Index.t) : bool =
  let open Expr.Helpers in
  let may_be_less_or_equal x y =
    match (int_literal_value x, int_literal_value y) with
    | Some i, Some j -> i <= j
    | None, _ | _, None -> true in
  match (first_index, second_index) with
  | Single {pattern= Lit (Int, x); _}, Single {pattern= Lit (Int, y); _} -> (
      match (Int.of_string_opt x, Int.of_string_opt y) with
      | Some i, Some j -> i = j
      | _ -> true)
  | Single first, Single second -> (
      let rec infer_even_or_odd (expr : Expr.Typed.t) =
        match expr.pattern with
        | Lit (Int, digits) -> (
            match Int.of_string_opt digits with
            | Some n -> if n mod 2 = 0 then Even else Odd
            | None -> Unknown)
        | FunApp (Operator (PPlus | PMinus), [x]) -> infer_even_or_odd x
        | FunApp (Operator (Plus | Minus), [x; y]) -> (
            match (infer_even_or_odd x, infer_even_or_odd y) with
            | Even, Even | Odd, Odd -> Even
            | Even, Odd | Odd, Even -> Odd
            | Unknown, _ | _, Unknown -> Unknown)
        | FunApp (Operator Times, [x; y]) -> (
            match (infer_even_or_odd x, infer_even_or_odd y) with
            | Even, _ | _, Even -> Even
            | Odd, Odd -> Odd
            | _ -> Unknown)
        | _ -> Unknown in
      match (infer_even_or_odd first, infer_even_or_odd second) with
      | Even, Odd | Odd, Even -> false
      | _ -> true)
  | MultiIndex array, other | other, MultiIndex array -> (
      match array_literal_elements array with
      | Some elements ->
          List.exists elements ~f:(fun e ->
              may_indices_overlap (Single e) other)
      | None ->
          (* An unknown index array can select any element. *)
          may_indices_overlap All other)
  | All, All
   |All, Single _
   |All, Upfrom _
   |Single _, All
   |Upfrom _, All
   |Upfrom _, Upfrom _ ->
      true
  (* v[:] and v[2:4] *)
  | All, Between (lo, hi) | Between (lo, hi), All -> may_be_less_or_equal lo hi
  (* v[3] and v[2:] *)
  | Single i, Upfrom lo | Upfrom lo, Single i -> may_be_less_or_equal lo i
  (* v[3] and v[2:4] *)
  | Single i, Between (lo, hi) | Between (lo, hi), Single i ->
      may_be_less_or_equal lo hi && may_be_less_or_equal lo i
      && may_be_less_or_equal i hi
  (* v[4:] and v[2:4] *)
  | Upfrom start, Between (lo, hi) | Between (lo, hi), Upfrom start ->
      may_be_less_or_equal lo hi && may_be_less_or_equal start hi
  (* v[2:4] and v[4:6] *)
  | Between (lo1, hi1), Between (lo2, hi2) ->
      may_be_less_or_equal lo1 hi1
      && may_be_less_or_equal lo2 hi2
      && may_be_less_or_equal lo1 hi2
      && may_be_less_or_equal lo2 hi1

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
