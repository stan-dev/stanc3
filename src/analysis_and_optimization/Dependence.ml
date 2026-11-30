open Std
open Middle

type access_step = Subscript of Expr.Typed.t Index.t | TupleField of int
type access_path = access_step list
type location = {variable: string; path: access_path}
type accesses = {reads: location list; writes: location list}

let pp_access_path pp_expr ppf path =
  let pp_indices reversed = Index.pp_indices pp_expr ppf (List.rev reversed) in
  let rec pp_steps indices = function
    | Subscript index :: rest -> pp_steps (index :: indices) rest
    | TupleField field :: rest ->
        pp_indices indices;
        Fmt.pf ppf ".%d" field;
        pp_steps [] rest
    | [] -> pp_indices indices in
  pp_steps [] path

let%expect_test
    "pp_access_path groups consecutive subscripts before a tuple field" =
  let single i = Subscript (Index.Single (Expr.Helpers.int i)) in
  Fmt.pr "t%a@."
    (pp_access_path Expr.Typed.pp)
    [single 1; single 2; TupleField 3; single 4];
  [%expect {| t[1, 2].3[4] |}]

module Location = struct
  let same_var (first : location) (second : location) =
    String.equal first.variable second.variable
end

let%test_unit "same_var compares only the base variable" =
  let x = {variable= "x"; path= [TupleField 1]} in
  assert (Location.same_var x {variable= "x"; path= [TupleField 2]});
  assert (not (Location.same_var x {variable= "y"; path= [TupleField 1]}))

let empty = {reads= []; writes= []}

let add_read (read_location : location) (collected_accesses : accesses) =
  {collected_accesses with reads= read_location :: collected_accesses.reads}

let%test_unit "add_read preserves an existing write" =
  let x =
    {variable= "x"; path= [Subscript (Index.Single (Expr.Helpers.int 2))]} in
  let y = {variable= "y"; path= []} in
  assert (add_read x {reads= []; writes= [y]} = {reads= [x]; writes= [y]})

let add_write (write_location : location) (collected_accesses : accesses) =
  {collected_accesses with writes= write_location :: collected_accesses.writes}

let%test_unit "add_write preserves an existing read" =
  let x =
    {variable= "x"; path= [Subscript (Index.Single (Expr.Helpers.int 2))]} in
  let y = {variable= "y"; path= []} in
  assert (add_write x {reads= [y]; writes= []} = {reads= [y]; writes= [x]})

let target = {variable= "target"; path= []}

let add_read_write (updated_location : location) (collected_accesses : accesses)
    =
  collected_accesses |> add_read updated_location |> add_write updated_location

let%test_unit "add_read_write records target on both sides of an update" =
  assert (add_read_write target empty = {reads= [target]; writes= [target]})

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

let rec collect_expr_accesses (collected_accesses : accesses)
    (expr : Expr.Typed.t) =
  let rec collect_selection (base : Expr.Typed.t) path =
    match base.pattern with
    | Var variable ->
        List.fold_left path
          ~init:(add_read {variable; path} collected_accesses)
          ~f:(fun accesses -> function
            | Subscript index -> Index.fold collect_expr_accesses accesses index
            | TupleField _ -> accesses)
    | TupleProjection (base, field) ->
        collect_selection base (TupleField field :: path)
    | Indexed (base, indices)
      when List.is_empty path || List.for_all indices ~f:Index.is_single ->
        collect_selection base (prepend_subscripts indices path)
    | _ ->
        (* A computed base or a subscript into a slice has no single base path.
           Visiting the operands preserves the base slice and subscript
           reads. *)
        Expr.Pattern.fold collect_expr_accesses collected_accesses expr.pattern
  in
  match expr.pattern with
  | Var variable -> add_read {variable; path= []} collected_accesses
  | Indexed (base, indices) ->
      collect_selection base (prepend_subscripts indices [])
  | TupleProjection (base, field) -> collect_selection base [TupleField field]
  | FunApp (StanLib (_, FnTarget), []) -> add_read target collected_accesses
  | FunApp (kind, _) when Fun_kind.may_update_target kind ->
      Expr.Pattern.fold collect_expr_accesses collected_accesses expr.pattern
      |> add_read_write target
  | Lit _ | FunApp _ | TernaryIf _ | EAnd _ | EOr _ | Promotion _ ->
      Expr.Pattern.fold collect_expr_accesses collected_accesses expr.pattern

let%test_unit "collect_expr_accesses reads both a[i] and i" =
  let index = Index.Single (Expr.Helpers.variable "i") in
  let a =
    Expr.{pattern= Var "a"; meta= {Typed.Meta.empty with type_= UArray UInt}}
  in
  let read = Expr.Helpers.add_int_index a index in
  let accesses = collect_expr_accesses empty read in
  assert (
    Set.Poly.equal
      (Set.Poly.of_list accesses.reads)
      (Set.Poly.of_list
         [{variable= "a"; path= [Subscript index]}; {variable= "i"; path= []}]));
  assert (accesses.writes = [])

let collect_accesses (stmt : (Expr.Typed.t, 'substatement) Stmt.Pattern.t) =
  let expression_accesses =
    Stmt.Pattern.fold collect_expr_accesses Fun.const empty stmt in
  match stmt with
  | Assignment (lhs, _, _) ->
      add_write (location_of_lvalue lhs []) expression_accesses
  | Decl {decl_id; _} ->
      add_write {variable= decl_id; path= []} expression_accesses
  | For {loopvar; _} ->
      add_write {variable= loopvar; path= []} expression_accesses
  | TargetPE _ | JacobianPE _ -> add_read_write target expression_accesses
  | NRFunApp (kind, _) when Fun_kind.may_update_target kind ->
      add_read_write target expression_accesses
  | _ -> expression_accesses

(* v[2 * i] and v[2 * j + 1] cannot select the same element. The first index is
   always even (Some 0) and the second always odd (Some 1). Working modulo 2
   lets us check this without overflowing on intermediate sums or products. None
   means we couldn't determine whether the index is even or odd. *)
let rec integer_parity (expr : Expr.Typed.t) =
  match expr.pattern with
  | Lit (Int, _) ->
      Option.map (Expr.Helpers.int_literal_value expr) ~f:(fun value ->
          abs (value mod 2))
  | FunApp (Operator (PPlus | PMinus), [operand]) -> integer_parity operand
  | FunApp (Operator (Plus | Minus), [left; right]) -> (
      match (integer_parity left, integer_parity right) with
      | Some left_parity, Some right_parity ->
          Some ((left_parity + right_parity) mod 2)
      | None, _ | _, None -> None)
  | FunApp (Operator Times, [left; right]) -> (
      match (integer_parity left, integer_parity right) with
      | Some 0, _ | _, Some 0 -> Some 0
      | Some left_parity, Some right_parity -> Some (left_parity * right_parity)
      | None, _ | _, None -> None)
  | Var _ | Indexed _ | TupleProjection _ | FunApp _ | TernaryIf _ | Lit _
   |EAnd _ | EOr _ | Promotion _ ->
      None

let%test_unit "integer_parity of 2*k, 2*k+1 and k" =
  let open Expr.Helpers in
  let k = variable "k" in
  let even = binop (int 2) Times k in
  assert (integer_parity even = Some 0);
  assert (integer_parity (binop even Plus (int 1)) = Some 1);
  assert (integer_parity k = None)

let may_equal_int first_expr second_expr =
  if Expr.Helpers.compare_ignore_meta first_expr second_expr = 0 then true
  else
    match
      ( Expr.Helpers.int_literal_value first_expr
      , Expr.Helpers.int_literal_value second_expr )
    with
    | Some first_value, Some second_value -> first_value = second_value
    | Some _, None | None, Some _ | None, None -> (
        match (integer_parity first_expr, integer_parity second_expr) with
        | Some first_parity, Some second_parity -> first_parity = second_parity
        | Some _, None | None, Some _ | None, None -> true)

let%test_unit "may_equal_int compares literals and parity" =
  let open Expr.Helpers in
  let even = binop (int 2) Times (variable "k") in
  assert (may_equal_int (int 4) (int 4));
  assert (not (may_equal_int (int 2) (int 4)));
  assert (not (may_equal_int even (int 3)));
  assert (may_equal_int even (int 4))

let may_be_less_or_equal first_expr second_expr =
  match
    ( Expr.Helpers.int_literal_value first_expr
    , Expr.Helpers.int_literal_value second_expr )
  with
  | Some first_value, Some second_value -> first_value <= second_value
  | Some _, None | None, Some _ | None, None -> true

let%test_unit "may_be_less_or_equal allows equal and unknown bounds" =
  let open Expr.Helpers in
  assert (may_be_less_or_equal (int 2) (int 2));
  assert (not (may_be_less_or_equal (int 3) (int 2)));
  assert (may_be_less_or_equal (variable "i") (int 2))

let is_definitely_empty_index = function
  | Index.Between (lower, upper) -> not (may_be_less_or_equal lower upper)
  | MultiIndex array_expr -> (
      match Expr.Helpers.array_literal_elements array_expr with
      | Some [] -> true
      | _ -> false)
  | All | Single _ | Upfrom _ -> false

let%test_unit
    "is_definitely_empty_index recognizes reversed ranges and empty arrays" =
  let open Expr.Helpers in
  assert (is_definitely_empty_index (Between (int 3, int 2)));
  assert (not (is_definitely_empty_index (Between (int 2, int 2))));
  assert (not (is_definitely_empty_index (Between (variable "i", variable "j"))));
  let empty_indices =
    internal_funapp FnMakeArray []
      {Expr.Typed.Meta.empty with type_= UArray UInt} in
  assert (is_definitely_empty_index (MultiIndex empty_indices))

let rec may_indices_overlap (first_index : Expr.Typed.t Index.t)
    (second_index : Expr.Typed.t Index.t) : bool =
  if
    is_definitely_empty_index first_index
    || is_definitely_empty_index second_index
  then false
  else
    match first_index with
    | All -> true
    | Single first_value -> (
        match second_index with
        | All -> true
        | Single second_value -> may_equal_int first_value second_value
        | Upfrom lower -> may_be_less_or_equal lower first_value
        | Between (lower, upper) ->
            may_be_less_or_equal lower first_value
            && may_be_less_or_equal first_value upper
        | MultiIndex second_array ->
            array_may_overlap_index second_array first_index)
    | Upfrom first_lower -> (
        match second_index with
        | All -> true
        | Single second_value -> may_be_less_or_equal first_lower second_value
        | Upfrom _ ->
            (* If v[i:] and v[j:] are both nonempty, both include the last
               element of v. *)
            true
        | Between (_, second_upper) ->
            may_be_less_or_equal first_lower second_upper
        | MultiIndex second_array ->
            array_may_overlap_index second_array first_index)
    | Between (first_lower, first_upper) -> (
        match second_index with
        | All -> true
        | Single second_value ->
            may_be_less_or_equal first_lower second_value
            && may_be_less_or_equal second_value first_upper
        | Upfrom second_lower -> may_be_less_or_equal second_lower first_upper
        | Between (second_lower, second_upper) ->
            may_be_less_or_equal second_lower first_upper
            && may_be_less_or_equal first_lower second_upper
        | MultiIndex second_array ->
            array_may_overlap_index second_array first_index)
    | MultiIndex first_array -> (
        match second_index with
        | All -> true
        | Single _ -> array_may_overlap_index first_array second_index
        | Upfrom _ -> array_may_overlap_index first_array second_index
        | Between (_, _) -> array_may_overlap_index first_array second_index
        | MultiIndex _ -> array_may_overlap_index first_array second_index)

and array_may_overlap_index (array_expr : Expr.Typed.t)
    (other_index : Expr.Typed.t Index.t) =
  match Expr.Helpers.array_literal_elements array_expr with
  | None ->
      (* For v[idx] we don't know which elements idx selects until runtime. *)
      true
  | Some elements ->
      List.exists elements ~f:(fun element ->
          may_indices_overlap (Index.Single element) other_index)

let%test_unit "may_indices_overlap includes a shared endpoint" =
  let open Expr.Helpers in
  let range = Index.Between (int 1, int 2) in
  assert (may_indices_overlap range (Single (int 2)));
  assert (not (may_indices_overlap range (Single (int 3))))

let%test_unit "array_may_overlap_index checks each element" =
  let open Expr.Helpers in
  let indices = array_expr [int 2; int 4] in
  assert (not (array_may_overlap_index indices (Single (int 3))));
  assert (array_may_overlap_index indices (Single (int 4)))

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
