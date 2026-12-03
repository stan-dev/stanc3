open Std
open Middle

type access_step = Subscript of Expr.Typed.t Index.t | TupleField of int
type location = {variable: string; path: access_step list}
type accesses = {reads: location list; writes: location list}

module Location = struct
  let same_var (first : location) (second : location) : bool =
    String.equal first.variable second.variable
end

let rec collect_expr_reads reads (expr : Expr.Typed.t) : location list =
  let rec collect_selection (base : Expr.Typed.t) (path : access_step list) :
      location list =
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
    | _ -> Expr.Pattern.fold collect_expr_reads reads expr.pattern in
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

let collect_accesses (stmt : (Expr.Typed.t, 'substatement) Stmt.Pattern.t) :
    accesses =
  let reads = Stmt.Pattern.fold collect_expr_reads Fun.const [] stmt in
  let writes =
    let rec location_of_lvalue
        ((base, indices) : Expr.Typed.t Stmt.Pattern.lvalue)
        (suffix : access_step list) : location =
      let path =
        List.fold_right indices ~init:suffix ~f:(fun index rest ->
            Subscript index :: rest) in
      match base with
      | LVariable variable -> {variable; path}
      | LTupleProjection (inner, field) ->
          location_of_lvalue inner (TupleField field :: path) in
    match stmt with
    | Assignment ((lhs : Expr.Typed.t Stmt.Pattern.lvalue), _, _) ->
        [location_of_lvalue lhs []]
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

(** Determine whether two array indices may overlap. This function is a set of
    heuristics for deducing whether two [Index.t] can ever overlap. [~immutable]
    should be set to [true] when the variables used by the indices have the same
    values at both accesses. i.e. when comparing [i] and [i + 1], can the caller
    promise that `i` has not changed between the uses of [i]. *)
let rec may_indices_overlap ?(immutable = false)
    (first_index : Expr.Typed.t Index.t) (second_index : Expr.Typed.t Index.t) :
    bool =
  let open Expr.Helpers in
  let may_be_less_or_equal ~immutable (x : Expr.Typed.t) (y : Expr.Typed.t) :
      bool =
    match (x.pattern, y.pattern) with
    (* 6 <= 7 *)
    | Expr.Pattern.Lit (Int, i), Lit (Int, j) ->
        Int.of_string i <= Int.of_string j
    (* 7 <= (i % 4) *)
    | Lit (Int, n), FunApp (Operator Modulo, [_; {pattern= Lit (Int, d); _}]) ->
        let divisor = Int.of_string d in
        divisor <= 0 || Int.of_string n < divisor
    (* 7 <= ((i % 4) + 1) *)
    | ( Lit (Int, n)
      , FunApp
          ( Operator Plus
          , [ { pattern=
                  FunApp (Operator Modulo, [_; {pattern= Lit (Int, d); _}])
              ; _ }; {pattern= Lit (Int, "1"); _} ] ) ) ->
        let divisor = Int.of_string d in
        divisor <= 0 || Int.of_string n <= divisor
    (* (i + 6) <= (i + 7), including 6 + i and 7 + i *)
    | ( FunApp
          ( Operator Plus
          , ([a; {pattern= Lit (Int, m); _}] | [{pattern= Lit (Int, m); _}; a])
          )
      , FunApp
          ( Operator Plus
          , ([b; {pattern= Lit (Int, n); _}] | [{pattern= Lit (Int, n); _}; b])
          ) )
      when immutable ->
        Int64.of_string m <= Int64.of_string n
        || compare_ignore_meta a b <> 0
        || Mir_utils.cannot_duplicate_expr a
    (* (i + 6) <= (i - 7) or (6 + i) <= (i - 7) *)
    | ( FunApp
          ( Operator Plus
          , ([a; {pattern= Lit (Int, m); _}] | [{pattern= Lit (Int, m); _}; a])
          )
      , FunApp (Operator Minus, [b; {pattern= Lit (Int, n); _}]) )
      when immutable ->
        Int64.of_string m <= Int64.neg (Int64.of_string n)
        || compare_ignore_meta a b <> 0
        || Mir_utils.cannot_duplicate_expr a
    (* (i - 6) <= (i + 7) or (i - 6) <= (7 + i) *)
    | ( FunApp (Operator Minus, [a; {pattern= Lit (Int, m); _}])
      , FunApp
          ( Operator Plus
          , ([b; {pattern= Lit (Int, n); _}] | [{pattern= Lit (Int, n); _}; b])
          ) )
      when immutable ->
        Int64.neg (Int64.of_string m) <= Int64.of_string n
        || compare_ignore_meta a b <> 0
        || Mir_utils.cannot_duplicate_expr a
    (* (i - 6) <= (i - 7) *)
    | ( FunApp (Operator Minus, [a; {pattern= Lit (Int, m); _}])
      , FunApp (Operator Minus, [b; {pattern= Lit (Int, n); _}]) )
      when immutable ->
        Int64.of_string m >= Int64.of_string n
        || compare_ignore_meta a b <> 0
        || Mir_utils.cannot_duplicate_expr a
    (* (i - 7) <= i *)
    | FunApp (Operator Minus, [base; {pattern= Lit (Int, n); _}]), _
      when immutable ->
        Int64.of_string n >= 0L
        || compare_ignore_meta base y <> 0
        || Mir_utils.cannot_duplicate_expr base
    (* i <= (i - 7) *)
    | _, FunApp (Operator Minus, [base; {pattern= Lit (Int, n); _}])
      when immutable ->
        Int64.of_string n <= 0L
        || compare_ignore_meta x base <> 0
        || Mir_utils.cannot_duplicate_expr x
    (* (i + 7) <= i || (7 + i) <= i *)
    | FunApp (Operator Plus, [base; {pattern= Lit (Int, n); _}]), _
     |FunApp (Operator Plus, [{pattern= Lit (Int, n); _}; base]), _
      when immutable ->
        Int64.of_string n <= 0L
        || compare_ignore_meta base y <> 0
        || Mir_utils.cannot_duplicate_expr base
    (* i <= (i + 7) || i <= (7 + i) *)
    | _, FunApp (Operator Plus, [base; {pattern= Lit (Int, n); _}])
     |_, FunApp (Operator Plus, [{pattern= Lit (Int, n); _}; base])
      when immutable ->
        Int64.of_string n >= 0L
        || compare_ignore_meta x base <> 0
        || Mir_utils.cannot_duplicate_expr x
    (* Assume x <= y is possible in all remaining cases. *)
    | _ -> true in
  (* v[i:i] selects v[i]. Two RNG calls in the bounds can yield different
     values. *)
  let collapse_singleton_range (index : Expr.Typed.t Index.t) :
      Expr.Typed.t Index.t =
    match index with
    | Between (lo, hi) ->
        if
          compare_ignore_meta lo hi = 0
          && not (Mir_utils.cannot_duplicate_expr lo)
        then Single lo
        else index
    | All | Single _ | Upfrom _ | MultiIndex _ -> index in
  match
    (collapse_singleton_range first_index, collapse_singleton_range second_index)
  with
  | All, All
   |All, Single _
   |All, Upfrom _
   |Single _, All
   |Upfrom _, All
   |Upfrom _, Upfrom _ ->
      true
  | Single {pattern= Lit (Int, x); _}, Single {pattern= Lit (Int, y); _} ->
      Int.of_string x = Int.of_string y
  | Single first, Single second -> (
      let rec infer_even_or_odd (expr : Expr.Typed.t) : parity =
        match expr.pattern with
        | Lit (Int, digits) ->
            if Int.of_string digits mod 2 = 0 then Even else Odd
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
      may_be_less_or_equal ~immutable first second
      && may_be_less_or_equal ~immutable second first
      &&
      match (infer_even_or_odd first, infer_even_or_odd second) with
      | Even, Odd | Odd, Even -> false
      | Even, Even | Odd, Odd -> true
      | Unknown, _ | _, Unknown ->
          if not immutable then true
          else
            (* x % 2 has the parity of x. Adding or subtracting an odd literal
               flips it, as in (i % 2) + 1 versus i. *)
            let rec parity_term (expr : Expr.Typed.t) : Expr.Typed.t * bool =
              match expr.pattern with
              | FunApp (Operator Modulo, [x; {pattern= Lit (Int, "2"); _}]) ->
                  parity_term x
              | FunApp (Operator (Plus | Minus), [x; {pattern= Lit (Int, n); _}])
               |FunApp (Operator Plus, [{pattern= Lit (Int, n); _}; x]) ->
                  let base, flipped = parity_term x in
                  if Int.of_string n mod 2 = 0 then (base, flipped)
                  else (base, not flipped)
              | _ -> (expr, false) in
            let x, x_flipped = parity_term first
            and y, y_flipped = parity_term second in
            x_flipped = y_flipped
            || compare_ignore_meta x y <> 0
            || Mir_utils.cannot_duplicate_expr x)
  (* v[3] and v[2:] *)
  | Single i, Upfrom lo | Upfrom lo, Single i ->
      may_be_less_or_equal ~immutable lo i
  (* v[3] and v[2:4] *)
  | Single i, Between (lo, hi) | Between (lo, hi), Single i ->
      may_be_less_or_equal ~immutable:true lo hi
      && may_be_less_or_equal ~immutable lo i
      && may_be_less_or_equal ~immutable i hi
  | MultiIndex array, other | other, MultiIndex array -> (
      match array_literal_elements array with
      | Some elements ->
          List.exists elements ~f:(fun e ->
              may_indices_overlap ~immutable (Single e) other)
      | None ->
          (* An unknown index array can select any element. *)
          may_indices_overlap ~immutable All other)
  (* v[:] and v[2:4] *)
  | All, Between (lo, hi) | Between (lo, hi), All ->
      (* Both bounds of this one slice see the same variable values. *)
      may_be_less_or_equal ~immutable:true lo hi
  (* v[4:] and v[2:4] *)
  | Upfrom start, Between (lo, hi) | Between (lo, hi), Upfrom start ->
      may_be_less_or_equal ~immutable:true lo hi
      && may_be_less_or_equal ~immutable start hi
  (* v[2:4] and v[4:6] *)
  | Between (lo1, hi1), Between (lo2, hi2) ->
      may_be_less_or_equal ~immutable:true lo1 hi1
      && may_be_less_or_equal ~immutable:true lo2 hi2
      && may_be_less_or_equal ~immutable lo1 hi2
      && may_be_less_or_equal ~immutable lo2 hi1

let rec may_overlap (first_path : access_step list)
    (second_path : access_step list) : bool =
  match (first_path, second_path) with
  | Subscript first_index :: first_tail, Subscript second_index :: second_tail
    ->
      may_indices_overlap first_index second_index
      && may_overlap first_tail second_tail
  | TupleField first :: first_tail, TupleField second :: second_tail ->
      first = second && may_overlap first_tail second_tail
  | _ -> true

let rec is_path_overwritten (written_vars : string Set.Poly.t)
    (previous_path : access_step list) (write_path : access_step list) : bool =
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
