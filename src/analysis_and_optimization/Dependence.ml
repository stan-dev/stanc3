open Std
open Middle

type access_step = Subscript of Expr.Typed.t Index.t | TupleField of int
type 'e distance = Independent | Distance of 'e
type location = {variable: string; path: access_step list}
type accesses = {reads: location list; writes: location list}

module Location = struct
  let same_var (first : location) (second : location) : bool =
    String.equal first.variable second.variable
end

let variables_of ?(init = Set.Poly.empty) (locations : location list) :
    string Set.Poly.t =
  List.fold_left locations ~init ~f:(fun variables location ->
      Set.Poly.add location.variable variables)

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
  | FunApp ((UserDefined (_, FnTarget) | StanLib (_, FnTarget)), _) ->
      Expr.Pattern.fold collect_expr_reads
        ({variable= "target"; path= []} :: reads)
        expr.pattern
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
  let expr_reads = Stmt.Pattern.fold collect_expr_reads Fun.const [] stmt in
  let reads =
    match stmt with
    | NRFunApp ((UserDefined (_, FnTarget) | StanLib (_, FnTarget)), _) ->
        {variable= "target"; path= []} :: expr_reads
    | _ -> expr_reads in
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

(** Write [expr] as [base + offset] for an integer literal [offset]: [i + 2] and
    [2 + i] give [(i, 2)], [i - 2] gives [(i, -2)], other [expr] [(expr, 0)]. *)
let split_offset (expr : Expr.Typed.t) : Expr.Typed.t * int =
  match expr.pattern with
  | FunApp (Operator Plus, [base; {pattern= Lit (Int, n); _}])
   |FunApp (Operator Plus, [{pattern= Lit (Int, n); _}; base]) ->
      (base, Int.of_string n)
  | FunApp (Operator Minus, [base; {pattern= Lit (Int, n); _}]) ->
      (base, -Int.of_string n)
  | _ -> (expr, 0)

(** Whether [x <= y] can hold; [false] means [x <= y] never holds. Each variable
    in [immutable_vars] has the same value in [x] and [y]. *)
let may_be_less_or_equal (immutable_vars : string Set.Poly.t) (x : Expr.Typed.t)
    (y : Expr.Typed.t) : bool =
  match (x.pattern, y.pattern) with
  (* n <= m for two literals: compare the values. *)
  | Expr.Pattern.Lit (Int, n), Lit (Int, m) ->
      Int.of_string n <= Int.of_string m
  (* n <= i % d: i % d is at most d - 1, so this fails when n >= d. *)
  | Lit (Int, n), FunApp (Operator Modulo, [_; {pattern= Lit (Int, d); _}]) ->
      let divisor = Int.of_string d in
      divisor <= 0 || Int.of_string n < divisor
  (* n <= (i % d) + 1: the right side is at most d, so this fails when n > d. *)
  | ( Lit (Int, n)
    , FunApp
        ( Operator Plus
        , [ { pattern= FunApp (Operator Modulo, [_; {pattern= Lit (Int, d); _}])
            ; _ }; {pattern= Lit (Int, "1"); _} ] ) ) ->
      let divisor = Int.of_string d in
      divisor <= 0 || Int.of_string n <= divisor
  (* With fixed variables, i + m <= i + n holds exactly when m <= n. *)
  | _ ->
      let x_base, x_offset = split_offset x in
      let y_base, y_offset = split_offset y in
      x_offset <= y_offset
      || Expr.Helpers.compare_ignore_meta x_base y_base <> 0
      || Mir_utils.cannot_duplicate_expr x_base
      || not
           (Set.Poly.subset
              (Mir_utils.expr_var_names_set x_base)
              immutable_vars)

(** Determine how two array indices may overlap in a loop over [loopvar]. This
    function is a set of heuristics for deducing whether two [Index.t] can ever
    overlap. [immutable_vars] holds the variables that have the same values at
    both accesses. i.e. when comparing [i] and [i + 1], can the caller promise
    that `i` has not changed between the uses of [i]. The loop variable always
    changes.

    The result reads as follows, with the first index used in iteration [n]:
    - [None]: The indices may select a common element at any distance, or the
      heuristics cannot tell. For example, [v[n]] and [v[3]], or [v[k]] and
      [v[k]].
    - [Some Independent]: the two indices never select a common element. For
      example, [v[k]] and [v[k + 1]] with [k] immutable, or [v[1]] and [v[2]].
    - [Some (Distance d)]: the indices select a common element only when the
      second index is used in iteration [n + d]. For example, [v[n]] and
      [v[n + 1]] give [Distance -1], because the second index [v[n + 1]] reaches
      element [n] one iteration earlier. [Distance 0] means they meet only
      within one iteration. *)
let rec may_indices_overlap (loopvar : string)
    (immutable_vars : string Set.Poly.t) (first_index : Expr.Typed.t Index.t)
    (second_index : Expr.Typed.t Index.t) : Expr.Typed.t distance option =
  let open Expr.Helpers in
  let fixed_vars = Set.Poly.remove loopvar immutable_vars in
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
  let loop_index = variable loopvar in
  match
    (collapse_singleton_range first_index, collapse_singleton_range second_index)
  with
  | Single first, Single second
    when compare_ignore_meta (fst (split_offset first)) loop_index = 0
         && compare_ignore_meta (fst (split_offset second)) loop_index = 0 ->
      Some
        (Distance (int (snd (split_offset first) - snd (split_offset second))))
  | All, All
   |All, Single _
   |All, Upfrom _
   |Single _, All
   |Upfrom _, All
   |Upfrom _, Upfrom _ ->
      None
  | Single {pattern= Lit (Int, x); _}, Single {pattern= Lit (Int, y); _} ->
      if Int.of_string x = Int.of_string y then None else Some Independent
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
      if
        not
          (may_be_less_or_equal fixed_vars first second
          && may_be_less_or_equal fixed_vars second first)
      then Some Independent
      else
        match (infer_even_or_odd first, infer_even_or_odd second) with
        | Even, Odd | Odd, Even -> Some Independent
        | Even, Even | Odd, Odd -> None
        | Unknown, _ | _, Unknown ->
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
            if
              x_flipped = y_flipped
              || compare_ignore_meta x y <> 0
              || Mir_utils.cannot_duplicate_expr x
              || not
                   (Set.Poly.subset (Mir_utils.expr_var_names_set x) fixed_vars)
            then None
            else Some Independent)
  (* v[3] and v[2:] *)
  | Single i, Upfrom lo | Upfrom lo, Single i ->
      if may_be_less_or_equal fixed_vars lo i then None else Some Independent
  (* v[3] and v[2:4] *)
  | Single i, Between (lo, hi) | Between (lo, hi), Single i ->
      if
        may_be_less_or_equal (Mir_utils.expr_var_names_set lo) lo hi
        && may_be_less_or_equal fixed_vars lo i
        && may_be_less_or_equal fixed_vars i hi
      then None
      else Some Independent
  | ( MultiIndex {pattern= FunApp (CompilerInternal FnMakeArray, elements); _}
    , other )
   |( other
    , MultiIndex {pattern= FunApp (CompilerInternal FnMakeArray, elements); _} )
    ->
      if
        List.exists elements ~f:(fun e ->
            may_indices_overlap loopvar immutable_vars (Single e) other
            <> Some Independent)
      then None
      else Some Independent
  (* An unknown index array can select any element. *)
  | MultiIndex _, other | other, MultiIndex _ ->
      may_indices_overlap loopvar immutable_vars All other
  (* v[:] and v[2:4] *)
  | All, Between (lo, hi) | Between (lo, hi), All ->
      (* Both bounds of this one slice see the same variable values. *)
      if may_be_less_or_equal (Mir_utils.expr_var_names_set lo) lo hi then None
      else Some Independent
  (* v[4:] and v[2:4] *)
  | Upfrom start, Between (lo, hi) | Between (lo, hi), Upfrom start ->
      if
        may_be_less_or_equal (Mir_utils.expr_var_names_set lo) lo hi
        && may_be_less_or_equal fixed_vars start hi
      then None
      else Some Independent
  (* v[2:4] and v[4:6] *)
  | Between (lo1, hi1), Between (lo2, hi2) ->
      if
        may_be_less_or_equal (Mir_utils.expr_var_names_set lo1) lo1 hi1
        && may_be_less_or_equal (Mir_utils.expr_var_names_set lo2) lo2 hi2
        && may_be_less_or_equal fixed_vars lo1 hi2
        && may_be_less_or_equal fixed_vars lo2 hi1
      then None
      else Some Independent

let rec may_overlap (loopvar : string) (immutable_vars : string Set.Poly.t)
    (first_path : access_step list) (second_path : access_step list) :
    Expr.Typed.t distance option =
  match (first_path, second_path) with
  | Subscript first_index :: first_tail, Subscript second_index :: second_tail
    -> (
      match
        may_indices_overlap loopvar immutable_vars first_index second_index
      with
      | Some Independent -> Some Independent
      | head -> (
          match
            (head, may_overlap loopvar immutable_vars first_tail second_tail)
          with
          | Some Independent, _ | _, Some Independent -> Some Independent
          | None, rest | rest, None -> rest
          | ( Some (Distance {pattern= Lit (Int, head_distance); _})
            , Some (Distance {pattern= Lit (Int, rest_distance); _}) )
            when Int.of_string head_distance <> Int.of_string rest_distance ->
              Some Independent
          | Some (Distance _), Some (Distance _) -> head))
  | TupleField first :: first_tail, TupleField second :: second_tail ->
      if first = second then
        may_overlap loopvar immutable_vars first_tail second_tail
      else Some Independent
  (* One access covers the whole of the other. *)
  | [], _ | _, [] -> None
  (* Not expected: the paths of one variable agree in kind at each depth. [None]
     is the conservative answer. *)
  | Subscript _ :: _, TupleField _ :: _ | TupleField _ :: _, Subscript _ :: _ ->
      None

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
