open Std
open Middle
open Mir_utils

type loop_facts =
  { loopvar: string
  ; immutable_vars: string Set.Poly.t
  ; accumulators: string Set.Poly.t
  ; body_accesses: Dependence.accesses
  ; has_early_exit: bool }

type body_split =
  { hoisted_reversed: Stmt.Located.t list
        (** Statements moved in front of the loop so far, last moved first. *)
  ; residual_accesses: Dependence.accesses
        (** Accesses of the statements kept in the loop so far. *)
  ; passed_early_exit: bool
        (** The walk went past a [break], [continue] or [return]. Every later
            statement stays in the loop. *)
  ; hoisted_needs_one_trip: bool
        (** Some moved statement does not read the loop variable, so the moved
            statements are only right when the loop runs at least once. *) }

let append_accesses (first : Dependence.accesses) (second : Dependence.accesses)
    : Dependence.accesses =
  {reads= first.reads @ second.reads; writes= first.writes @ second.writes}

let rec subtree_accesses (stmt : Stmt.Located.t) : Dependence.accesses =
  Stmt.Pattern.fold Fun.const
    (fun accesses inner -> append_accesses (subtree_accesses inner) accesses)
    (Dependence.collect_accesses stmt.pattern)
    stmt.pattern

let variables_of (locations : Dependence.location list) : string Set.Poly.t =
  Set.Poly.of_list
    (List.map locations ~f:(fun (location : Dependence.location) ->
         location.variable))

(** Collect the variables [stmt] increments ([s = s + e], [target += e]) and
    those accessed any other way. An accumulator is in the first set only. *)
let rec incremented_and_other_vars
    ((incremented, accessed_otherwise) : string Set.Poly.t * string Set.Poly.t)
    (stmt : Stmt.Located.t) : string Set.Poly.t * string Set.Poly.t =
  let vars_after_stmt =
    match stmt.pattern with
    | Assignment
        ( (LVariable accumulator, [])
        , (UInt | UReal)
        , { pattern=
              FunApp
                (Operator (Plus | Minus), [{pattern= Var operand; _}; increment])
          ; _ } )
      when String.equal accumulator operand ->
        ( Set.Poly.add accumulator incremented
        , Set.Poly.union accessed_otherwise
            (variables_of (Dependence.collect_expr_reads [] increment)) )
    | TargetPE _ | JacobianPE _
     |NRFunApp ((UserDefined (_, FnJacobian) | StanLib (_, FnJacobian)), _) ->
        ( Set.Poly.add "target" incremented
        , Set.Poly.union accessed_otherwise
            (variables_of (Dependence.collect_accesses stmt.pattern).reads) )
    | other_pattern ->
        let own_accesses = Dependence.collect_accesses other_pattern in
        ( incremented
        , Set.Poly.union accessed_otherwise
            (variables_of (own_accesses.reads @ own_accesses.writes)) ) in
  Stmt.Pattern.fold Fun.const incremented_and_other_vars vars_after_stmt
    stmt.pattern

let same_var_pairs (firsts : Dependence.location list)
    (seconds : Dependence.location list) :
    (Dependence.location * Dependence.location) list =
  List.concat_map firsts ~f:(fun first ->
      List.filter_map seconds ~f:(fun second ->
          Option.some_if
            (Dependence.Location.same_var first second)
            (first, second)))

let may_touch_same_element (loop : loop_facts) (in_same_iteration : bool)
    ((first, second) : Dependence.location * Dependence.location) : bool =
  match
    Dependence.may_overlap loop.loopvar loop.immutable_vars first.path
      second.path
  with
  | Some Independent -> false
  | Some (Distance {pattern= Lit (Int, distance); _}) ->
      if in_same_iteration then Int.of_string distance = 0
      else Int.of_string distance <> 0
  | Some (Distance _) | None -> true

let test_loop =
  { loopvar= "i"
  ; immutable_vars= Set.Poly.singleton "k"
  ; accumulators= Set.Poly.empty
  ; body_accesses= {reads= []; writes= []}
  ; has_early_exit= false }

let%test_unit
    "may_touch_same_element: (v[k], v[k + 1]) with k in immutable_vars is \
     false in the same iteration and false in other iterations" =
  let k = Expr.Helpers.variable "k" in
  let v_k = {Dependence.variable= "v"; path= [Subscript (Single k)]}
  and v_k_plus_one =
    { Dependence.variable= "v"
    ; path= [Subscript (Single Expr.Helpers.(binop k Plus one))] } in
  assert (not (may_touch_same_element test_loop true (v_k, v_k_plus_one)));
  assert (not (may_touch_same_element test_loop false (v_k, v_k_plus_one)))

let%test_unit
    "may_touch_same_element: (v[i], v[i]) with loop variable i is true in the \
     same iteration and false in other iterations" =
  let v_i =
    { Dependence.variable= "v"
    ; path= [Subscript (Single (Expr.Helpers.variable "i"))] } in
  assert (may_touch_same_element test_loop true (v_i, v_i));
  assert (not (may_touch_same_element test_loop false (v_i, v_i)))

let%test_unit
    "may_touch_same_element: (v[i], v[i + 1]) with loop variable i is false in \
     the same iteration and true in other iterations" =
  let i = Expr.Helpers.variable "i" in
  let v_i = {Dependence.variable= "v"; path= [Subscript (Single i)]}
  and v_i_plus_one =
    { Dependence.variable= "v"
    ; path= [Subscript (Single Expr.Helpers.(binop i Plus one))] } in
  assert (not (may_touch_same_element test_loop true (v_i, v_i_plus_one)));
  assert (may_touch_same_element test_loop false (v_i, v_i_plus_one))

let%test_unit
    "may_touch_same_element: (v[i], v[1]) with loop variable i is true in the \
     same iteration and true in other iterations" =
  let v_i =
    { Dependence.variable= "v"
    ; path= [Subscript (Single (Expr.Helpers.variable "i"))] }
  and v_1 =
    {Dependence.variable= "v"; path= [Subscript (Single Expr.Helpers.one)]}
  in
  assert (may_touch_same_element test_loop true (v_i, v_1));
  assert (may_touch_same_element test_loop false (v_i, v_1))

let is_accumulator_pair (loop : loop_facts)
    (((first : Dependence.location), _) :
      Dependence.location * Dependence.location) : bool =
  Set.Poly.mem first.variable loop.accumulators

let can_hoist (loop : loop_facts) (residual_accesses : Dependence.accesses)
    (stmt_accesses : Dependence.accesses) (stmt : Stmt.Located.t) : bool =
  let all_exprs_duplicable =
    Stmt.Pattern.fold
      (fun all_duplicable expr -> all_duplicable && can_duplicate_expr expr)
      Fun.const true stmt.pattern in
  let output_pairs_with_body =
    match same_var_pairs stmt_accesses.writes loop.body_accesses.writes with
    | [_write_paired_with_itself] -> []
    | pairs -> pairs in
  let pairs_with_body =
    List.filter
      (same_var_pairs stmt_accesses.writes loop.body_accesses.reads
      @ same_var_pairs stmt_accesses.reads loop.body_accesses.writes
      @ output_pairs_with_body)
      ~f:(Fun.negate (is_accumulator_pair loop)) in
  let pairs_with_earlier_residual =
    List.filter
      (same_var_pairs residual_accesses.writes stmt_accesses.reads
      @ same_var_pairs residual_accesses.reads stmt_accesses.writes
      @ same_var_pairs residual_accesses.writes stmt_accesses.writes)
      ~f:(Fun.negate (is_accumulator_pair loop)) in
  all_exprs_duplicable
  && (not (List.exists pairs_with_body ~f:(may_touch_same_element loop false)))
  && not
       (List.exists pairs_with_earlier_residual
          ~f:(may_touch_same_element loop true))

let elementwise_operator = function
  | Operator.Times -> Operator.EltTimes
  | Divide -> EltDivide
  | op -> op

let widened_call (meta : Expr.Typed.Meta.t) (fn : Expr.Typed.t Fun_kind.t)
    (args : Expr.Typed.t list) (return_type : UnsizedType.returntype option) :
    Expr.Typed.t option =
  match return_type with
  | Some (ReturnType ((UVector | URowVector | UArray (UInt | UReal)) as type_))
    ->
      Some {Expr.pattern= FunApp (fn, args); meta= {meta with type_}}
  | _ -> None

let is_loop_invariant_expr (loopvar : string) (expr : Expr.Typed.t) : bool =
  not (Set.Poly.mem loopvar (expr_var_names_set expr))

let is_loop_invariant_index (loopvar : string) (idx : Expr.Typed.t Index.t) :
    bool =
  match idx with
  | Single expr -> is_loop_invariant_expr loopvar expr
  | All | Upfrom _ | Between _ | MultiIndex _ -> false

let rec widen (loop : loop_facts) (lower : Expr.Typed.t) (upper : Expr.Typed.t)
    (expr : Expr.Typed.t) : Expr.Typed.t option =
  let open Option.Syntax in
  match (expr.meta.type_, expr.pattern) with
  | (UInt | UReal), _ when is_loop_invariant_expr loop.loopvar expr -> Some expr
  | (UInt | UReal), Indexed (base, indices)
    when is_loop_invariant_expr loop.loopvar base
         && List.length
              (List.filter indices ~f:(is_loop_invariant_index loop.loopvar))
            = List.length indices - 1 ->
      let invariant_prefix =
        List.take_while indices ~f:(is_loop_invariant_index loop.loopvar) in
      let+ slice_indices =
        match
          List.drop_while indices ~f:(is_loop_invariant_index loop.loopvar)
        with
        | Single {pattern= Var name; _} :: invariant_suffix
          when String.equal name loop.loopvar ->
            Some
              (invariant_prefix
              @ (Index.Between (lower, upper) :: invariant_suffix))
        | Single varying :: invariant_suffix ->
            let+ gathered = widen loop lower upper varying in
            invariant_prefix @ (Index.MultiIndex gathered :: invariant_suffix)
        | _ -> None in
      { Expr.pattern= Indexed (base, slice_indices)
      ; meta=
          { expr.meta with
            type_=
              Expr.Helpers.infer_type_of_indexed base.meta.type_ slice_indices
          } }
  | (UInt | UReal), FunApp (Operator op, args) ->
      let* widened_args =
        Option.all (List.map args ~f:(widen loop lower upper)) in
      let elementwise = elementwise_operator op in
      Option.first_some
        (widened_call expr.meta (Operator op) widened_args
           (Partial_evaluator.stan_operator_return_type op widened_args))
        (widened_call expr.meta (Operator elementwise) widened_args
           (Partial_evaluator.stan_operator_return_type elementwise widened_args))
  | (UInt | UReal), FunApp ((StanLib (name, FnPlain) as fn), args) ->
      let* widened_args =
        Option.all (List.map args ~f:(widen loop lower upper)) in
      widened_call expr.meta fn widened_args
        (Partial_evaluator.stan_math_return_type name widened_args)
  | _ -> None

let summed_increment (loop : loop_facts) (lower : Expr.Typed.t)
    (upper : Expr.Typed.t) (increment : Expr.Typed.t) : Expr.Typed.t option =
  let open Option.Syntax in
  match increment.pattern with
  | _ when is_loop_invariant_expr loop.loopvar increment ->
      let trip_count =
        Expr.Helpers.(binop upper Minus (binop lower Minus one)) in
      if
        Option.equal UnsizedType.equal_returntype
          (Partial_evaluator.stan_operator_return_type Times
             [trip_count; increment])
          (Some (ReturnType increment.meta.type_))
      then
        Some
          { increment with
            pattern= FunApp (Operator Times, [trip_count; increment]) }
      else None
  | FunApp ((StanLib (name, FnDist _) as density), args) ->
      let* widened_args =
        Option.all (List.map args ~f:(widen loop lower upper)) in
      if
        Option.equal UnsizedType.equal_returntype
          (Partial_evaluator.stan_math_return_type name widened_args)
          (Some (ReturnType UReal))
      then Some {increment with pattern= FunApp (density, widened_args)}
      else None
  | _ ->
      let* widened = widen loop lower upper increment in
      if
        Option.equal UnsizedType.equal_returntype
          (Partial_evaluator.stan_math_return_type "sum" [widened])
          (Some (ReturnType increment.meta.type_))
      then
        Some
          {increment with pattern= FunApp (StanLib ("sum", FnPlain), [widened])}
      else None

let rec contains_return (found : bool) (stmt : Stmt.Located.t) : bool =
  found
  ||
  match stmt.pattern with
  | Return _ -> true
  | _ -> Stmt.Pattern.fold Fun.const contains_return false stmt.pattern

let rec split_body (loop : loop_facts) (lower : Expr.Typed.t)
    (upper : Expr.Typed.t) (split : body_split) (stmt : Stmt.Located.t) :
    body_split * Stmt.Located.t option =
  match stmt.pattern with
  | Block stmts -> (
      let inner_split, residuals =
        List.fold_left_map stmts ~init:split ~f:(split_body loop lower upper)
      in
      ( inner_split
      , match List.filter_map ~f:Fun.id residuals with
        | [] -> None
        | residual_stmts -> Some {stmt with pattern= Block residual_stmts} ))
  | SList stmts -> (
      let inner_split, residuals =
        List.fold_left_map stmts ~init:split ~f:(split_body loop lower upper)
      in
      ( inner_split
      , match List.filter_map ~f:Fun.id residuals with
        | [] -> None
        | [residual_stmt] -> Some residual_stmt
        | residual_stmts -> Some {stmt with pattern= SList residual_stmts} ))
  | Profile (name, stmts) -> (
      let profile_split, residuals =
        List.fold_left_map stmts
          ~init:{split with hoisted_reversed= []}
          ~f:(split_body loop lower upper) in
      ( { profile_split with
          hoisted_reversed=
            (if List.is_empty profile_split.hoisted_reversed then
               split.hoisted_reversed
             else
               { stmt with
                 pattern= Profile (name, List.rev profile_split.hoisted_reversed)
               }
               :: split.hoisted_reversed) }
      , match List.filter_map ~f:Fun.id residuals with
        | [] -> None
        | residual_stmts ->
            Some {stmt with pattern= Profile (name, residual_stmts)} ))
  | _ -> (
      let stmt_accesses = subtree_accesses stmt in
      let reads_loopvar =
        Set.Poly.mem loop.loopvar (variables_of stmt_accesses.reads) in
      let hoisted_stmt =
        let open Option.Syntax in
        match stmt.pattern with
        | _
          when split.passed_early_exit
               || not
                    (can_hoist loop split.residual_accesses stmt_accesses stmt)
          ->
            None
        | Assignment ((LVariable var, _), _, _)
          when (not (Set.Poly.mem var loop.accumulators)) && not reads_loopvar
          ->
            Some stmt
        | _ when loop.has_early_exit -> None
        | TargetPE increment ->
            let+ summed = summed_increment loop lower upper increment in
            {stmt with pattern= TargetPE summed}
        | JacobianPE increment ->
            let+ summed = summed_increment loop lower upper increment in
            {stmt with pattern= JacobianPE summed}
        | Assignment
            ( (LVariable accumulator, [])
            , accumulator_type
            , ({ pattern=
                   FunApp
                     ( Operator ((Plus | Minus) as op)
                     , [({pattern= Var operand; _} as accumulated); increment]
                     )
               ; _ } as update) )
          when String.equal accumulator operand
               && Set.Poly.mem accumulator loop.accumulators ->
            let+ summed = summed_increment loop lower upper increment in
            { stmt with
              pattern=
                Assignment
                  ( (LVariable accumulator, [])
                  , accumulator_type
                  , { update with
                      pattern= FunApp (Operator op, [accumulated; summed]) } )
            }
        | Assignment ((LVariable var, indices), var_type, value)
          when not
                 (List.for_all indices
                    ~f:(is_loop_invariant_index loop.loopvar)) -> (
            let assigned_var =
              { Expr.pattern= Var var
              ; meta= {Expr.Typed.Meta.empty with type_= var_type} } in
            let element =
              { Expr.pattern= Indexed (assigned_var, indices)
              ; meta=
                  { Expr.Typed.Meta.empty with
                    type_= Expr.Helpers.infer_type_of_indexed var_type indices
                  } } in
            match
              (widen loop lower upper element, widen loop lower upper value)
            with
            | ( Some
                  { pattern= Indexed (_, slice_indices)
                  ; meta= {type_= slice_type; _} }
              , Some widened_value )
              when UnsizedType.equal widened_value.meta.type_ slice_type ->
                Some
                  { stmt with
                    pattern=
                      Assignment
                        ((LVariable var, slice_indices), var_type, widened_value)
                  }
            | _ -> None)
        | _ -> None in
      match hoisted_stmt with
      | Some moved_stmt ->
          ( { split with
              hoisted_reversed= moved_stmt :: split.hoisted_reversed
            ; hoisted_needs_one_trip=
                split.hoisted_needs_one_trip || not reads_loopvar }
          , None )
      | None ->
          ( { split with
              residual_accesses=
                append_accesses stmt_accesses split.residual_accesses
            ; passed_early_exit=
                split.passed_early_exit
                || contains_top_break_or_continue stmt
                || contains_return false stmt }
          , Some stmt ))

(** The value [expr + carried_offset] as [(base, offset)], then each bound on
    that value which [follow_constraint] reaches through the constraints. *)
let rec values_at follow_constraint
    (unfollowed_constraints : Expr.Typed.t Transformation.t String.Map.t)
    ((expr, carried_offset) : Expr.Typed.t * int) : (Expr.Typed.t * int) list =
  let base, offset =
    match Dependence.split_offset expr with
    | {pattern= Lit (Int, value); _}, literal_offset ->
        (Expr.Helpers.zero, Int.of_string value + literal_offset)
    | base_and_offset -> base_and_offset in
  let base_constraint =
    match base.pattern with
    | Var name -> String.Map.find_opt name unfollowed_constraints
    | _ -> None in
  let first_value = (base, carried_offset + offset) in
  first_value
  :: follow_constraint unfollowed_constraints first_value base_constraint

and follow_upper_constraint
    (unfollowed_constraints : Expr.Typed.t Transformation.t String.Map.t)
    ((base, base_offset) : Expr.Typed.t * int)
    (base_constraint : Expr.Typed.t Transformation.t option) :
    (Expr.Typed.t * int) list =
  match (base.pattern, base_constraint) with
  | Var name, Some (Upper checked_upper | LowerUpper (_, checked_upper))
    when can_duplicate_expr checked_upper ->
      values_at follow_upper_constraint
        (String.Map.remove name unfollowed_constraints)
        (checked_upper, base_offset)
  | _ -> []

and follow_lower_constraint
    (unfollowed_constraints : Expr.Typed.t Transformation.t String.Map.t)
    ((base, base_offset) : Expr.Typed.t * int)
    (base_constraint : Expr.Typed.t Transformation.t option) :
    (Expr.Typed.t * int) list =
  match (base.pattern, base_constraint) with
  | Var name, Some (Lower checked_lower | LowerUpper (checked_lower, _))
    when can_duplicate_expr checked_lower ->
      values_at follow_lower_constraint
        (String.Map.remove name unfollowed_constraints)
        (checked_lower, base_offset)
  | ( FunApp (StanLib (("size" | "num_elements" | "rows" | "cols"), FnPlain), _)
    , _ ) ->
      [(Expr.Helpers.zero, base_offset)]
  | _ -> []

let%test_unit
    "values_at follow_upper_constraint: (M, 0) with M <= N - 1 and no upper \
     constraint on N gives [(M, 0); (N, -1)]" =
  let k = Expr.Helpers.variable "K"
  and n = Expr.Helpers.variable "N"
  and m = Expr.Helpers.variable "M" in
  let constraints =
    String.Map.of_list
      [ ("K", Transformation.Lower (Expr.Helpers.int 1))
      ; ("N", Lower (Expr.Helpers.binop k Plus (Expr.Helpers.int 2)))
      ; ("M", LowerUpper (k, Expr.Helpers.binop n Minus Expr.Helpers.one)) ]
  in
  assert (
    values_at follow_upper_constraint constraints (m, 0) = [(m, 0); (n, -1)])

let%test_unit
    "values_at follow_lower_constraint: (N, 0) with N >= K + 2 and K >= 1 \
     gives [(N, 0); (K, 2); (0, 3)]" =
  let k = Expr.Helpers.variable "K" and n = Expr.Helpers.variable "N" in
  let constraints =
    String.Map.of_list
      [ ("K", Transformation.Lower (Expr.Helpers.int 1))
      ; ("N", Lower (Expr.Helpers.binop k Plus (Expr.Helpers.int 2)))
      ; ("M", LowerUpper (k, Expr.Helpers.binop n Minus Expr.Helpers.one)) ]
  in
  assert (
    values_at follow_lower_constraint constraints (n, 0)
    = [(n, 0); (k, 2); (Expr.Helpers.zero, 3)])

let%test_unit
    "values_at with no constraints: follow_upper_constraint on (2, 0) gives \
     [(0, 2)], follow_lower_constraint on (size(x), 0) gives [(size(x), 0); \
     (0, 0)]" =
  let size_x =
    { Expr.pattern=
        FunApp (StanLib ("size", FnPlain), [Expr.Helpers.variable "x"])
    ; meta= Expr.Typed.Meta.empty } in
  assert (
    values_at follow_upper_constraint String.Map.empty (Expr.Helpers.int 2, 0)
    = [(Expr.Helpers.zero, 2)]);
  assert (
    values_at follow_lower_constraint String.Map.empty (size_x, 0)
    = [(size_x, 0); (Expr.Helpers.zero, 0)])

(** The largest trip count proved by a pair with the same base, one from the
    values above the loop's lower bound and one from those below the upper. *)
let trip_count_lower_bound (bounds_above_lower : (Expr.Typed.t * int) list)
    (bounds_below_upper : (Expr.Typed.t * int) list) : int option =
  List.max_elt ~cmp:Int.compare
    (List.concat_map bounds_above_lower ~f:(fun (lower_base, lower_offset) ->
         List.filter_map bounds_below_upper
           ~f:(fun (upper_base, upper_offset) ->
             Option.some_if
               (Expr.Helpers.compare_ignore_meta lower_base upper_base = 0)
               (upper_offset - lower_offset + 1))))

let%test_unit
    "trip_count_lower_bound: [(M, 0); (N, -1)] and [(N, 0); (K, 2); (0, 3)] \
     give Some 2" =
  let k = Expr.Helpers.variable "K"
  and n = Expr.Helpers.variable "N"
  and m = Expr.Helpers.variable "M" in
  assert (
    trip_count_lower_bound
      [(m, 0); (n, -1)]
      [(n, 0); (k, 2); (Expr.Helpers.zero, 3)]
    = Some 2)

let rec vectorize_stmt
    (constraints : Expr.Typed.t Transformation.t String.Map.t)
    (stmt : Stmt.Located.t) : Stmt.Located.t =
  match stmt with
  | {pattern= For {loopvar; lower; upper; body}; meta}
    when can_duplicate_expr lower && can_duplicate_expr upper -> (
      let written_vars = variables_of (subtree_accesses body).writes in
      let lower_is_fixed =
        Set.Poly.disjoint written_vars (expr_var_names_set lower) in
      let upper_is_fixed =
        Set.Poly.disjoint written_vars (expr_var_names_set upper) in
      let body_constraints =
        match (lower_is_fixed, upper_is_fixed) with
        | true, true ->
            String.Map.add ~key:loopvar
              ~data:(Transformation.LowerUpper (lower, upper))
              constraints
        | true, false ->
            String.Map.add ~key:loopvar ~data:(Transformation.Lower lower)
              constraints
        | false, true ->
            String.Map.add ~key:loopvar ~data:(Transformation.Upper upper)
              constraints
        | false, false -> String.Map.remove loopvar constraints in
      let bounds_above_lower =
        values_at follow_upper_constraint constraints (lower, 0) in
      let bounds_below_upper =
        values_at follow_lower_constraint constraints (upper, 0) in
      let vectorized_body = vectorize_stmt body_constraints body in
      (* [upper] is read before every iteration, [lower] only on entry. *)
      match trip_count_lower_bound bounds_above_lower bounds_below_upper with
      | Some min_trip_count when upper_is_fixed && min_trip_count >= 0 -> (
          let body_accesses = subtree_accesses vectorized_body in
          let incremented, accessed_otherwise =
            incremented_and_other_vars
              (Set.Poly.empty, Set.Poly.empty)
              vectorized_body in
          let loop =
            { loopvar
            ; immutable_vars=
                Set.Poly.diff (variables_of body_accesses.reads) written_vars
            ; accumulators= Set.Poly.diff incremented accessed_otherwise
            ; body_accesses
            ; has_early_exit=
                contains_top_break_or_continue vectorized_body
                || contains_return false vectorized_body } in
          let split, residual_body =
            split_body loop lower upper
              { hoisted_reversed= []
              ; residual_accesses= {reads= []; writes= []}
              ; passed_early_exit= false
              ; hoisted_needs_one_trip= false }
              vectorized_body in
          let hoisted = List.rev split.hoisted_reversed in
          let hoisted_stmts =
            if split.hoisted_needs_one_trip && min_trip_count < 1 then
              [ Stmt.
                  { pattern=
                      IfElse
                        ( Expr.Helpers.binop lower Leq upper
                        , {pattern= Block hoisted; meta}
                        , None )
                  ; meta } ]
            else hoisted in
          let residual_loop =
            match residual_body with
            | None -> []
            | Some residual_stmt ->
                [ Stmt.
                    { pattern= For {loopvar; lower; upper; body= residual_stmt}
                    ; meta } ] in
          match hoisted_stmts @ residual_loop with
          | [only_stmt] -> only_stmt
          | stmts -> {pattern= SList stmts; meta})
      | _ -> {pattern= For {loopvar; lower; upper; body= vectorized_body}; meta}
      )
  | {pattern; meta} ->
      { pattern= Stmt.Pattern.map Fun.id (vectorize_stmt constraints) pattern
      ; meta }

let rec checked_int_constraints
    (constraints : Expr.Typed.t Transformation.t String.Map.t)
    (stmt : Stmt.Located.t) : Expr.Typed.t Transformation.t String.Map.t =
  let constraints_after_stmt =
    match stmt.pattern with
    | NRFunApp
        ( CompilerInternal
            (FnCheck {trans; var= {pattern= Var name; meta= {type_= UInt; _}}; _})
        , _ ) -> (
        match (String.Map.find_opt name constraints, trans) with
        | Some (Lower lower), Upper upper ->
            String.Map.add ~key:name
              ~data:(Transformation.LowerUpper (lower, upper))
              constraints
        | _, ((Lower _ | Upper _) as bound) ->
            String.Map.add ~key:name ~data:bound constraints
        | _ -> constraints)
    | _ -> constraints in
  Stmt.Pattern.fold Fun.const checked_int_constraints constraints_after_stmt
    stmt.pattern

let vectorize_loops (program : Program.Typed.t) : Program.Typed.t =
  let data_constraints, prepare_data =
    List.fold_left_map program.prepare_data ~init:String.Map.empty
      ~f:(fun constraints stmt ->
        ( checked_int_constraints constraints stmt
        , vectorize_stmt constraints stmt )) in
  { program with
    functions_block=
      List.map program.functions_block
        ~f:(Program.map_fun_def (vectorize_stmt String.Map.empty))
  ; prepare_data
  ; log_prob= List.map program.log_prob ~f:(vectorize_stmt data_constraints)
  ; reverse_mode_log_prob=
      List.map program.reverse_mode_log_prob
        ~f:(vectorize_stmt data_constraints)
  ; generate_quantities=
      List.map program.generate_quantities ~f:(vectorize_stmt data_constraints)
  ; transform_inits=
      List.map program.transform_inits ~f:(vectorize_stmt data_constraints)
  ; unconstrain_array=
      List.map program.unconstrain_array ~f:(vectorize_stmt data_constraints) }
