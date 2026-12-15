open Std
open Middle
open Mir_utils
open Dataflow_types
open Dependence_analysis

type loop_info = {accumulators: string Set.Poly.t; has_early_exit: bool}

let reads_loopvar loopvar (accesses : Dependence.accesses) =
  List.exists accesses.reads ~f:(fun (read : Dependence.location) ->
      String.equal read.variable loopvar)

(* Even a plain user-defined function can print or reject. Moving the call can
   change how many times it runs. *)
let can_move_expr expr =
  can_duplicate_expr expr
  && not
       (Expr.Helpers.contains_fn_kind
          (function Fun_kind.UserDefined _ -> true | _ -> false)
          expr)

let rec contains_return (stmt : Stmt.Located.t) : bool =
  match stmt.pattern with
  | Return _ -> true
  | _ ->
      Stmt.Pattern.fold Fun.const
        (fun found child -> found || contains_return child)
        false stmt.pattern

let contains_early_exit (stmt : Stmt.Located.t) : bool =
  contains_top_break_or_continue stmt || contains_return stmt

let rec add_subtree_labels statements labels label =
  let pattern, _ = LabelMap.find label statements in
  Stmt.Pattern.fold Fun.const
    (add_subtree_labels statements)
    (Set.Poly.add label labels)
    pattern

let rec split_body statements loopvar can_move transform earlier label =
  let rebuild =
    Dataflow_utils.build_recursive_statement
      (fun pattern (node : node_dep_info) -> Stmt.{pattern; meta= node.meta})
      statements in
  let pattern, node = LabelMap.find label statements in
  match pattern with
  | SList labels ->
      split_children statements loopvar can_move transform earlier labels
  | Block labels ->
      let hoisted, remaining, kept =
        split_children statements loopvar can_move transform earlier labels
      in
      let inside_loop =
        match remaining with
        | [] -> []
        | _ -> [Stmt.{pattern= Block remaining; meta= node.meta}] in
      (hoisted, inside_loop, kept)
  | Profile (name, labels) ->
      let hoisted, remaining, kept =
        split_children statements loopvar can_move transform earlier labels
      in
      let profiled_block = function
        | [] -> []
        | stmts -> [Stmt.{pattern= Profile (name, stmts); meta= node.meta}]
      in
      (profiled_block hoisted, profiled_block remaining, kept)
  | IfElse (guard, then_label, None)
    when can_move_expr guard
         && (not (reads_loopvar loopvar node.accesses))
         && can_move earlier label -> (
      match LabelMap.find then_label statements with
      | Block labels, block ->
          let hoisted, remaining, kept =
            split_children statements loopvar can_move transform earlier labels
          in
          let guarded_block = function
            | [] -> []
            | stmts ->
                let then_block = Stmt.{pattern= Block stmts; meta= block.meta} in
                [ Stmt.
                    {pattern= IfElse (guard, then_block, None); meta= node.meta}
                ] in
          if List.is_empty hoisted then
            ([], [rebuild label], add_subtree_labels statements earlier label)
          else (guarded_block hoisted, guarded_block remaining, kept)
      | _ -> ([], [rebuild label], add_subtree_labels statements earlier label))
  | IfElse _ | While _ | For _ | Break | Continue | Return _ ->
      ([], [rebuild label], add_subtree_labels statements earlier label)
  | _ -> (
      let stmt = rebuild label in
      let can_move_expressions =
        Stmt.Pattern.fold
          (fun safe expr -> safe && can_move_expr expr)
          Fun.const true stmt.pattern in
      let moved =
        if can_move_expressions && can_move earlier label then
          transform node.accesses stmt
        else None in
      match moved with
      | Some transformed -> ([transformed], [], earlier)
      | None -> ([], [stmt], Set.Poly.add label earlier))

and split_children statements loopvar can_move transform earlier labels =
  let rebuild =
    Dataflow_utils.build_recursive_statement
      (fun pattern (node : node_dep_info) -> Stmt.{pattern; meta= node.meta})
      statements in
  let rec visit earlier hoisted_rev remaining_rev = function
    | [] -> (List.rev hoisted_rev, List.rev remaining_rev, earlier)
    | label :: rest ->
        let moved, remaining, kept_labels =
          split_body statements loopvar can_move transform earlier label in
        let hoisted_rev = List.rev_append moved hoisted_rev in
        let remaining_rev = List.rev_append remaining remaining_rev in
        if List.exists remaining ~f:contains_early_exit then
          let rest = List.map rest ~f:rebuild in
          (List.rev hoisted_rev, List.rev_append remaining_rev rest, kept_labels)
        else visit kept_labels hoisted_rev remaining_rev rest in
  visit earlier [] [] labels

let hoist_invariant_assignments (loopvar : string) _lower _upper
    (info : loop_info) (accesses : Dependence.accesses) (stmt : Stmt.Located.t)
    : Stmt.Located.t option =
  match stmt.pattern with
  | Assignment ((LVariable var, _), _, _)
    when not (Set.Poly.mem var info.accumulators) ->
      Option.some_if (not (reads_loopvar loopvar accesses)) stmt
  | _ -> None

let make_vectorized_call (meta : Expr.Typed.Meta.t)
    (fn : Expr.Typed.t Fun_kind.t) (args : Expr.Typed.t list)
    (return_type : UnsizedType.returntype) =
  match return_type with
  | ReturnType ((UVector | URowVector | UArray (UInt | UReal)) as type_) ->
      let meta = {meta with type_} in
      Some Expr.{pattern= FunApp (fn, args); meta}
  | _ -> None

let expr_does_not_use_loopvar (loopvar : string) (expr : Expr.Typed.t) : bool =
  expr |> expr_var_names_set |> Set.Poly.mem loopvar |> not

let rec try_vectorize_expr (loopvar : string) (lower : Expr.Typed.t)
    (upper : Expr.Typed.t) (expr : Expr.Typed.t) : Expr.Typed.t option =
  let open Option.Syntax in
  if not (UnsizedType.is_scalar_type expr.meta.type_) then None
  else if expr_does_not_use_loopvar loopvar expr then Some expr
  else
    match expr.pattern with
    | Indexed (base, indices) when expr_does_not_use_loopvar loopvar base ->
        let* slice_indices, slice_type =
          try_vectorize_slice loopvar lower upper base.meta.type_ indices in
        let meta = {expr.meta with type_= slice_type} in
        Some Expr.{pattern= Indexed (base, slice_indices); meta}
    | FunApp (Operator op, args) ->
        let* vectorized_args = try_vectorize_args loopvar lower upper args in
        let candidates =
          match op with
          | Times -> [Operator.Times; Operator.EltTimes]
          | Divide -> [Operator.Divide; Operator.EltDivide]
          | _ -> [op] in
        List.find_map candidates ~f:(fun candidate ->
            let* return_type =
              Partial_evaluator.stan_operator_return_type candidate
                vectorized_args in
            make_vectorized_call expr.meta (Operator candidate) vectorized_args
              return_type)
    | FunApp ((StanLib (name, FnPlain) as fn), args) ->
        let* vectorized_args = try_vectorize_args loopvar lower upper args in
        let* return_type =
          Partial_evaluator.stan_math_return_type name vectorized_args in
        make_vectorized_call expr.meta fn vectorized_args return_type
    | _ -> None

and try_vectorize_args loopvar lower upper args =
  args |> List.map ~f:(try_vectorize_expr loopvar lower upper) |> Option.all

and try_vectorize_slice loopvar lower upper base_type
    (indices : Expr.Typed.t Index.t list) =
  let open Option.Syntax in
  let fixed_index = function
    | Index.Single expr -> expr_does_not_use_loopvar loopvar expr
    | All | Upfrom _ | Between _ | MultiIndex _ -> false in
  let prefix = List.take_while indices ~f:fixed_index in
  let remaining = List.drop_while indices ~f:fixed_index in
  match remaining with
  | Single index :: suffix when List.for_all suffix ~f:fixed_index ->
      let* vectorized_index =
        match index.pattern with
        | Var name when String.equal name loopvar ->
            Some (Index.Between (lower, upper))
        | _ ->
            let+ gathered = try_vectorize_expr loopvar lower upper index in
            Index.MultiIndex gathered in
      let slice_indices = prefix @ (vectorized_index :: suffix) in
      let slice_type =
        Expr.Helpers.infer_type_of_indexed base_type slice_indices in
      Some (slice_indices, slice_type)
  | _ -> None

let vectorize_indexed_assignment (loopvar : string) (lower : Expr.Typed.t)
    (upper : Expr.Typed.t) (info : loop_info) _accesses (stmt : Stmt.Located.t)
    : Stmt.Located.t option =
  let open Option.Syntax in
  match stmt.pattern with
  | _ when info.has_early_exit -> None
  | Assignment ((LVariable variable, indices), var_type, value)
    when not (List.is_empty indices) ->
      let element_type = Expr.Helpers.infer_type_of_indexed var_type indices in
      if not (UnsizedType.is_scalar_type element_type) then None
      else
        let* slice_indices, slice_type =
          try_vectorize_slice loopvar lower upper var_type indices in
        let* vectorized_value = try_vectorize_expr loopvar lower upper value in
        if UnsizedType.equal slice_type vectorized_value.meta.type_ then
          let destination = (Stmt.Pattern.LVariable variable, slice_indices) in
          let assignment =
            Stmt.Pattern.Assignment (destination, var_type, vectorized_value)
          in
          Some {stmt with pattern= assignment}
        else None
  | _ -> None

let sum_over_iterations (loopvar : string) (lower : Expr.Typed.t)
    (upper : Expr.Typed.t) (increment : Expr.Typed.t) : Expr.Typed.t option =
  let open Option.Syntax in
  let increment_type = increment.meta.type_ in
  match increment.pattern with
  | _ when expr_does_not_use_loopvar loopvar increment ->
      let trip_count =
        Expr.Helpers.(binop upper Minus (binop lower Minus one)) in
      let args = [trip_count; increment] in
      let* result = Partial_evaluator.stan_operator_return_type Times args in
      if UnsizedType.equal_returntype result (ReturnType increment_type) then
        Some {increment with pattern= FunApp (Operator Times, args)}
      else None
  | FunApp ((StanLib (name, FnDist _) as density), args) ->
      let* vectorized_args = try_vectorize_args loopvar lower upper args in
      let* result =
        Partial_evaluator.stan_math_return_type name vectorized_args in
      if UnsizedType.equal_returntype result (ReturnType UReal) then
        Some {increment with pattern= FunApp (density, vectorized_args)}
      else None
  | _ ->
      let* values = try_vectorize_expr loopvar lower upper increment in
      let* result = Partial_evaluator.stan_math_return_type "sum" [values] in
      if UnsizedType.equal_returntype result (ReturnType increment_type) then
        Some
          {increment with pattern= FunApp (StanLib ("sum", FnPlain), [values])}
      else None

let get_accumulator_update (variable : string) (rhs : Expr.Typed.t) =
  match rhs.pattern with
  | FunApp (Operator ((Plus | Minus) as op), [previous; increment]) -> (
      match previous.pattern with
      | Var name when String.equal name variable ->
          Some (op, previous, increment)
      | _ -> None)
  | _ -> None

let vectorize_reduction (loopvar : string) (lower : Expr.Typed.t)
    (upper : Expr.Typed.t) (info : loop_info) _accesses (stmt : Stmt.Located.t)
    : Stmt.Located.t option =
  let open Option.Syntax in
  match stmt.pattern with
  | _ when info.has_early_exit -> None
  | TargetPE increment ->
      let+ total = sum_over_iterations loopvar lower upper increment in
      {stmt with pattern= TargetPE total}
  | JacobianPE increment ->
      let+ total = sum_over_iterations loopvar lower upper increment in
      {stmt with pattern= JacobianPE total}
  | Assignment (((LVariable variable, []) as lhs), var_type, rhs)
    when Set.Poly.mem variable info.accumulators ->
      let* op, previous, increment = get_accumulator_update variable rhs in
      let* total = sum_over_iterations loopvar lower upper increment in
      let update = {rhs with pattern= FunApp (Operator op, [previous; total])} in
      Some {stmt with pattern= Assignment (lhs, var_type, update)}
  | _ -> None

let get_loop_info loopvar lower body read_vars written_vars body_statements :
    loop_info * (label Set.Poly.t -> label -> bool) =
  (* In flags[1] = flags[1] + flags[2], only the first read can see the previous
     iteration's write. Keep each read with its writers. *)
  let reaching_writers =
    LabelMap.mapi body_statements ~f:(fun label (_, node) ->
        let writers_of access =
          access
          |> reaching_defn_lookup node.reaching_defn_entry
          |> Set.Poly.filter ~f:(fun writer ->
              LabelMap.mem writer body_statements) in
        let reads =
          List.map node.accesses.reads ~f:(fun read -> (read, writers_of read))
        in
        (* Only compare writes from distinct statements. *)
        let writes =
          List.map node.accesses.writes ~f:(fun write ->
              (write, write |> writers_of |> Set.Poly.remove label)) in
        (reads, writes)) in
  let writes_at label =
    let _, node = LabelMap.find label body_statements in
    node.accesses.writes in
  let overlap_distance immutable_vars first second =
    if Dependence.Location.same_var first second then
      Dependence.may_overlap loopvar immutable_vars first.path second.path
    else Some Dependence.Independent in
  (* Writing keys[k] leaves keys[k + 1] unchanged when k is read-only. We can
     then use keys[k + 1] as a fixed index. *)
  let immutable_vars =
    let read_only = Set.Poly.diff read_vars written_vars in
    LabelMap.fold reaching_writers ~init:read_vars
      ~f:(fun ~key:_ ~data:(reads, _) unchanged ->
        List.fold_left reads ~init:unchanged
          ~f:(fun unchanged (read, writers) ->
            let modified =
              Set.Poly.exists writers ~f:(fun writer ->
                  List.exists (writes_at writer) ~f:(fun write ->
                      overlap_distance read_only read write <> Some Independent))
            in
            if modified then Set.Poly.remove read.variable unchanged
            else unchanged)) in
  (* A reduction is valid only if no other statement observes the running
     value. *)
  let accumulators =
    let open Stmt.Pattern in
    let incremented, accessed_otherwise =
      LabelMap.fold body_statements ~init:(Set.Poly.empty, Set.Poly.empty)
        ~f:(fun ~key:_ ~data:(pattern, node) (incremented, other) ->
          let {Dependence.reads; writes} = node.accesses in
          let incremented, other_accesses =
            match pattern with
            | Assignment ((LVariable variable, []), (UInt | UReal), rhs)
              when rhs |> get_accumulator_update variable |> Option.is_some -> (
                (* In [s += x[i]] the only read of [s] is its previous value. *)
                let self_reads, other_reads =
                  List.partition reads ~f:(fun (read : Dependence.location) ->
                      String.equal read.variable variable) in
                match self_reads with
                | [_] -> (Set.Poly.add variable incremented, other_reads)
                | _ -> (incremented, reads @ writes))
            | TargetPE _ | JacobianPE _
             |NRFunApp
                ((UserDefined (_, FnJacobian) | StanLib (_, FnJacobian)), _) ->
                (Set.Poly.add "target" incremented, reads)
            | _ -> (incremented, reads @ writes) in
          let other = Dependence.variables_of ~init:other other_accesses in
          (incremented, other)) in
    Set.Poly.diff incremented accessed_otherwise in
  let accesses_conflict check_distance (first : Dependence.location) second =
    if Set.Poly.mem first.variable accumulators then false
    else
      match overlap_distance immutable_vars first second with
      | Some Independent -> false
      | Some (Distance {pattern= Lit (Int, offset); _}) ->
          offset |> Int.of_string |> check_distance
      | Some (Distance _) | None -> true in
  (* A later write can supply a value to the next iteration. Neither end of such
     a dependency can move out of the loop. *)
  let blocked =
    let conflict = accesses_conflict (fun distance -> distance <> 0) in
    LabelMap.fold reaching_writers ~init:Set.Poly.empty
      ~f:(fun ~key:label ~data:(reads, writes) blocked ->
        List.fold_left (reads @ writes) ~init:blocked
          ~f:(fun blocked (access, writers) ->
            Set.Poly.fold writers ~init:blocked ~f:(fun writer blocked ->
                if List.exists (writes_at writer) ~f:(conflict access) then
                  blocked |> Set.Poly.add label |> Set.Poly.add writer
                else blocked))) in
  let lower_bound_vars = expr_var_names_set lower in
  let can_move earlier label =
    if Set.Poly.mem label blocked then false
    else
      let reads, writes = LabelMap.find label reaching_writers in
      let writes_lower_bound_var =
        List.exists writes ~f:(fun ((write : Dependence.location), _) ->
            Set.Poly.mem write.variable lower_bound_vars) in
      let conflict = accesses_conflict (fun distance -> distance = 0) in
      let would_cross_write (access, writers) =
        Set.Poly.exists writers ~f:(fun writer ->
            Set.Poly.mem writer earlier
            && List.exists (writes_at writer) ~f:(conflict access)) in
      (* A write must also stay after any read of the old value. *)
      not
        (writes_lower_bound_var
        || List.exists reads ~f:would_cross_write
        || List.exists writes ~f:would_cross_write
        || List.exists writes ~f:(fun (write, _) ->
            Set.Poly.exists earlier ~f:(fun reader ->
                let _, node = LabelMap.find reader body_statements in
                List.exists node.accesses.reads ~f:(conflict write)))) in
  let info = {accumulators; has_early_exit= contains_early_exit body} in
  (info, can_move)

let optimize_loop_body passes loopvar lower upper statements body_label
    (info, can_move) : Stmt.Located.t list * Stmt.Located.t list =
  let try_passes accesses stmt =
    List.find_map passes ~f:(fun pass ->
        pass loopvar lower upper info accesses stmt) in
  let hoisted, remaining, _ =
    split_body statements loopvar can_move try_passes Set.Poly.empty body_label
  in
  (hoisted, remaining)

let rebuild_loop (stmt : Stmt.Located.t)
    ((hoisted, remaining) : Stmt.Located.t list * Stmt.Located.t list) :
    Stmt.Located.t =
  match (stmt.pattern, hoisted) with
  | For loop, _ :: _ -> (
      let loop_runs = Expr.Helpers.binop loop.lower Leq loop.upper in
      let moved_body = {stmt with pattern= Block hoisted} in
      let guarded = {stmt with pattern= IfElse (loop_runs, moved_body, None)} in
      match remaining with
      | [] -> guarded
      | stmts ->
          let body =
            match stmts with
            | [single] -> single
            | _ -> {loop.body with pattern= SList stmts} in
          let remaining_loop = {stmt with pattern= For {loop with body}} in
          {stmt with pattern= SList [guarded; remaining_loop]})
  | _ -> stmt

let optimize_loops passes (program : Program.Typed.t) : Program.Typed.t =
  let rewrite_stmt (stmt : Stmt.Located.t) =
    match stmt.pattern with
    | For {loopvar; lower; upper; body}
      when can_move_expr lower && can_move_expr upper ->
        let entry = Stmt.{pattern= SList [stmt]; meta= Location_span.empty} in
        let statements = build_dep_info_map program entry in
        let root, (entry, _) = LabelMap.min_binding statements in
        let header =
          match entry with
          | SList [header] -> header
          | _ -> Common.ICE.internal_error "Expected a single loop at entry"
        in
        (* The entry represents incoming values and the header defines the loop
           variable. *)
        let body_statements =
          statements |> LabelMap.remove root |> LabelMap.remove header in
        let read_vars, written_vars =
          LabelMap.fold body_statements ~init:(Set.Poly.empty, Set.Poly.empty)
            ~f:(fun ~key:_ ~data:(_, node) (read_vars, written_vars) ->
              ( Dependence.variables_of ~init:read_vars node.accesses.reads
              , Dependence.variables_of ~init:written_vars node.accesses.writes
              )) in
        (* A for loop reads its upper bound on every iteration. *)
        if upper |> expr_var_names_set |> Set.Poly.disjoint written_vars |> not
        then stmt
        else
          let body_label =
            match LabelMap.find header statements with
            | For {body; _}, _ -> body
            | _ -> Common.ICE.internal_error "Expected a for loop" in
          body_statements
          (*Stage 1: Get meta info for loop*)
          |> get_loop_info loopvar lower body read_vars written_vars
          (*Stage 2: Run passes to find code that can be hoisted*)
          |> optimize_loop_body passes loopvar lower upper statements body_label
          (*Stage 3: Rebuild the loop with hoisted and remaining statements*)
          |> rebuild_loop stmt
    | _ -> stmt in
  Program.map Fun.id
    (Stmt.rewrite_bottom_up ~f:Fun.id ~g:rewrite_stmt)
    Fun.id program
