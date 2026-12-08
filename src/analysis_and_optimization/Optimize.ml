(** Code for optimization passes on the MIR *)

open Std
open Common
open Middle
open Mir_utils
open Dataflow_types

(** Apply the transformation to each function body and to the rest of the
    program as one block. *)
let transform_program (mir : Program.Typed.t)
    (transform : Stmt.Located.t -> Stmt.Located.t) : Program.Typed.t =
  let packed_prog_body =
    transform
      { pattern=
          SList
            (List.map
               ~f:(fun x -> Stmt.{pattern= SList x; meta= Location_span.empty})
               [ mir.prepare_data; mir.transform_inits; mir.log_prob
               ; mir.reverse_mode_log_prob; mir.generate_quantities ])
      ; meta= Location_span.empty } in
  let transformed_prog_body = transform packed_prog_body in
  let transformed_functions =
    List.map mir.functions_block ~f:(fun fs ->
        Program.{fs with fdbody= Option.map ~f:transform fs.fdbody}) in
  match transformed_prog_body with
  | { pattern=
        SList
          [ {pattern= SList prepare_data'; _}
          ; {pattern= SList transform_inits'; _}; {pattern= SList log_prob'; _}
          ; {pattern= SList reverse_mode_log_prob'; _}
          ; {pattern= SList generate_quantities'; _} ]
    ; _ } ->
      { mir with
        functions_block= transformed_functions
      ; prepare_data= prepare_data'
      ; transform_inits= transform_inits'
      ; log_prob= log_prob'
      ; reverse_mode_log_prob= reverse_mode_log_prob'
      ; generate_quantities= generate_quantities' }
  | _ ->
      ICE.internal_error
        "Something went wrong with program transformation packing!"
      [@coverage off]

(** Apply the transformation to each function body and to each program block
    separately. *)
let transform_program_blockwise (mir : Program.Typed.t)
    (transform :
      Stmt.Located.t Program.fun_def option -> Stmt.Located.t -> Stmt.Located.t)
    : Program.Typed.t =
  let transform' fd s =
    match transform fd {pattern= SList s; meta= Location_span.empty} with
    | {pattern= SList l; _} -> l
    | _ ->
        ICE.internal_error
          "Something went wrong with program transformation packing!"
        [@coverage off] in
  let transformed_functions =
    List.map mir.functions_block ~f:(fun fs ->
        Program.{fs with fdbody= Option.map ~f:(transform (Some fs)) fs.fdbody})
  in
  { mir with
    functions_block= transformed_functions
  ; prepare_data= transform' None mir.prepare_data
  ; transform_inits= transform' None mir.transform_inits
  ; log_prob= transform' None mir.log_prob
  ; reverse_mode_log_prob= transform' None mir.reverse_mode_log_prob
  ; generate_quantities= transform' None mir.generate_quantities }

let map_no_loc ?(meta = Location_span.empty) l =
  List.map ~f:(fun s -> Stmt.{pattern= s; meta}) l

let block_no_loc ?meta l = Stmt.Pattern.Block (map_no_loc ?meta l)

let slist_concat ~meta l stmt =
  let slist_no_loc l = Stmt.Pattern.SList (map_no_loc ~meta l) in
  match l with [] -> stmt | l -> slist_no_loc (l @ [stmt])

let gen_inline_var (name : string) (id_var : string) =
  Gensym.next ~prefix:"inline" ~extra:("_" ^ name ^ "_" ^ id_var) ()

let replace_fresh_local_vars (fname : string) stmt =
  let f (m : string String.Map.t) = function
    | Stmt.Pattern.Decl
        {decl_adtype; decl_type; decl_id; initialize; decl_annotations} ->
        let new_name =
          match String.Map.find_opt decl_id m with
          | Some existing -> existing
          | None -> gen_inline_var fname decl_id in
        ( Stmt.Pattern.Decl
            { decl_adtype
            ; decl_id= new_name
            ; decl_type
            ; initialize
            ; decl_annotations }
        , String.Map.add m ~key:decl_id ~data:new_name )
    | Stmt.Pattern.For {loopvar; lower; upper; body} ->
        let new_name =
          match String.Map.find_opt loopvar m with
          | Some existing -> existing
          | None -> gen_inline_var fname loopvar in
        ( Stmt.Pattern.For {loopvar= new_name; lower; upper; body}
        , String.Map.add m ~key:loopvar ~data:new_name )
    | Assignment (lhs, type_, e) ->
        let update_name var_name =
          match String.Map.find_opt var_name m with
          | None -> var_name
          | Some var_name' -> var_name' in
        let lhs' = Stmt.Helpers.map_lhs_variable ~f:update_name lhs in
        (Stmt.Pattern.Assignment (lhs', type_, e), m)
    | x -> (x, m) in
  let s, m = map_rec_state_stmt_loc f String.Map.empty stmt in
  name_subst_stmt m s

let subst_args_stmt args es =
  let m = String.Map.of_list (List.combine args es) in
  subst_stmt m

let has_early_returns s =
  let rec return_behavior s =
    match s.Stmt.pattern with
    | Return _ -> `FinalReturn
    | Block l | SList l | Profile (_, l) ->
        let rec find = function
          | [] -> `NoReturn
          | [s] -> return_behavior s
          | s :: tl -> (
              match return_behavior s with
              | `NoReturn -> find tl
              | `FinalReturn | `EarlyReturn -> `EarlyReturn) in
        find l
    | For {body; _} | While (_, body) -> (
        match return_behavior body with `FinalReturn -> `EarlyReturn | r -> r)
    | IfElse (_, thn, els) -> (
        match (return_behavior thn, Option.map ~f:return_behavior els) with
        | `EarlyReturn, _ | _, Some `EarlyReturn -> `EarlyReturn
        | `FinalReturn, _ | _, Some `FinalReturn -> `FinalReturn
        | `NoReturn, (None | Some `NoReturn) -> `NoReturn)
    | _ -> `NoReturn in
  return_behavior s = `EarlyReturn

(* The strategy here is to wrap the function body in a dummy loop, then replace
   returns with breaks. One issue is early return from internal loops - in those
   cases, a break would only break out of the inner loop. The solution is a flag
   variable to indicate whether a 'return' break has been called, and then to
   check if that flag is set after each loop. Then, if a 'return' break is
   called from an inner loop, there's a cascade of breaks all the way out of the
   dummy loop. *)
let handle_early_returns (fname : string) opt_var stmt =
  let returned = gen_inline_var fname "early_ret_check" in
  let set_returned =
    Stmt.
      { pattern=
          Assignment (Stmt.Helpers.lvariable returned, UInt, Expr.Helpers.one)
      ; meta= Location_span.empty } in
  let has_early_return = has_early_returns stmt in
  let generate_inner_breaks stmt_pattern =
    match stmt_pattern with
    | Stmt.Pattern.Return opt_ret -> (
        match (opt_var, opt_ret) with
        | None, None when has_early_return ->
            Stmt.Pattern.SList
              [ set_returned
              ; {pattern= Stmt.Pattern.Break; meta= Location_span.empty} ]
        | None, None -> Block []
        | Some name, Some e when has_early_return ->
            SList
              [ set_returned
              ; Stmt.
                  { pattern=
                      Assignment
                        (Stmt.Helpers.lvariable name, Expr.Typed.type_of e, e)
                  ; meta= Location_span.empty }
              ; {pattern= Break; meta= Location_span.empty} ]
        | Some name, Some e ->
            Assignment (Stmt.Helpers.lvariable name, Expr.Typed.type_of e, e)
        | Some _, None ->
            ICE.internal_error
              "Function should return a value but found an empty return \
               statement." [@coverage off]
        | None, Some _ ->
            ICE.internal_error
              "Expected a void function but found a non-empty return statement."
            [@coverage off])
    | Stmt.Pattern.(For _ | While _) as loop when has_early_return ->
        Stmt.Pattern.SList
          [ Stmt.{pattern= loop; meta= Location_span.empty}
          ; Stmt.
              { pattern=
                  IfElse
                    ( Expr.
                        { pattern= Var returned
                        ; meta=
                            Expr.Typed.Meta.
                              { type_= UInt
                              ; adlevel= DataOnly
                              ; loc= Location_span.empty } }
                    , {pattern= Break; meta= Location_span.empty}
                    , None )
              ; meta= Location_span.empty } ]
    | x -> x in
  if has_early_return then
    Stmt.Pattern.SList
      [ Stmt.
          { pattern=
              Decl
                { decl_adtype= DataOnly
                ; decl_id= returned
                ; decl_type= Sized SInt
                ; initialize= Default
                ; decl_annotations= [] }
          ; meta= Location_span.empty }
      ; Stmt.
          { pattern=
              Assignment
                ( Stmt.Helpers.lvariable returned
                , UInt
                , Expr.
                    { pattern= Lit (Int, "0")
                    ; meta=
                        Expr.Typed.Meta.
                          { type_= UInt
                          ; adlevel= DataOnly
                          ; loc= Location_span.empty } } )
          ; meta= Location_span.empty }
      ; Stmt.
          { pattern=
              Stmt.Pattern.For
                { loopvar= gen_inline_var fname "iterator"
                ; lower=
                    Expr.
                      { pattern= Lit (Int, "1")
                      ; meta=
                          Expr.Typed.Meta.
                            { type_= UInt
                            ; adlevel= DataOnly
                            ; loc= Location_span.empty } }
                ; upper=
                    { pattern= Lit (Int, "1")
                    ; meta=
                        { type_= UInt
                        ; adlevel= DataOnly
                        ; loc= Location_span.empty } }
                ; body= map_rec_stmt_loc generate_inner_breaks stmt }
          ; meta= Location_span.empty } ]
  else (map_rec_stmt_loc generate_inner_breaks stmt).pattern

let inline_list f es =
  let dse_list = List.map ~f es in
  (* function arguments are evaluated from right to left in C++, so we need to
     reverse *)
  let d_list =
    List.concat (List.rev (List.map ~f:(function x, _, _ -> x) dse_list)) in
  let s_list =
    List.concat (List.rev (List.map ~f:(function _, x, _ -> x) dse_list)) in
  let es = List.map ~f:(function _, _, x -> x) dse_list in
  (d_list, s_list, es)

type function_inline_map =
  (Middle.UnsizedType.t option * string list * Stmt.Located.t) String.Map.t

(** Mimicking the behavior of [stan::return_type_t] *)
let call_is_only_data fname es =
  match Fun_kind.suffix_from_name fname with
  | FnJacobian | FnTarget -> (* will be passed lp__ *) false
  | _ ->
      List.for_all es ~f:(fun (e : Expr.Typed.t) ->
          UnsizedType.is_int_type e.meta.type_
          || not (UnsizedType.has_autodiff e.meta.adlevel))

(** When we are inlining and have determined a statement can only touch data, we
    can demote all the interior ad types to generate more correct (and faster)
    code *)
let rec demote_stmt (s : Stmt.Located.t) =
  let rec demote_expr (e : Expr.Typed.t) =
    let data ut = UnsizedType.fill_adtype_for_type DataOnly ut in
    let pattern =
      match Expr.Pattern.map demote_expr e.pattern with
      | Promotion (inner, ut, _) ->
          let ad = data ut in
          if Expr.Typed.adlevel_of inner = ad && Expr.Typed.type_of inner = ut
          then inner.pattern
          else Expr.Pattern.Promotion (inner, ut, data ut)
      | pattern -> pattern in
    {Expr.pattern; meta= {e.meta with adlevel= data e.meta.type_}} in
  let pattern =
    match Stmt.Pattern.map demote_expr demote_stmt s.pattern with
    | Decl ({decl_type= Sized st; _} as decl) ->
        Stmt.Pattern.Decl
          { decl with
            decl_type= Sized st
          ; decl_adtype=
              UnsizedType.fill_adtype_for_type DataOnly
                (SizedType.to_unsized st) }
    | pattern -> pattern in
  {s with pattern}

let compute_suffix_propto propto suffix =
  let open Fun_kind in
  match suffix with
  | FnDist (x, Unnormalized) when propto = Unnormalized ->
      (FnDist (x, Unnormalized), Unnormalized)
  | FnDist (x, _) -> (FnDist (x, Normalized), Normalized)
  | _ -> (suffix, propto)

(* Triple is (declaration list, statement list, return expression) *)
let rec inline_function_expression propto adt fim (Expr.{pattern; _} as e) =
  let inline_expr = inline_function_expression propto adt fim in
  match pattern with
  | Var _ -> ([], [], e)
  | Lit (_, _) -> ([], [], e)
  | Promotion (expr, ut, ad) ->
      let d, sl, expr' = inline_expr expr in
      (d, sl, {e with pattern= Promotion (expr', ut, ad)})
  | FunApp (kind, es) -> (
      match kind with
      | CompilerInternal _ | Operator _ ->
          let d_list, s_list, es = inline_list inline_expr es in
          (d_list, s_list, {e with pattern= FunApp (kind, es)})
      | StanLib (fname, suffix) ->
          let d_list, s_list, es = inline_list inline_expr es in
          let suffix, _ = compute_suffix_propto propto suffix in
          ( d_list
          , s_list
          , {e with pattern= FunApp (Fun_kind.StanLib (fname, suffix), es)} )
      | UserDefined (fname, suffix) -> (
          let suffix, propto = compute_suffix_propto propto suffix in
          match String.Map.find_opt fname fim with
          | None ->
              let d_list, s_list, es = inline_list inline_expr es in
              ( d_list
              , s_list
              , { e with
                  pattern= FunApp (Fun_kind.UserDefined (fname, suffix), es) }
              )
          | Some ((rt, args, _) as callee) ->
              let inline_return_name = gen_inline_var fname "return" in
              let d_list, s_list, es =
                inline_function_arguments fname propto adt fim args es in
              let handle =
                handle_early_returns fname (Some inline_return_name) in
              let body, adt =
                instantiate_inline_body propto fname adt fim callee es in
              let adt = Option.get adt in
              let d_list2, s_list2, (e : Expr.Typed.t) =
                let decl_type =
                  Option.map
                    ~f:(fun t -> unsafe_unsized_to_sized_type (Unsized t))
                    rt
                  |> Option.map ~f:(fun s -> Type.Sized s)
                  |> Option.get in
                let decl_adtype =
                  UnsizedType.fill_adtype_for_type adt
                    (Type.to_unsized decl_type) in
                ( [ Stmt.Pattern.Decl
                      { decl_adtype
                      ; decl_id= inline_return_name
                      ; decl_type
                      ; initialize= Uninit
                      ; decl_annotations= [] } ]
                  (* We should minimize the code that's having its variables
                     replaced to avoid conflict with the (two) new dummy
                     variables introduced by inlining *)
                , [handle body]
                , { pattern= Var inline_return_name
                  ; meta=
                      Expr.Typed.Meta.
                        { type_= Type.to_unsized decl_type
                        ; adlevel= decl_adtype
                        ; loc= Location_span.empty } } ) in
              let d_list = d_list @ d_list2 in
              let s_list = s_list @ s_list2 in
              (d_list, s_list, e)))
  | TernaryIf (e1, e2, e3) ->
      let dl1, sl1, e1 = inline_bind "ternary" "test" propto adt fim e1 in
      let dl2, sl2, e2 = inline_expr e2 in
      let dl3, sl3, e3 = inline_expr e3 in
      ( dl1 @ dl2 @ dl3
      , sl1
        @ [ Stmt.(
              Pattern.IfElse
                ( e1
                , {pattern= block_no_loc sl2; meta= Location_span.empty}
                , Some {pattern= block_no_loc sl3; meta= Location_span.empty} ))
          ]
      , {e with pattern= TernaryIf (e1, e2, e3)} )
  | Indexed (e', i_list) ->
      let dl, sl, e' = inline_expr e' in
      let d_list, s_list, i_list =
        inline_list (inline_function_index propto adt fim) i_list in
      (d_list @ dl, s_list @ sl, {e with pattern= Indexed (e', i_list)})
  | TupleProjection (e', ix) ->
      let dl, sl, e' = inline_expr e' in
      (dl, sl, {e with pattern= TupleProjection (e', ix)})
  | EAnd (e1, e2) ->
      let dl1, sl1, e1 = inline_bind "eand" "test" propto adt fim e1 in
      let dl2, sl2, e2 = inline_expr e2 in
      let sl2 =
        [ Stmt.(
            Pattern.IfElse
              ( e1
              , {pattern= Block (map_no_loc sl2); meta= Location_span.empty}
              , None )) ] in
      (dl1 @ dl2, sl1 @ sl2, {e with pattern= EAnd (e1, e2)})
  | EOr (e1, e2) ->
      let dl1, sl1, e1 = inline_bind "eor" "test" propto adt fim e1 in
      let dl2, sl2, e2 = inline_expr e2 in
      let sl2 =
        [ Stmt.(
            Pattern.IfElse
              ( e1
              , {pattern= Skip; meta= Location_span.empty}
              , Some {pattern= Block (map_no_loc sl2); meta= Location_span.empty}
              )) ] in
      (dl1 @ dl2, sl1 @ sl2, {e with pattern= EOr (e1, e2)})

(** like [inline_function_expression] but the resulting expression is guaranteed
    to be 'simple', i.e. a variable or literal. *)
and inline_bind name tag propto adt fim e =
  let decls, stmts, e = inline_function_expression propto adt fim e in
  match e.pattern with
  | Var _ | Lit _
   |Promotion ({pattern= Var _; _}, _, _)
   |Promotion ({pattern= Lit _; _}, _, _) ->
      (decls, stmts, e)
  | _ ->
      let temp = gen_inline_var name tag in
      ( decls
        @ [ Stmt.Pattern.Decl
              { decl_adtype= e.meta.adlevel
              ; decl_type=
                  Sized (unsafe_unsized_to_sized_type (Unsized e.meta.type_))
              ; decl_id= temp
              ; decl_annotations= []
              ; initialize= Uninit } ]
      , stmts
        @ [ Stmt.Pattern.Assignment
              (Stmt.Helpers.lvariable temp, e.meta.type_, e) ]
      , {e with pattern= Var temp} )

(** very similar to [inline_bind] above, but with a specific optimization to
    declare the arg inline to allow for some extra to_refs to be emitted in C++
*)
and inline_function_arguments fname propto adt fim args es =
  let inline_function_argument (name, e) =
    let decls, stmts, e = inline_function_expression propto adt fim e in
    let bind (e : Expr.Typed.t) =
      let temp = gen_inline_var (fname ^ "_" ^ name) "arg" in
      ( decls
      , stmts (* NB: Breaking the usual pattern on purpose *)
        @ [ Stmt.Pattern.Decl
              { decl_adtype= e.meta.adlevel
              ; decl_type=
                  Sized (unsafe_unsized_to_sized_type (Unsized e.meta.type_))
              ; decl_id= temp
              ; decl_annotations= []
              ; initialize= Assign e } ]
      , {e with pattern= Var temp} ) in
    match e.pattern with
    | Var _ | Lit _
     |Promotion ({pattern= Var _; _}, _, _)
     |Promotion ({pattern= Lit _; _}, _, _) ->
        (decls, stmts, e)
    | Indexed _ when UnsizedType.is_container e.meta.type_ ->
        (* Avoid copies out of indexed expressions *)
        bind (Expr.Helpers.internal_funapp FnToRef [e] e.meta)
    | _ -> bind e in
  inline_list inline_function_argument (List.combine args es)

and inline_function_index propto adt fim i =
  let inline_expr = inline_function_expression propto adt fim in
  match i with
  | All -> ([], [], All)
  | Single e ->
      let dl, sl, e = inline_expr e in
      (dl, sl, Single e)
  | Upfrom e ->
      let dl, sl, e = inline_expr e in
      (dl, sl, Upfrom e)
  | Between (e1, e2) ->
      let dl1, sl1, e1 = inline_expr e1 in
      let dl2, sl2, e2 = inline_expr e2 in
      (dl1 @ dl2, sl1 @ sl2, Between (e1, e2))
  | MultiIndex e ->
      let dl, sl, e = inline_expr e in
      (dl, sl, MultiIndex e)

(** We delay inlining until we actually see a call so that we can compute the
    return ad level in the same way generated C++ would *)
and instantiate_inline_body propto fname adt fim
    ((rt : UnsizedType.t option), args, body) (passed : Expr.Typed.t list) =
  let body = replace_fresh_local_vars fname body in
  let body = subst_args_stmt args passed body in
  let data_call = call_is_only_data fname passed in
  let body = if data_call then demote_stmt body else body in
  let body =
    inline_function_statement propto adt (String.Map.remove fname fim) body
  in
  ( body
  , Option.map rt ~f:(fun rt ->
        if data_call && not (UnsizedType.is_int_type rt) then
          UnsizedType.DataOnly
        else adt) )

and inline_function_statement propto adt fim ?(on_continue = [])
    Stmt.{pattern; meta} =
  let inline_expr = inline_function_expression propto adt fim in
  Stmt.
    { pattern=
        (match pattern with
        | Assignment (lhs, ut, e2) ->
            let e1 = Stmt.Helpers.expr_of_lvalue lhs ~meta:e2.meta in
            (* This inner e2 is wrong. We are giving the wrong type to Var x.
               But it doesn't really matter as we discard it later. *)
            let dl1, sl1, e1 = inline_expr e1 in
            let dl2, sl2, e2 = inline_expr e2 in
            let lhs' =
              match Stmt.Helpers.lvalue_of_expr_opt e1 with
              | Some x -> x
              | None ->
                  ICE.internal_error
                    "Internal error in inline optimization: lhs could not be \
                     converted round-trip to expression" [@coverage off] in
            slist_concat ~meta
              (dl2 @ dl1 @ sl2 @ sl1)
              (Assignment (lhs', ut, e2))
        | TargetPE e ->
            let d, s, e = inline_expr e in
            slist_concat ~meta (d @ s) (TargetPE e)
        | JacobianPE e ->
            let d, s, e = inline_expr e in
            slist_concat ~meta (d @ s) (JacobianPE e)
        | NRFunApp
            (((CompilerInternal _ | StanLib _ | Operator _) as kind), exprs) ->
            let d, s, es = inline_list inline_expr exprs in
            slist_concat ~meta (d @ s) (NRFunApp (kind, es))
        | NRFunApp (UserDefined (fname, sfx), exprs) -> (
            let sfx, propto = compute_suffix_propto propto sfx in
            match String.Map.find_opt fname fim with
            | None ->
                let d, s, es = inline_list inline_expr exprs in
                slist_concat ~meta (d @ s)
                  (NRFunApp (UserDefined (fname, sfx), es))
            | Some ((_, args, _) as callee) ->
                let d, s, es =
                  inline_function_arguments fname propto adt fim args exprs
                in
                let b, _ =
                  instantiate_inline_body propto fname adt fim callee es in
                let b = handle_early_returns fname None b in
                slist_concat ~meta (d @ s)
                  (subst_args_stmt args es
                     {pattern= b; meta= Location_span.empty})
                    .pattern)
        | Return None -> Return None
        | Return (Some expr) ->
            let d, s, e = inline_expr expr in
            slist_concat ~meta (d @ s) (Return (Some e))
        | IfElse (expr, s1, s2) ->
            let d, s, e = inline_expr expr in
            slist_concat ~meta (d @ s)
              (IfElse
                 ( e
                 , inline_function_statement propto adt fim ~on_continue s1
                 , Option.map
                     ~f:(inline_function_statement propto adt fim ~on_continue)
                     s2 ))
        | While (expr, stmt) ->
            let d', s', e = inline_expr expr in
            slist_concat ~meta (d' @ s')
              (While
                 ( e
                 , if List.is_empty s' then
                     inline_function_statement propto adt fim ~on_continue:s'
                       stmt
                   else
                     { pattern=
                         Block
                           ([ inline_function_statement propto adt fim
                                ~on_continue:s' stmt ]
                           @ map_no_loc s')
                     ; meta= Location_span.empty } ))
        | For {loopvar; lower; upper; body} ->
            let d_lower, s_lower, lower = inline_expr lower in
            let d_upper, s_upper, upper = inline_expr upper in
            slist_concat ~meta
              (d_lower @ d_upper @ s_lower @ s_upper)
              (For
                 { loopvar
                 ; lower
                 ; upper
                 ; body=
                     (if List.is_empty s_upper then
                        inline_function_statement propto adt fim
                          ~on_continue:s_upper body
                      else
                        { pattern=
                            Block
                              ([ inline_function_statement propto adt fim
                                   ~on_continue:s_upper body ]
                              @ map_no_loc s_upper)
                        ; meta= Location_span.empty }) })
        | Profile (name, l) ->
            Profile
              ( name
              , List.map l
                  ~f:(inline_function_statement propto adt ~on_continue fim) )
        | Block l ->
            Block
              (List.map l
                 ~f:(inline_function_statement propto adt ~on_continue fim))
        | SList l ->
            SList
              (List.map l
                 ~f:(inline_function_statement propto adt ~on_continue fim))
        | Decl
            { decl_adtype
            ; decl_id
            ; decl_type
            ; initialize= Assign expr
            ; decl_annotations } ->
            let d, s, e = inline_expr expr in
            slist_concat ~meta (d @ s)
              (Decl
                 { decl_adtype
                 ; decl_id
                 ; decl_type
                 ; initialize= Assign e
                 ; decl_annotations })
        | Decl r -> Decl r
        | Skip -> Skip
        | Break -> Break
        | Continue -> slist_concat ~meta on_continue Continue)
    ; meta }

let create_function_inline_map l : function_inline_map =
  let f accum Program.{fdname; fdargs; fdbody; fdrt; _} =
    match fdbody with
    | None -> accum
    | Some fdbody ->
        if String.Map.mem fdname accum then accum
        else
          String.Map.add accum ~key:fdname
            ~data:
              ( UnsizedType.returntype_to_type_opt fdrt
              , List.map ~f:(fun (_, name, _) -> name) fdargs
              , fdbody ) in
  List.fold_left l ~init:String.Map.empty ~f

let function_inlining (mir : Program.Typed.t) =
  (* We add only the functions with a single definition to the inline map.
     Overloaded functions cannot be inlined. *)
  let can_inline =
    List.fold_left mir.functions_block ~init:String.Map.empty
      ~f:(fun accum Program.{fdname; _} ->
        String.Map.update accum ~key:fdname ~f:(fun o ->
            Some (Option.value_map o ~default:true ~f:(fun _ -> false)))) in
  let inlineable_functions =
    List.filter mir.functions_block ~f:(fun Program.{fdname; _} ->
        String.Map.find fdname can_inline) in
  let inline_map = create_function_inline_map inlineable_functions in
  let dataonly_inline_function_statements =
    List.map
      ~f:
        (inline_function_statement Unnormalized UnsizedType.DataOnly inline_map)
  in
  let autodiffable_inline_function_statements =
    List.map
      ~f:
        (inline_function_statement Unnormalized UnsizedType.AutoDiffable
           inline_map) in
  { mir with
    transform_inits= autodiffable_inline_function_statements mir.transform_inits
  ; unconstrain_array=
      autodiffable_inline_function_statements mir.unconstrain_array
  ; log_prob= autodiffable_inline_function_statements mir.log_prob
  ; reverse_mode_log_prob=
      autodiffable_inline_function_statements mir.reverse_mode_log_prob
  ; generate_quantities=
      dataonly_inline_function_statements mir.generate_quantities }

let rec contains_top_break_or_continue Stmt.{pattern; _} =
  match pattern with
  | Break | Continue -> true
  | Assignment (_, _, _)
   |TargetPE _ | JacobianPE _
   |NRFunApp (_, _)
   |Return _ | Decl _
   |While (_, _)
   |For _ | Skip ->
      false
  | Profile (_, l) | Block l | SList l ->
      List.exists l ~f:contains_top_break_or_continue
  | IfElse (_, b1, b2) -> (
      contains_top_break_or_continue b1
      ||
      match b2 with
      | None -> false
      | Some b -> contains_top_break_or_continue b)

let unroll_static_limit = 32

let unroll_static_loops_statement _ =
  let f stmt =
    match stmt with
    | Stmt.Pattern.For {loopvar; lower; upper; body} -> (
        let lower = Partial_evaluator.try_eval_expr lower in
        let upper = Partial_evaluator.try_eval_expr upper in
        match
          (contains_top_break_or_continue body, lower.pattern, upper.pattern)
        with
        | false, Lit (Int, low_str), Lit (Int, up_str) ->
            let low = Int.of_string low_str in
            let up = Int.of_string up_str in
            if up - low > unroll_static_limit then stmt
            else
              let range =
                List.map
                  ~f:(fun i ->
                    Expr.
                      { pattern= Lit (Int, Int.to_string i)
                      ; meta=
                          Expr.Typed.Meta.
                            { type_= UInt
                            ; loc= Location_span.empty
                            ; adlevel= DataOnly } })
                  (List.range low (up + 1)) in
              let stmts =
                List.map
                  ~f:(fun i ->
                    subst_args_stmt [loopvar] [i]
                      {pattern= body.pattern; meta= Location_span.empty})
                  range in
              Stmt.Pattern.SList stmts
        | _ -> stmt)
    | _ -> stmt in
  top_down_map_rec_stmt_loc f

let static_loop_unrolling mir =
  transform_program_blockwise mir unroll_static_loops_statement

let unroll_loop_one_step_statement _ =
  let f stmt : (_, Stmt.Located.t) Stmt.Pattern.t =
    match stmt with
    | Stmt.Pattern.For {loopvar; lower; upper; body}
      when not (contains_top_break_or_continue body) -> (
        let lower, lower_decl =
          if cannot_duplicate_expr lower then
            let lower_name = "_" ^ loopvar ^ "_lower" in
            ( Expr.Helpers.variable lower_name
            , [ { Stmt.pattern=
                    Decl
                      { decl_adtype= DataOnly
                      ; decl_id= lower_name
                      ; decl_type= Sized SInt
                      ; decl_annotations= []
                      ; initialize= Assign lower }
                ; meta= lower.meta.loc } ] )
          else (lower, []) in
        let unrolled =
          Stmt.Pattern.IfElse
            ( Expr.{lower with pattern= FunApp (Operator Geq, [upper; lower])}
            , { Stmt.pattern=
                  (let body_unrolled =
                     subst_args_stmt [loopvar] [lower]
                       {pattern= body.pattern; meta= Location_span.empty} in
                   let (body' : Stmt.Located.t) =
                     { pattern=
                         Stmt.Pattern.For
                           { loopvar
                           ; upper
                           ; body
                           ; lower=
                               { lower with
                                 pattern=
                                   FunApp
                                     ( Operator Plus
                                     , [lower; Expr.Helpers.loop_bottom] ) } }
                     ; meta= Location_span.empty } in
                   match body_unrolled.pattern with
                   | Block stmts -> Block (stmts @ [body'])
                   | _ -> Stmt.Pattern.Block [body_unrolled; body'])
              ; meta= Location_span.empty }
            , None ) in
        match lower_decl with
        | [] -> unrolled
        | decls ->
            Block (decls @ [{pattern= unrolled; meta= Location_span.empty}]))
    | While (e, body) when not (contains_top_break_or_continue body) ->
        IfElse
          ( e
          , { pattern= Block [body; {body with pattern= While (e, body)}]
            ; meta= Location_span.empty }
          , None )
    | _ -> stmt in
  map_rec_stmt_loc f

let one_step_loop_unrolling mir =
  transform_program_blockwise mir unroll_loop_one_step_statement

let can_duplicate_expr e = not (cannot_duplicate_expr e)

let elementwise_operator = function
  | Operator.Times -> Operator.EltTimes
  | Divide -> EltDivide
  | Pow -> EltPow
  | op -> op

let expr_reads_target =
  expr_any (function
    | { pattern= FunApp ((UserDefined (_, FnTarget) | StanLib (_, FnTarget)), _)
      ; _ } ->
        true
    | _ -> false)

type conflicts =
  { target: bool
  ; reads: string Set.Poly.t
  ; writes: string Set.Poly.t
  ; conflicts: string Set.Poly.t
  ; breaks: bool }

let loop_init upper =
  { target= false
  ; reads= expr_var_names_set upper
  ; writes= Set.Poly.empty
  ; conflicts= Set.Poly.empty
  ; breaks= false }

let merge_info (loop : conflicts) {target; reads; writes; _} =
  { loop with
    target= loop.target || target
  ; reads= Set.Poly.union loop.reads reads
  ; writes= Set.Poly.union loop.writes writes
  ; conflicts= Set.Poly.union loop.conflicts (Set.Poly.inter loop.writes writes)
  }

type 'a vector_state =
  | Scalar of 'a (* contains only loop-invariant scalars *)
  | Widened of 'a (* something has been vectorized *)
  | Error
[@@deriving map]

let vectorized_for (meta : Stmt.Located.Meta.t) (conflict_info : conflicts)
    loopvar lower upper body : Stmt.Located.t =
  let dont_read = conflict_info.writes in
  let dont_write = Set.Poly.union conflict_info.reads conflict_info.conflicts in
  let can_vectorize_expr e =
    can_duplicate_expr e && Set.Poly.disjoint dont_read (expr_var_names_set e)
  in
  let is_loop_invariant_expr e =
    (* this function is only called in context where we have already checked
       can_vectorize_expr e *)
    not (Set.Poly.mem loopvar (expr_var_names_set e)) in
  let rec widen (e : Expr.Typed.t) : Expr.Typed.t vector_state =
    match e.meta.type_ with
    | (UInt | UReal | UComplex) when is_loop_invariant_expr e -> Scalar e
    | UInt | UReal -> widen_inner e
    | _ -> Error
  and widen_inner e =
    match e.pattern with
    | Indexed (base, idcs) when is_loop_invariant_expr base -> (
        match widen_indices idcs with
        | None -> Error
        | Some idcs' ->
            let type_ =
              Expr.Helpers.infer_type_of_indexed base.meta.type_ idcs' in
            Widened
              {Expr.pattern= Indexed (base, idcs'); meta= {e.meta with type_}})
    | FunApp (Operator op, args) -> (
        match widen_all args with
        | Error -> Error
        | Scalar args' | Widened args' -> (
            let make_op op =
              match Partial_evaluator.stan_operator_return_type op args' with
              | Some
                  (ReturnType
                     ((UVector | URowVector | UArray (UInt | UReal)) as type_))
                ->
                  Widened
                    Expr.
                      { pattern= FunApp (Operator op, args')
                      ; meta= {e.meta with type_} }
              | _ -> Error in
            match make_op op with
            | Error -> make_op (elementwise_operator op)
            | r -> r))
    | FunApp (StanLib (name, FnPlain), args) -> (
        match widen_all args with
        | Error -> Error
        | Scalar args' | Widened args' -> (
            match Partial_evaluator.stan_math_return_type name args' with
            | Some
                (ReturnType
                   ((UVector | URowVector | UArray (UInt | UReal)) as type_)) ->
                Widened
                  Expr.
                    { pattern= FunApp (StanLib (name, FnPlain), args')
                    ; meta= {e.meta with type_} }
            | _ -> Error))
    | _ -> Error
  and widen_all es =
    (* functions allow widening any and all inputs*)
    List.map ~f:widen es
    |> List.fold_left ~init:(Scalar []) ~f:(fun acc e ->
        match (acc, e) with
        | Scalar ls, Scalar e -> Scalar (e :: ls)
        | (Scalar ls | Widened ls), (Scalar e | Widened e) -> Widened (e :: ls)
        | _ -> Error)
    |> map_vector_state List.rev
  and widen_indices idxs =
    (* must widen exactly one index while all others are invariant scalars *)
    List.fold_left idxs ~init:(Scalar []) ~f:(fun acc i ->
        match (acc, i) with
        | Widened ls, Index.Single e when is_loop_invariant_expr e ->
            Widened (Index.Single e :: ls)
        | Scalar ls, Single {Expr.pattern= Var i; _} when String.equal i loopvar
          ->
            Widened (Between (lower, upper) :: ls)
        | Scalar ls, Single e -> (
            match widen e with
            | Widened e' -> Widened (MultiIndex e' :: ls)
            | Scalar e -> Scalar (Single e :: ls)
            | Error -> Error)
        | _ -> Error)
    |> function
    | Widened ls -> Some (List.rev ls)
    | _ -> None in
  let rec collect acc Stmt.{pattern; meta} =
    let dont_vectorize = (acc, Some Stmt.{pattern; meta}) in
    let swrap_vec pattern = Stmt.{pattern; meta} :: acc in
    let swrap_opt pattern = Some Stmt.{pattern; meta} in
    match pattern with
    | Block stmts -> (
        let acc', stmts = List.fold_left_map stmts ~init:acc ~f:collect in
        ( acc'
        , match List.filter_map ~f:Fun.id stmts with
          | [] -> None
          | stmts -> Block stmts |> swrap_opt ))
    | SList stmts -> (
        let acc', stmts = List.fold_left_map stmts ~init:acc ~f:collect in
        ( acc'
        , match List.filter_map ~f:Fun.id stmts with
          | [] -> None
          | [s] -> Some s
          | stmts -> SList stmts |> swrap_opt ))
    | Profile (name, stmts) -> (
        let acc', stmts = List.fold_left_map stmts ~init:[] ~f:collect in
        ( (if List.is_empty acc' then acc
           else Profile (name, List.rev acc') |> swrap_vec)
        , match List.filter_map ~f:Fun.id stmts with
          | [] -> None
          | stmts -> Profile (name, stmts) |> swrap_opt ))
    | TargetPE
        ({pattern= FunApp (StanLib (name, (FnDist _ as suffix)), args); _} as e)
      when (not conflict_info.target) && can_vectorize_expr e -> (
        match widen_all args with
        | Error -> dont_vectorize
        | Scalar args' ->
            let funapp =
              {e with pattern= FunApp (StanLib (name, suffix), args')} in
            ( TargetPE
                Expr.Helpers.(
                  binop (binop upper Minus (binop lower Minus one)) Times funapp)
              |> swrap_vec
            , None )
        | Widened args'' -> (
            match Partial_evaluator.stan_math_return_type name args'' with
            | Some (ReturnType UReal) ->
                ( TargetPE
                    {e with pattern= FunApp (StanLib (name, suffix), args'')}
                  |> swrap_vec
                , None )
            | _ -> dont_vectorize))
    | Assignment ((LVariable var, idcs), vtype, value)
      when (not (Set.Poly.mem var dont_write))
           && can_vectorize_expr value
           && List.for_all idcs
                ~f:(Index.fold (fun a e -> a && can_vectorize_expr e) true) -> (
        match (widen_indices idcs, widen value) with
        | Some idcs', Widened e
          when UnsizedType.equal e.meta.type_
                 (Expr.Helpers.infer_type_of_indexed vtype idcs') ->
            (Assignment ((LVariable var, idcs'), vtype, e) |> swrap_vec, None)
        | _ -> dont_vectorize)
    | _ -> dont_vectorize in
  let swrap pattern = Stmt.{pattern; meta} in
  if
    conflict_info.breaks
    || not (Set.Poly.disjoint conflict_info.writes (expr_var_names_set upper))
  then For {loopvar; lower; upper; body} |> swrap
  else
    match collect [] body with
    | [], Some body -> For {loopvar; lower; upper; body} |> swrap
    | stmts, Some body ->
        SList ((For {loopvar; lower; upper; body} |> swrap) :: stmts |> List.rev)
        |> swrap
    | [stmt], None -> stmt
    | stmts, None -> SList (stmts |> List.rev) |> swrap

let rec vectorize_stmt : Stmt.Located.t -> Stmt.Located.t = function
  | {pattern= For {loopvar; lower; upper; body}; meta}
    when can_duplicate_expr lower && can_duplicate_expr upper ->
      let loop_info, body = vectorize_stmt_inner (loop_init upper) body in
      vectorized_for meta loop_info loopvar lower upper body
  | {pattern; meta} ->
      {pattern= Stmt.Pattern.map Fun.id vectorize_stmt pattern; meta}

and vectorize_stmt_inner outer_info Stmt.{pattern; meta} :
    conflicts * Stmt.Located.t =
  let collect_reads =
    Stmt.Pattern.fold_map
      (fun c e ->
        { c with
          target= c.target || expr_reads_target e
        ; reads= Set.Poly.union c.reads (expr_var_names_set e) })
      vectorize_stmt_inner in
  match pattern with
  | For {loopvar; lower; upper; body}
    when can_duplicate_expr lower && can_duplicate_expr upper ->
      let loop_info, body = vectorize_stmt_inner (loop_init upper) body in
      ( merge_info outer_info loop_info
      , vectorized_for meta loop_info loopvar lower upper body )
  | Assignment (lval, _, _) ->
      let loop_info, _ = collect_reads outer_info pattern in
      let lhs = Stmt.Helpers.lhs_variable lval in
      if Set.Poly.mem lhs loop_info.writes then
        ( {loop_info with conflicts= Set.Poly.add lhs loop_info.conflicts}
        , {pattern; meta} )
      else
        ( {loop_info with writes= Set.Poly.add lhs loop_info.writes}
        , {pattern; meta} )
  | Decl {decl_id= lhs; initialize= Assign _; _} ->
      let loop_info, _ = collect_reads outer_info pattern in
      if Set.Poly.mem lhs loop_info.writes then
        ( {loop_info with conflicts= Set.Poly.add lhs loop_info.conflicts}
        , {pattern; meta} )
      else
        ( {loop_info with writes= Set.Poly.add lhs loop_info.writes}
        , {pattern; meta} )
  | Break | Continue -> ({outer_info with breaks= true}, {pattern; meta})
  | (For _ | While _) as pattern ->
      let loop_info, pattern = collect_reads outer_info pattern in
      ({loop_info with breaks= outer_info.breaks}, {pattern; meta})
  | _ ->
      let loop_info, pattern = collect_reads outer_info pattern in
      (loop_info, {pattern; meta})

(* Rewrites e.g. [for (n in 1:N) target += normal_lpdf(y[n] | mu[n], sigma)] to
   [target += normal_lpdf(y[1:N] | mu[1:N], sigma)], and [for (n in 1:N) mu[n] =
   alpha + beta * x[n]] to [mu[1:N] = alpha + beta * x[1:N]]. Widening applies
   to all StanLib functions that re-typecheck at a container return type, with
   the operators [*] and [/] replaced by their elementwise variants [.*] and
   [./] if necessary. *)
let vectorize_loops = Program.map Fun.id vectorize_stmt Fun.id

let collapse_lists_statement _ =
  let rec collapse_lists l =
    match l with
    | [] -> []
    | Stmt.{pattern= SList l'; _} :: rest -> l' @ collapse_lists rest
    | x :: rest -> x :: collapse_lists rest in
  let f = function
    | Stmt.Pattern.Block l -> Stmt.Pattern.Block (collapse_lists l)
    | SList l -> SList (collapse_lists l)
    | x -> x in
  map_rec_stmt_loc f

let list_collapsing (mir : Program.Typed.t) =
  transform_program_blockwise mir collapse_lists_statement

let propagation
    (propagation_transfer :
         Stmt.Located.Non_recursive.t LabelMap.t
      -> (module Monotone_framework_sigs.TRANSFER_FUNCTION
            with type labels = int
             and type properties = Expr.Typed.t String.Map.t option))
    (mir : Program.Typed.t) =
  let transform stmt =
    let flowgraph, flowgraph_to_mir =
      Monotone_framework.forward_flowgraph_of_stmt stmt in
    let (module Flowgraph) = flowgraph in
    let values =
      Monotone_framework.propagation_mfp mir
        (module Flowgraph)
        flowgraph_to_mir propagation_transfer in
    let propagate_stmt =
      map_rec_stmt_loc_num flowgraph_to_mir (fun i ->
          subst_stmt_base
            (Option.value ~default:String.Map.empty
               (LabelMap.find i values).entry)) in
    propagate_stmt (LabelMap.find 1 flowgraph_to_mir) in
  transform_program mir transform

let constant_propagation ?(preserve_stability = false) =
  propagation
    (Monotone_framework.constant_propagation_transfer ~preserve_stability)

let expression_propagation ?(preserve_stability = false) mir =
  propagation
    (Monotone_framework.expression_propagation_transfer ~preserve_stability
       (cannot_duplicate_expr ~preserve_stability))
    mir

let copy_propagation mir =
  let globals = Monotone_framework.globals mir in
  propagation (Monotone_framework.copy_propagation_transfer globals) mir

let is_skip_break_continue s =
  match s with Stmt.Pattern.Skip | Break | Continue -> true | _ -> false

(** Remove declarations of local variables that are never mentioned again. *)
let remove_unreferenced_decls globals s =
  let rec remove_unreferenced_decls_stmt used (s : Stmt.Located.t) =
    let remove_unreferenced_decls_list used stmts =
      (* fold_right so that we reach a decl after we have considered every
         statement after it *)
      List.fold_right stmts ~init:([], used) ~f:(fun s (acc, used) ->
          match remove_unreferenced_decls_stmt used s with
          | None -> (acc, used)
          | Some (s', used') -> (s' :: acc, used')) in
    match s.pattern with
    | Decl {initialize= Assign e; _} when cannot_remove_expr e ->
        Some (s, Set.Poly.union used (expr_var_names_set e))
    | Decl {decl_id; _}
      when not (Set.Poly.mem decl_id globals || Set.Poly.mem decl_id used) ->
        None
    | SList l ->
        let l', used = remove_unreferenced_decls_list used l in
        Some ({s with pattern= SList l'}, used)
    | Block l ->
        (* [Block] and [Profile] are scopes, so locals cannot be used later *)
        let l', inner = remove_unreferenced_decls_list Set.Poly.empty l in
        Some ({s with pattern= Block l'}, Set.Poly.union used inner)
    | Profile (name, l) ->
        let l', inner = remove_unreferenced_decls_list Set.Poly.empty l in
        Some ({s with pattern= Profile (name, l')}, Set.Poly.union used inner)
    | IfElse (e, b1, b2) ->
        let b1', used1 = clean_statement used b1 in
        let b2', used2 =
          match b2 with
          | Some b ->
              let b', used' = clean_statement used b in
              (Some b', used')
          | None -> (None, used) in
        Some
          ( {s with pattern= IfElse (e, b1', b2')}
          , Set.Poly.union_list [used1; used2; expr_var_names_set e] )
    | While (e, b) ->
        let b', used' = clean_statement used b in
        Some
          ( {s with pattern= While (e, b')}
          , Set.Poly.union used' (expr_var_names_set e) )
    | For {loopvar; lower; upper; body} ->
        let body', used' = clean_statement used body in
        Some
          ( {s with pattern= For {loopvar; lower; upper; body= body'}}
          , Set.Poly.union_list
              [used'; expr_var_names_set lower; expr_var_names_set upper] )
    | Break | Continue | Skip -> Some (s, used)
    | Decl _ | Assignment _ | TargetPE _ | JacobianPE _ | NRFunApp _ | Return _
      ->
        Some (s, Set.Poly.union used (stmt_referenced_names_set s))
  and clean_statement used stmt =
    match remove_unreferenced_decls_stmt used stmt with
    | Some result -> result
    | None -> ({stmt with pattern= Skip}, used) in
  fst (clean_statement Set.Poly.empty s)

(* TODO: could also implement partial dead code elimination *)
let dead_code_elimination (mir : Program.Typed.t) =
  (* TODO: think about whether we should treat function bodies as local scopes
     in the statement from the POV of a live variables analysis. (Obviously,
     this shouldn't be the case for the purposes of reaching definitions,
     constant propagation, expressions analyses. But I do think that's the right
     way to go about live variables. *)
  let transform s =
    let rev_flowgraph, flowgraph_to_mir =
      Monotone_framework.inverse_flowgraph_of_stmt s in
    let (module Rev_Flowgraph) = rev_flowgraph in
    let live_variables =
      Monotone_framework.live_variables_mfp mir
        (module Rev_Flowgraph)
        flowgraph_to_mir in
    let dead_code_elim_stmt_base i stmt =
      (* NOTE: entry in the reverse flowgraph, so exit in the forward
         flowgraph *)
      let live_variables_s =
        (LabelMap.find i live_variables).Monotone_framework_sigs.entry in
      match stmt with
      | Stmt.Pattern.Assignment (lhs, _, rhs) ->
          if
            Set.Poly.mem (Stmt.Helpers.lhs_variable lhs) live_variables_s
            || cannot_remove_expr rhs
            || List.exists
                 ~f:(idx_any cannot_remove_expr)
                 (Stmt.Helpers.lhs_indices lhs)
          then stmt
          else Skip
      | Decl _ | TargetPE _ | JacobianPE _
       |NRFunApp (_, _)
       |Break | Continue | Return _ | Skip ->
          stmt
      | IfElse (e, b1, b2) -> (
          if
            (* TODO: check if e has side effects, like print, reject, then don't
               optimize? *)
            (not (cannot_remove_expr e))
            && b1.Stmt.pattern = Skip
            && (Option.map ~f:(fun Stmt.{pattern; _} -> pattern) b2 = Some Skip
               || Option.map ~f:(fun Stmt.{pattern; _} -> pattern) b2 = None)
          then Skip
          else
            match e.pattern with
            | _ when Partial_evaluator.is_int 0 e -> (
                match b2 with Some x -> x.pattern | None -> Skip)
            | Lit (_, _) -> b1.pattern
            | _ -> IfElse (e, b1, b2))
      | While (e, b) -> (
          if (not (cannot_remove_expr e)) && b.pattern = Break then Skip
          else
            match e.pattern with
            | _ when Partial_evaluator.is_int 0 e -> Skip
            | _ -> While (e, b))
      | For {loopvar; lower; upper; body} ->
          if
            (not (cannot_remove_expr lower))
            && (not (cannot_remove_expr upper))
            && is_skip_break_continue body.pattern
          then Skip
          else For {loopvar; lower; upper; body}
      | Profile (name, l) ->
          let l' = List.filter ~f:(fun x -> x.Stmt.pattern <> Skip) l in
          if List.is_empty l' then Skip else Profile (name, l')
      | Block l ->
          let l' = List.filter ~f:(fun x -> x.Stmt.pattern <> Skip) l in
          if List.is_empty l' then Skip else Block l'
      | SList l ->
          let l' = List.filter ~f:(fun x -> x.Stmt.pattern <> Skip) l in
          SList l' in
    let dead_code_elim_stmt =
      map_rec_stmt_loc_num flowgraph_to_mir dead_code_elim_stmt_base in
    dead_code_elim_stmt (LabelMap.find 1 flowgraph_to_mir)
    |> remove_unreferenced_decls (Monotone_framework.globals mir) in
  transform_program mir transform

let partial_evaluation p =
  transform_program p Partial_evaluator.eval_stmt
  |> Program.map Partial_evaluator.try_eval_expr Fun.id Fun.id

(** Given a name and Stmt, search the statement for the first assignment where
    that name is the assignee. *)
let rec find_assignment_idx (name : string) Stmt.{pattern; _} =
  match pattern with
  | Stmt.Pattern.Assignment (lval, lhs_ut, (rhs : 'a Expr.t)) ->
      let assign_name = Stmt.Helpers.lhs_variable lval in
      let idx_lst = Stmt.Helpers.lhs_indices lval in
      if
        name = assign_name
        && (not (Set.Poly.mem assign_name (expr_var_names_set rhs)))
        && not
             (rhs.meta.adlevel = UnsizedType.DataOnly
             && UnsizedType.is_array lhs_ut)
      then Some idx_lst
      else None
  | _ -> None

(** Given a list of Stmts, find Decls whose objects are fully assigned to in
    their first assignment and mark them as not needing to be initialized. *)
and unenforce_initialize (lst : Stmt.Located.t list) =
  let rec unenforce_initialize_patt (Stmt.{pattern; _} as stmt) sub_lst =
    match pattern with
    | Stmt.Pattern.Decl ({decl_id; initialize= Default; _} as decl_pat) -> (
        match List.hd sub_lst with
        | Some next_stmt -> (
            match find_assignment_idx decl_id next_stmt with
            | Some idxs when Index.every_index_is_all idxs ->
                { stmt with
                  pattern= Stmt.Pattern.Decl {decl_pat with initialize= Uninit}
                }
            | None | Some _ -> stmt)
        | None -> stmt)
    | Block block_lst ->
        {stmt with pattern= Block (unenforce_initialize block_lst)}
    | SList s_lst -> {stmt with pattern= SList (unenforce_initialize s_lst)}
    (*[] here because we do not want to check out of scope *)
    | While (expr, stmt) ->
        {stmt with pattern= While (expr, unenforce_initialize_patt stmt [])}
    | For ({body; _} as pat) ->
        { stmt with
          pattern= For {pat with body= unenforce_initialize_patt body []} }
    | Profile ((pname : string), stmts) ->
        {stmt with pattern= Profile (pname, unenforce_initialize stmts)}
    | IfElse ((expr : 'a Expr.t), true_stmt, op_false_stmt) ->
        let mod_false_stmt =
          Option.map ~f:(fun x -> unenforce_initialize_patt x []) op_false_stmt
        in
        { stmt with
          pattern=
            IfElse (expr, unenforce_initialize_patt true_stmt [], mod_false_stmt)
        }
    | _ -> stmt in
  match List.hd lst with
  | Some stmt -> (
      match List.tl lst with
      | Some sub_lst ->
          List.cons
            (unenforce_initialize_patt stmt sub_lst)
            (unenforce_initialize sub_lst)
      | None -> lst)
  | None -> lst

(** Take the Mir and perform a transform that requires searching across the list
    inside of each piece of the Mir.
    @param mir The mir
    @param transformer a function that takes in and returns a list of Stmts. *)
let transform_mir_blocks (mir : Program.Typed.t)
    (transformer : Stmt.Located.t list -> Stmt.Located.t list) : Program.Typed.t
    =
  let transformed_functions =
    List.map mir.functions_block ~f:(fun fs ->
        let new_body =
          match fs.Program.fdbody with
          | Some (Stmt.{pattern= SList lst; _} as stmt) ->
              Some {stmt with pattern= SList (transformer lst)}
          | Some (Stmt.{pattern= Block lst; _} as stmt) ->
              Some {stmt with pattern= Block (transformer lst)}
          | alt -> alt in
        {fs with fdbody= new_body}) in
  { Program.functions_block= transformed_functions
  ; input_vars= mir.input_vars
  ; prepare_data= transformer mir.prepare_data
  ; log_prob= transformer mir.log_prob
  ; reverse_mode_log_prob= transformer mir.reverse_mode_log_prob
  ; generate_quantities= transformer mir.generate_quantities
  ; transform_inits= transformer mir.transform_inits
  ; unconstrain_array= transformer mir.unconstrain_array
  ; output_vars= mir.output_vars
  ; prog_name= mir.prog_name
  ; prog_path= mir.prog_path }

let allow_uninitialized_decls mir =
  transform_mir_blocks mir unenforce_initialize

let lazy_code_motion ?(preserve_stability = false) (mir : Program.Typed.t) =
  (* TODO: clean up this code. It is not very pretty. *)
  (* TODO: make lazy code motion operate on transformed parameters and models blocks
     simultaneously *)
  let preprocess_flowgraph =
    let preprocess_flowgraph_base
        (stmt : (Expr.Typed.t, Stmt.Located.t) Stmt.Pattern.t) =
      match stmt with
      | IfElse (e, b1, Some b2) ->
          Stmt.(
            Pattern.IfElse
              ( e
              , { pattern= Block [b1; {pattern= Skip; meta= Location_span.empty}]
                ; meta= Location_span.empty }
              , Some
                  { pattern=
                      Block [b2; {pattern= Skip; meta= Location_span.empty}]
                  ; meta= Location_span.empty } ))
      | IfElse (e, b, None) ->
          IfElse
            ( e
            , { pattern= Block [b; {pattern= Skip; meta= Location_span.empty}]
              ; meta= Location_span.empty }
            , Some {pattern= Skip; meta= Location_span.empty} )
      | While (e, b) ->
          While
            ( e
            , { pattern= Block [b; {pattern= Skip; meta= Location_span.empty}]
              ; meta= Location_span.empty } )
      | For {loopvar; lower; upper; body= b} ->
          For
            { loopvar
            ; lower
            ; upper
            ; body=
                { pattern= Block [b; {pattern= Skip; meta= Location_span.empty}]
                ; meta= Location_span.empty } }
      | _ -> stmt in
    map_rec_stmt_loc preprocess_flowgraph_base in
  let transform s =
    let rev_flowgraph, flowgraph_to_mir =
      Monotone_framework.inverse_flowgraph_of_stmt ~blocks_after_body:false s
    in
    let fwd_flowgraph = Monotone_framework.reverse rev_flowgraph in
    let latest_expr, used_not_latest_expressions_mfp =
      Monotone_framework.lazy_expressions_mfp fwd_flowgraph rev_flowgraph
        flowgraph_to_mir in
    let expression_map =
      let rec collect_expressions accum (e : Expr.Typed.t) =
        match e.pattern with
        | Lit (_, _) -> accum
        | Var _ -> accum
        | _ when cannot_duplicate_expr ~preserve_stability e ->
            (* Immovable expressions might have movable subexpressions *)
            Expr.Pattern.fold collect_expressions accum e.pattern
        | _ -> ExprMap.add accum ~key:e ~data:(Gensym.next ~prefix:"lcm" ())
      in
      ExprSet.fold
        (Monotone_framework.used_expressions_stmt s.pattern)
        ~init:ExprMap.empty
        ~f:(Fun.flip collect_expressions) in
    (* TODO: it'd be more efficient to just not accumulate constants in the
       static analysis *)
    let declarations_list =
      ExprMap.fold expression_map ~init:[] ~f:(fun ~key ~data accum ->
          Stmt.
            { pattern=
                Pattern.Decl
                  { decl_adtype= Expr.Typed.adlevel_of key
                  ; decl_id= data
                  ; decl_type= Type.Unsized (Expr.Typed.type_of key)
                  ; initialize= Default
                  ; decl_annotations= [] (* TODO annotations: correct? *) }
            ; meta= Location_span.empty }
          :: accum) in
    let lazy_code_motion_base i stmt =
      let latest_and_used_after_i =
        ExprSet.inter
          (LabelMap.find i latest_expr)
          (LabelMap.find i used_not_latest_expressions_mfp).entry in
      let to_assign_in_s =
        latest_and_used_after_i
        |> ExprSet.filter ~f:(fun x -> ExprMap.mem x expression_map)
        |> ExprSet.to_list
        |> List.sort ~cmp:(fun e e' ->
            Int.compare (expr_depth e) (expr_depth e')) in
      (* TODO: is this sort doing anything or are they already stored in the
         right order by chance? It appears to not do anything. *)
      let assignments_to_add_to_s =
        List.map
          ~f:(fun e ->
            Stmt.
              { pattern=
                  Assignment
                    ( Stmt.Helpers.lvariable (ExprMap.find e expression_map)
                    , e.meta.type_
                    , e )
              ; meta= Location_span.empty })
          to_assign_in_s in
      let expr_subst_stmt_except_initial_assign m =
        let f stmt =
          match stmt with
          | Stmt.Pattern.Assignment ((LVariable x, []), _, e')
           |Decl {decl_id= x; initialize= Assign e'; _}
            when ExprMap.mem e' m
                 && Expr.Typed.equal {e' with pattern= Var x}
                      (ExprMap.find e' m) ->
              expr_subst_stmt_base (ExprMap.remove e' m) stmt
          | _ -> expr_subst_stmt_base m stmt in
        map_rec_stmt_loc f in
      let expr_map =
        ExprMap.filter
          ~f:(fun key _ ->
            ExprSet.mem key latest_and_used_after_i
            || ExprSet.mem key
                 (LabelMap.find i used_not_latest_expressions_mfp).exit)
          (ExprMap.mapi expression_map ~f:(fun key data ->
               {key with pattern= Var data})) in
      let f = expr_subst_stmt_except_initial_assign expr_map in
      if List.is_empty assignments_to_add_to_s then
        (f Stmt.{pattern= stmt; meta= Location_span.empty}).pattern
      else
        SList
          (List.map ~f
             (assignments_to_add_to_s
             @ [{pattern= stmt; meta= Location_span.empty}])) in
    let lazy_code_motion_stmt =
      map_rec_stmt_loc_num flowgraph_to_mir lazy_code_motion_base in
    Stmt.
      { pattern=
          SList
            (declarations_list
            @ [lazy_code_motion_stmt (LabelMap.find 1 flowgraph_to_mir)])
      ; meta= Location_span.empty } in
  let cleanup =
    let cleanup_base (stmt : (Expr.Typed.t, Stmt.Located.t) Stmt.Pattern.t) :
        (Expr.Typed.t, Stmt.Located.t) Stmt.Pattern.t =
      match stmt with
      | Stmt.(
          Pattern.IfElse
            ( e
            , {pattern= Block [b1; {pattern= Skip; _}]; _}
            , Some {pattern= Block [b2; {pattern= Skip; _}]; _} )) ->
          IfElse (e, b1, Some b2)
      | IfElse
          ( e
          , {pattern= Block [b; {pattern= Skip; _}]; _}
          , Some {pattern= Skip; _} ) ->
          IfElse (e, b, None)
      | While (e, {pattern= Block [b; {pattern= Skip; _}]; _}) -> While (e, b)
      | For
          { loopvar
          ; lower
          ; upper
          ; body= {pattern= Block [b; {pattern= Skip; _}]; _} } ->
          For {loopvar; lower; upper; body= b}
      | _ -> stmt in
    map_rec_stmt_loc cleanup_base in
  transform_program_blockwise mir (fun _ x ->
      cleanup (transform (preprocess_flowgraph x)))

let block_fixing mir =
  transform_program_blockwise mir (fun _ x ->
      (map_rec_stmt_loc (fun stmt ->
           match stmt with
           | IfElse
               ( e
               , {pattern= SList l; meta}
               , Some {pattern= SList l'; meta= smeta'} ) ->
               IfElse
                 ( e
                 , {pattern= Block l; meta}
                 , Some {pattern= Block l'; meta= smeta'} )
           | IfElse (e, {pattern= SList l; meta}, b) ->
               IfElse (e, {pattern= Block l; meta}, b)
           | IfElse (e, b, Some {pattern= SList l'; meta= smeta'}) ->
               IfElse (e, b, Some {pattern= Block l'; meta= smeta'})
           | While (e, {pattern= SList l; meta}) ->
               While (e, {pattern= Block l; meta})
           | For {loopvar; lower; upper; body= {pattern= SList l; meta}} ->
               For {loopvar; lower; upper; body= {pattern= Block l; meta}}
           | _ -> stmt))
        x)

(* TODO: implement SlicStan style optimizer for choosing best program block for each statement. *)
(* TODO: add optimization pass to move declarations down as much as possible and introduce as
   tight as possible local scopes *)
(* TODO: add tests *)
(* TODO: add pass to get rid of redundant declarations? *)

(** A generic optimization pass for finding a minimal set of variables that are
    generated by some circumstance, and then updating the MIR with that set.
    @param transfer_variables:
      the variables in the set after the given statement
    @param update_expr: update an MIR expression given the variable set
    @param update_stmt:
      Function for updating an MIR statement given the variable set
    @param extra_variables:
      add variables that are implied to be in the set (usually empty, sometimes
      unrepresented variables like _in__ variables)
    @param initial_variables: the initial known members of the set of variables
    @param stmt the MIR statement to optimize. *)
let optimize_minimal_variables
    ~(transfer_variables :
          Stmt.Located.Non_recursive.t LabelMap.t
       -> int
       -> string Set.Poly.t
       -> string Set.Poly.t)
    ~(update_expr : string Set.Poly.t -> Expr.Typed.t -> Expr.Typed.t)
    ~(update_stmt :
          (Expr.Typed.t, (Expr.Typed.Meta.t, 'a) Stmt.t) Stmt.Pattern.t
       -> string Set.Poly.t
       -> (Expr.Typed.t, (Expr.Typed.Meta.t, 'a) Stmt.t) Stmt.Pattern.t)
    ?(extra_variables : string Set.Poly.t -> string Set.Poly.t = Fun.id)
    ~(initial_variables : string Set.Poly.t) (stmt : Stmt.Located.t) =
  let rev_flowgraph, flowgraph_to_mir =
    Monotone_framework.inverse_flowgraph_of_stmt stmt in
  let fwd_flowgraph = Monotone_framework.reverse rev_flowgraph in
  let (module Circular_Fwd_Flowgraph) =
    Monotone_framework.make_circular_flowgraph fwd_flowgraph rev_flowgraph in
  let mfp_variables =
    Monotone_framework.minimal_variables_mfp
      (module Circular_Fwd_Flowgraph)
      flowgraph_to_mir initial_variables transfer_variables in
  let optimize_min_vars_stmt_base i stmt_pattern =
    let variable_set = extra_variables (LabelMap.find i mfp_variables).exit in
    let stmt_val =
      Stmt.Pattern.map (update_expr variable_set) (fun x -> x) stmt_pattern
    in
    update_stmt stmt_val variable_set in
  map_rec_stmt_loc_num flowgraph_to_mir optimize_min_vars_stmt_base
    (LabelMap.find 1 flowgraph_to_mir)

(* XXX: This optimization current promotes/demotes entire tuples at once. This
   could be significantly better *)
let optimize_ad_levels (mir : Program.Typed.t) =
  let transfer_ad_variables
      (flowgraph_to_mir : Stmt.Located.Non_recursive.t LabelMap.t) (l : int)
      (ad_variables : string Set.Poly.t) =
    let mir_node = (LabelMap.find l flowgraph_to_mir).pattern in
    let gen =
      match mir_node with
      | Assignment (lval, _, e)
        when expr_reads_target e
             || UnsizedType.is_autodifftype
                @@ Expr.Typed.adlevel_of (update_expr_ad_levels ad_variables e)
        ->
          Set.Poly.singleton (Stmt.Helpers.lhs_variable lval)
      | Decl {decl_id; initialize= Assign e; _}
        when expr_reads_target e
             || UnsizedType.is_autodifftype
                @@ Expr.Typed.adlevel_of (update_expr_ad_levels ad_variables e)
        ->
          Set.Poly.singleton decl_id
      | _ -> Set.Poly.empty in
    let kill =
      match mir_node with
      | Decl {decl_id; decl_adtype= DataOnly; _} -> Set.Poly.singleton decl_id
      | _ -> Set.Poly.empty in
    Monotone_framework.transfer_gen_kill ad_variables gen kill in
  let global_initial_ad_variables =
    Set.Poly.of_list
      (List.filter_map
         ~f:(fun (v, _, Program.{out_block; _}) ->
           match out_block with Parameters -> Some v | _ -> None)
         mir.output_vars) in
  let initial_ad_variables fundef_opt _ =
    match (fundef_opt : Stmt.Located.t Program.fun_def option) with
    | Some {fdargs; fdbody= Some s; _} ->
        let autodiffable_args =
          List.filter_map fdargs ~f:(fun (_, name, ut) ->
              if UnsizedType.is_autodiffable ut then Some name else None) in
        if List.is_empty autodiffable_args then Set.Poly.empty
        else
          (* because the return type of a function will be AD, the only safe
             thing is to treat all variables in the function as possibly AD.
             Note that this only really affects non-inlined functions. *)
          Set.Poly.union (var_declarations s)
            (Set.Poly.of_list autodiffable_args)
    | _ -> global_initial_ad_variables in
  let extra_variables variables =
    Set.Poly.union variables (Set.Poly.map variables ~f:(fun v -> v ^ "_in__"))
  in
  let update_stmt stmt_pattern variable_set =
    match stmt_pattern with
    | Stmt.Pattern.Decl ({decl_id; decl_type; initialize= Assign e; _} as decl)
      when Set.Poly.mem decl_id variable_set
           && UnsizedType.contains_tuple (Type.to_unsized decl_type) ->
        Stmt.Pattern.Decl {decl with decl_adtype= Expr.Typed.adlevel_of e}
    | Stmt.Pattern.Decl ({decl_id; decl_type; _} as decl)
      when Set.Poly.mem decl_id variable_set ->
        Stmt.Pattern.Decl
          { decl with
            decl_adtype=
              UnsizedType.fill_adtype_for_type UnsizedType.AutoDiffable
                (Type.to_unsized decl_type) }
    | Decl ({decl_id; decl_type; _} as decl)
      when not (Set.Poly.mem decl_id variable_set) ->
        let decl_type =
          match decl_type with
          | Sized st -> Type.Sized (SizedType.demote_sizedtype_mem st)
          | u -> u in
        Decl
          { decl with
            decl_type
          ; decl_adtype=
              UnsizedType.fill_adtype_for_type UnsizedType.DataOnly
                (Type.to_unsized decl_type) }
    | s -> s in
  let transform fundef_opt stmt =
    optimize_minimal_variables ~transfer_variables:transfer_ad_variables
      ~update_expr:update_expr_ad_levels ~update_stmt ~extra_variables
      ~initial_variables:(initial_ad_variables fundef_opt stmt)
      stmt in
  transform_program_blockwise mir transform

(** Deduces whether types can be Structures of Arrays (SoA/fast) or Arrays of
    Structs (AoS/slow). See the docs in Mem_pattern.query_demote_stmt/exprs*
    functions for details on the rules surrounding when demotion from SoA -> AoS
    needs to happen.

    This first does a simple iter over the log_prob portion of the MIR, finding
    the names of all matrices (and arrays of matrices) where either the Stan
    math function does not support SoA or the object is single cell accessed
    within a For or While loop. These are the initial variables given to the
    monotone framework. Then log_prob has all matrix like objects and the
    functions that use them to SoA. After that the Monotone framework is used to
    deduce assignment paths of AoS <-> SoA and vice versa which need to be
    demoted to AoS as well as updating functions and objects after these
    assignment passes that then also need to be AoS.

    @param mir: The program's whole MIR. *)
let optimize_soa (mir : Program.Typed.t) =
  Memory_patterns.reset_warnings ();
  let transfer_aos_variables
      (flowgraph_to_mir : Stmt.Located.Non_recursive.t LabelMap.t) (l : int)
      (aos_variables : string Set.Poly.t) =
    let mir_node mir_idx = LabelMap.find mir_idx flowgraph_to_mir in
    let gen = Memory_patterns.query_demotable_stmt aos_variables (mir_node l) in
    Set.Poly.union aos_variables gen in
  let initial_variables =
    List.fold_left ~init:Set.Poly.empty
      ~f:(Memory_patterns.query_initial_demotable_stmt false)
      mir.reverse_mode_log_prob in
  let mod_exprs aos_exits mod_expr =
    map_rec_expr (Memory_patterns.modify_expr_pattern aos_exits) mod_expr in
  let transform stmt =
    optimize_minimal_variables ~transfer_variables:transfer_aos_variables
      ~update_expr:mod_exprs ~update_stmt:Memory_patterns.modify_stmt_pattern
      ~initial_variables stmt in
  let transform' s =
    match transform {pattern= SList s; meta= Location_span.empty} with
    | {pattern= SList (l : Stmt.Located.t list); _} -> l
    | _ ->
        ICE.internal_error
          "Something went wrong with program transformation packing!"
        [@coverage off] in
  {mir with reverse_mode_log_prob= transform' mir.reverse_mode_log_prob}

(* Apparently you need to completely copy/paste type definitions between ml and
   mli files?*)
type optimization_settings =
  { function_inlining: bool
  ; static_loop_unrolling: bool
  ; one_step_loop_unrolling: bool
  ; vectorize_loops: bool
  ; list_collapsing: bool
  ; block_fixing: bool
  ; allow_uninitialized_decls: bool
  ; constant_propagation: bool
  ; expression_propagation: bool
  ; copy_propagation: bool
  ; dead_code_elimination: bool
  ; partial_evaluation: bool
  ; lazy_code_motion: bool
  ; optimize_ad_levels: bool
  ; preserve_stability: bool
  ; optimize_soa: bool }

let settings_const b =
  { function_inlining= b
  ; static_loop_unrolling= b
  ; one_step_loop_unrolling= b
  ; vectorize_loops= b
  ; list_collapsing= b
  ; block_fixing= b
  ; allow_uninitialized_decls= b
  ; constant_propagation= b
  ; expression_propagation= b
  ; copy_propagation= b
  ; dead_code_elimination= b
  ; partial_evaluation= b
  ; lazy_code_motion= b
  ; optimize_ad_levels= b
  ; preserve_stability= not b
  ; optimize_soa= b }

let all_optimizations : optimization_settings = settings_const true
let no_optimizations : optimization_settings = settings_const false

type optimization_pass =
  | Function_inlining
  | Static_loop_unrolling
  | One_step_loop_unrolling
  | Vectorize_loops
  | List_collapsing
  | Block_fixing
  | Allow_uninitialized_decls
  | Constant_propagation
  | Expression_propagation
  | Copy_propagation
  | Dead_code_elimination
  | Partial_evaluation
  | Lazy_code_motion
  | Optimize_ad_levels
  | Preserve_stability
  | Optimize_soa

let set_optimization pass enabled settings =
  match pass with
  | Function_inlining -> {settings with function_inlining= enabled}
  | Static_loop_unrolling -> {settings with static_loop_unrolling= enabled}
  | One_step_loop_unrolling -> {settings with one_step_loop_unrolling= enabled}
  | Vectorize_loops -> {settings with vectorize_loops= enabled}
  | List_collapsing -> {settings with list_collapsing= enabled}
  | Block_fixing -> {settings with block_fixing= enabled}
  | Allow_uninitialized_decls ->
      {settings with allow_uninitialized_decls= enabled}
  | Constant_propagation -> {settings with constant_propagation= enabled}
  | Expression_propagation -> {settings with expression_propagation= enabled}
  | Copy_propagation -> {settings with copy_propagation= enabled}
  | Dead_code_elimination -> {settings with dead_code_elimination= enabled}
  | Partial_evaluation -> {settings with partial_evaluation= enabled}
  | Lazy_code_motion -> {settings with lazy_code_motion= enabled}
  | Optimize_ad_levels -> {settings with optimize_ad_levels= enabled}
  | Preserve_stability -> {settings with preserve_stability= enabled}
  | Optimize_soa -> {settings with optimize_soa= enabled}

let optimization_pass_names =
  [ ("inlining", Function_inlining)
  ; ("static-loop-unrolling", Static_loop_unrolling)
  ; ("one-step-loop-unrolling", One_step_loop_unrolling)
  ; ("vectorize-loops", Vectorize_loops); ("list-collapsing", List_collapsing)
  ; ("block-fixing", Block_fixing)
  ; ("allow-uninitialized-decls", Allow_uninitialized_decls)
  ; ("constant-propagation", Constant_propagation)
  ; ("expression-propagation", Expression_propagation)
  ; ("copy-propagation", Copy_propagation)
  ; ("dead-code-elimination", Dead_code_elimination)
  ; ("partial-evaluation", Partial_evaluation)
  ; ("lazy-code-motion", Lazy_code_motion); ("ad-levels", Optimize_ad_levels)
  ; ("preserve-stability", Preserve_stability); ("soa", Optimize_soa) ]

let optimization_flags =
  List.concat_map optimization_pass_names ~f:(fun (name, pass) ->
      [(name, (pass, true)); ("no-" ^ name, (pass, false))])

type optimization_level = O0 | O1 | Oexperimental

let level_optimizations (lvl : optimization_level) : optimization_settings =
  match lvl with
  | O0 -> no_optimizations
  | O1 ->
      { function_inlining= true
      ; static_loop_unrolling= false
      ; one_step_loop_unrolling= false
      ; vectorize_loops= false
      ; list_collapsing= true
      ; block_fixing= true
      ; constant_propagation= true
      ; expression_propagation= false
      ; copy_propagation= true
      ; dead_code_elimination= true
      ; partial_evaluation= true
      ; lazy_code_motion= false
      ; allow_uninitialized_decls= true
      ; optimize_ad_levels= false
      ; preserve_stability= false
      ; optimize_soa= true }
  | Oexperimental -> all_optimizations

let optimization_suite ?(settings = all_optimizations) mir =
  let preserve_stability = settings.preserve_stability in
  let maybe_optimizations =
    [ (* Phase order. See phase-ordering-nodes.org for details *)
      (* Book section A *)
      (* Book section B *)
      (* Book: Procedure integration *)
      (function_inlining, settings.function_inlining)
      (* Book: Sparse conditional constant propagation *)
    ; (constant_propagation ~preserve_stability, settings.constant_propagation)
      (* Book section C *)
      (* Book: Local and global copy propagation *)
    ; (copy_propagation, settings.copy_propagation)
      (* Book: Sparse conditional constant propagation *)
    ; (constant_propagation ~preserve_stability, settings.constant_propagation)
      (* Book: Dead-code elimination *)
    ; (dead_code_elimination, settings.dead_code_elimination)
      (* Vectorization needs the loops intact, so it runs before one-step
         unrolling. *)
    ; (vectorize_loops, settings.vectorize_loops)
      (* Matthijs: Before lazy code motion to get loop-invariant code motion *)
    ; (one_step_loop_unrolling, settings.one_step_loop_unrolling)
      (* Matthjis: expression_propagation < partial_evaluation *)
    ; ( expression_propagation ~preserve_stability
      , settings.expression_propagation )
      (* Matthjis: partial_evaluation < lazy_code_motion *)
    ; (partial_evaluation, settings.partial_evaluation)
      (* Book: Loop-invariant code motion *)
    ; (lazy_code_motion ~preserve_stability, settings.lazy_code_motion)
      (* Matthijs: lazy_code_motion < copy_propagation TODO: Check if this is
         necessary *)
    ; (copy_propagation, settings.copy_propagation)
      (* Matthijs: Constant propagation before static loop unrolling *)
    ; (constant_propagation ~preserve_stability, settings.constant_propagation)
      (* Book: Loop simplification *)
    ; (static_loop_unrolling, settings.static_loop_unrolling)
      (* Book: Dead-code elimination *)
      (* Matthijs: Everything < Dead-code elimination *)
    ; (dead_code_elimination, settings.dead_code_elimination)
      (* Book: Machine idioms and instruction combining *)
    ; (list_collapsing, settings.list_collapsing)
      (* Book: Machine idioms and instruction combining *)
    ; (optimize_ad_levels, settings.optimize_ad_levels)
      (* hack: optimize_ad_levels should only need to run after optimize_soa,
         but because it can turn variables into data (which are all AoS) it can
         lead to compilation errors due to missing overloads in math. So we run
         it twice to prevent variables that will interact with demoted variables
         from ever getting tagged as SoA compatible. *)
    ; (optimize_soa, settings.optimize_soa)
    ; (optimize_ad_levels, settings.optimize_ad_levels)
      (* Remove decls immediately assigned to *)
    ; (allow_uninitialized_decls, settings.allow_uninitialized_decls)
      (* Book: Machine idioms and instruction combining *)
      (* Matthijs: Everything < block_fixing *)
    ; (block_fixing, settings.block_fixing) ] in
  let optimizations =
    List.filter_map maybe_optimizations ~f:(fun (fn, flag) ->
        if flag then Some fn else None) in
  List.fold_left optimizations ~init:mir ~f:( |> )
