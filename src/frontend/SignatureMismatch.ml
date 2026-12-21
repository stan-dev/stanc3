open Std
open Std.Sexp_conv
open Middle
module Map = Map.Make (UnsizedType)

let set ctx key data = ctx := Map.add !ctx ~key ~data

let get ctx key =
  match Map.find_opt key !ctx with
  | Some s -> s
  | None ->
      let s = Fmt.str "F%d" (1 + Map.cardinal !ctx) in
      set ctx key s;
      s

(** Like UnsizedType.pp but with opaque names for function types. *)
let pp_unsized_type ctx ppf =
  let rec pp ppf ty =
    match ty with
    | UnsizedType.UInt | UReal | UVector | URowVector | UMatrix | UComplex
     |UMathLibraryFunction | UTuple _ | UComplexRowVector | UComplexVector
     |UComplexMatrix ->
        UnsizedType.pp ppf ty
    | UArray ut ->
        let ut2, d = UnsizedType.unwind_array_type ut in
        let array_str = "[" ^ String.make d ',' ^ "]" in
        Fmt.pf ppf "array%s %a" array_str pp ut2
    | UFun _ -> Fmt.pf ppf "<%s>" (get ctx ty) in
  pp ppf

let pp_fundef ctx ppf =
  let pp_returntype ppf = function
    | UnsizedType.Void -> Fmt.string ppf "void"
    | ReturnType ty -> pp_unsized_type ctx ppf ty in
  let pp_fun_arg ppf (ad, ty) =
    match ad with
    | UnsizedType.DataOnly -> Fmt.pf ppf "data %a" (pp_unsized_type ctx) ty
    | AutoDiffable | TupleAD _ -> pp_unsized_type ctx ppf ty in
  function
  | UnsizedType.UFun (args, rt, _, _) ->
      Fmt.pf ppf "@[<hov>(@[<hov>%a@]) => %a@]"
        Fmt.(list ~sep:comma pp_fun_arg)
        args pp_returntype rt
  | ty -> pp_unsized_type ctx ppf ty

let pp_with_where ctx f ppf x =
  let get_new old =
    ( !ctx
    , Map.filter !ctx ~f:(fun ty _ -> not (Map.mem ty old))
      |> Map.to_list
      |> List.sort ~cmp:(fun (_, id1) (_, id2) -> String.compare id1 id2) )
  in
  let rec pp_where ppf (old, new_) =
    let pp ppf (ty, id) = Fmt.pf ppf "%s = @[<hov>%a@]" id (pp_fundef ctx) ty in
    Fmt.(list ~sep:cut) pp ppf new_;
    let old, new_ = get_new old in
    if not (List.is_empty new_) then Fmt.pf ppf "@,%a" pp_where (old, new_)
  in
  let old = !ctx in
  Fmt.pf ppf "@[<v>%a" f x;
  let old, new_ = get_new old in
  if not (List.is_empty new_) then
    Fmt.pf ppf "@,where @[<v>%a@]" pp_where (old, new_);
  Fmt.pf ppf "@]"

type type_mismatch =
  | DataOnlyError
  | TypeMismatch of UnsizedType.t * UnsizedType.t * details option

and details =
  | SuffixMismatch of Fun_kind.suffix * Fun_kind.suffix
  | ReturnTypeMismatch of UnsizedType.returntype * UnsizedType.returntype
  | InputMismatch of function_mismatch

and function_mismatch =
  | ArgError of int * type_mismatch
  | ArgNumMismatch of int * int

type signature_error =
  (UnsizedType.returntype * UnsizedType.argumentlist * Location_span.t option)
  * function_mismatch

type ('unique, 'error) generic_match_result =
  | UniqueMatch of 'unique
  | AmbiguousMatch of
      (UnsizedType.returntype
      * UnsizedType.argumentlist
      * Location_span.t option)
      list
  | SignatureErrors of 'error
[@@deriving sexp_of]

type match_result =
  ( UnsizedType.returntype
    * (Middle.Fun_kind.suffix -> Ast.fun_kind)
    * Promotion.t list
    * Location_span.t option
  , signature_error list * bool )
  generic_match_result

let compare_types x t1 t2 =
  let open UnsizedType in
  let dx, dt1, dt2 = (count_dims x, count_dims t1, count_dims t2) in
  match (Int.equal dx dt1, Int.equal dx dt2) with
  | true, false -> -1
  | false, true -> 1
  | true, true | false, false -> (
      let sx, st1, st2 =
        (internal_scalar x, internal_scalar t1, internal_scalar t2) in
      match (sx = st1, sx = st2) with
      | true, false -> -1
      | false, true -> 1
      | true, true | false, false -> compare t1 t2)

let rec compare_errors e1 e2 =
  match (e1, e2) with
  | ArgNumMismatch _, ArgNumMismatch _ -> 0
  | ArgError _, ArgNumMismatch _ -> -1
  | ArgNumMismatch _, ArgError _ -> 1
  | ArgError (x, _), ArgError (y, _) when x <> y -> compare y x
  | ArgError (_, e1), ArgError (_, e2) -> (
      match (e1, e2) with
      | DataOnlyError, DataOnlyError -> 0
      | DataOnlyError, TypeMismatch _ -> -1
      | TypeMismatch _, DataOnlyError -> 1
      | TypeMismatch (t1, x1, None), TypeMismatch (t2, x2, None) ->
          let c = UnsizedType.compare x1 x2 in
          if c <> 0 then c else compare_types x1 t1 t2
      | TypeMismatch (_, _, Some _), TypeMismatch (_, _, None) -> 1
      | TypeMismatch (_, _, None), TypeMismatch (_, _, Some _) -> -1
      | TypeMismatch (_, _, Some e1), TypeMismatch (_, _, Some e2) -> (
          match (e1, e2) with
          | SuffixMismatch _, SuffixMismatch _ -> 0
          | ReturnTypeMismatch _, ReturnTypeMismatch _ -> 0
          | InputMismatch e1, InputMismatch e2 -> compare_errors e1 e2
          | SuffixMismatch _, _ | _, InputMismatch _ -> -1
          | InputMismatch _, _ | _, SuffixMismatch _ -> 1))

let compare_match_results e1 e2 =
  (* Sort more informative errors towards the front of lists *)
  match (e1, e2) with
  | SignatureErrors (l1, _), SignatureErrors (l2, _) ->
      Int.compare (List.length l2) (List.length l1)
  | SignatureErrors _, _ -> 1
  | _, SignatureErrors _ -> -1
  | AmbiguousMatch _, AmbiguousMatch _ -> 0
  | AmbiguousMatch _, _ -> 1
  | _, AmbiguousMatch _ -> -1
  | UniqueMatch _, UniqueMatch _ -> 0

let%expect_test "compare_matches" =
  let matches =
    [ UniqueMatch (); AmbiguousMatch []; SignatureErrors ([], ()); UniqueMatch ()
    ; AmbiguousMatch []; SignatureErrors ([()], ()) ] in
  let matches = List.sort matches ~cmp:compare_match_results in
  let open Std.Sexp_conv in
  print_s
    (sexp_of_list
       (sexp_of_generic_match_result sexp_of_unit
          (sexp_of_pair (sexp_of_list sexp_of_unit) sexp_of_unit))
       matches);
  [%expect
    "\n\
    \    ((UniqueMatch ()) (UniqueMatch ()) (AmbiguousMatch ()) \
     (AmbiguousMatch ())\n\
    \     (SignatureErrors ((()) ())) (SignatureErrors (() ())))"]

let rec check_same_type depth t1 t2 =
  let wrap_func = Result.map_error ~f:(fun e -> TypeMismatch (t1, t2, Some e)) in
  match (t1, t2) with
  | t1, t2 when t1 = t2 -> Ok Promotion.NoPromotion
  | UnsizedType.(UReal, UInt) when depth < 1 -> Ok IntToReal
  | UComplex, UInt when depth < 1 -> Ok IntToComplex
  | UComplex, UReal
   |UComplexMatrix, UMatrix
   |UComplexVector, UVector
   |UComplexRowVector, URowVector
    when depth < 1 ->
      Ok RealToComplex
  (* Arrays: Try to recursively promote, but make sure the error is for these
     types, not the recursive call *)
  | UArray nt1, UArray nt2 ->
      check_same_type depth nt1 nt2
      |> Result.map_error ~f:(function
        | TypeMismatch _ -> TypeMismatch (t1, t2, None)
        | e -> e)
  | UTuple nts1, UTuple nts2 -> (
      match List.map2 ~f:(check_same_type depth) nts1 nts2 with
      | exception Invalid_argument _ -> Error (TypeMismatch (t1, t2, None))
      | proms_res -> (
          match Result.all proms_res with
          | Ok proms -> Ok (TuplePromotion proms)
          | Error (TypeMismatch _) -> Error (TypeMismatch (t1, t2, None))
          | Error e -> Error e))
  | UFun (_, _, s1, _), UFun (_, _, s2, _)
    when Fun_kind.compare_no_propto s1 s2 <> 0 ->
      Error (SuffixMismatch (s1, s2)) |> wrap_func
  | UFun (_, rt1, _, _), UFun (_, rt2, _, _) when rt1 <> rt2 ->
      Error (ReturnTypeMismatch (rt1, rt2)) |> wrap_func
  | UFun (l1, _, _, _), UFun (l2, _, _, _) -> (
      match check_compatible_arguments (depth + 1) l2 l1 with
      | Ok _ -> Ok NoPromotion
      | Error e -> Error (InputMismatch e) |> wrap_func)
  | t1, t2 -> Error (TypeMismatch (t1, t2, None))

and check_compatible_arguments depth typs args2 :
    (Promotion.t list, function_mismatch) result =
  match List.combine typs args2 with
  | exception Invalid_argument _ ->
      Error (ArgNumMismatch (List.length typs, List.length args2))
  | l ->
      List.mapi l ~f:(fun i ((ad1, ut1), (ad2, ut2)) ->
          match check_same_type depth ut1 ut2 with
          | Error e -> Error (ArgError (i + 1, e))
          | Ok p ->
              if ad1 = ad2 then Ok p
              else if depth < 2 && UnsizedType.autodifftype_can_convert ad1 ad2
              then Ok p
              else Error (ArgError (i + 1, DataOnlyError)))
      |> Result.all

let check_convertable_types (expected_ad, expected) (actual_ad, actual) =
  match check_same_type 0 expected actual with
  | Ok p when UnsizedType.is_dataonlytype expected_ad -> Ok p
  | Ok _ ->
      Ok
        (Promotion.get_type_promotion_exn (expected_ad, expected)
           (actual_ad, actual))
  | Error e -> Error e

let check_compatible_arguments_mod_conv = check_compatible_arguments 0

let check_compatible_arguments_no_promotion t1 t2 =
  check_compatible_arguments 1 t1 t2 |> Result.map ~f:(Fun.const ())

let max_n_errors = 5

let extract_function_types f =
  let location = Environment.location f in
  match f with
  | Environment.{type_= UFun (args, return, _, mem); kind= `StanMath} ->
      Some (return, args, (fun x -> Ast.StanLib x), mem, location)
  | {type_= UFun (args, return, _, mem); _} ->
      Some (return, args, (fun x -> UserDefined x), mem, location)
  | _ -> None

let unique_minimum_promotion promotion_options =
  let size (_, p) =
    List.fold_left ~init:0 ~f:(fun acc p -> acc + Promotion.promotion_cost p) p
  in
  let sizes = List.map ~f:size promotion_options in
  let min_promotion = List.min_elt ~cmp:Int.compare sizes in
  let sizes_and_promotons = List.combine sizes promotion_options in
  match min_promotion with
  | Some min_depth -> (
      match
        List.filter_map
          ~f:(fun (depth, promotion) ->
            if depth = min_depth then Some promotion else None)
          sizes_and_promotons
      with
      | [ans] -> Ok ans
      | _ :: _ as lst -> Error (Some (List.map ~f:fst lst))
      | [] -> Error None)
  | None -> Error None

let find_compatible_rt function_types args =
  (* NB: Variadic arguments are special-cased in the typechecker and not handled
     here *)
  let matches, errors =
    List.partition_map function_types
      ~f:(fun (rt, tys, funkind_constructor, _, loc) ->
        match check_compatible_arguments 0 tys args with
        | Ok p -> Either.Left (((rt, tys, loc), funkind_constructor), p)
        | Error e -> Right ((rt, tys, loc), e)) in
  match unique_minimum_promotion matches with
  | Ok (((rt, _, l), funkind_constructor), p) ->
      UniqueMatch (rt, funkind_constructor, p, l)
  | Error (Some e) ->
      AmbiguousMatch (List.map ~f:fst e)
      (* return the return types and argument types of ambiguous matches *)
  | Error None ->
      let errors =
        List.sort errors ~cmp:(fun (_, e1) (_, e2) -> compare_errors e1 e2)
      in
      let errors, omitted = List.split_n errors max_n_errors in
      SignatureErrors (errors, not (List.is_empty omitted))

let matching_function env name args =
  let name = Utils.stdlib_distribution_name name in
  let function_types =
    Environment.find env name
    |> List.filter_map ~f:extract_function_types
    |> List.sort ~cmp:(fun (ret1, _, _, _, _) (ret2, _, _, _, _) ->
        UnsizedType.compare_returntype ret1 ret2) in
  find_compatible_rt function_types args

let matching_stanlib_function name args =
  matching_function (Lazy.force Environment.stan_math_environment) name args

let check_variadic_args ~allow_lpdf mandatory_arg_tys mandatory_fun_arg_tys
    location fun_return args =
  let minimal_func_type =
    UnsizedType.UFun (mandatory_fun_arg_tys, ReturnType fun_return, FnPlain, AoS)
  in
  let minimal_args =
    (UnsizedType.AutoDiffable, minimal_func_type) :: mandatory_arg_tys in
  let wrap_err x = Error (minimal_args, ArgError (1, x), location) in
  match args with
  | ( _
    , (UnsizedType.UFun (fun_args, ReturnType return_type, suffix, _) as
       func_type) )
    :: _ ->
      let mandatory, variadic_arg_tys =
        List.split_n fun_args (List.length mandatory_fun_arg_tys) in
      let wrap_func_error x =
        TypeMismatch (minimal_func_type, func_type, Some x) |> wrap_err in
      if
        match suffix with
        | FnPlain -> true
        | (FnDist (Density, _) | FnDist (Mass, _)) when allow_lpdf -> true
        | _ -> false
      then
        match check_compatible_arguments 1 mandatory mandatory_fun_arg_tys with
        | Error x -> wrap_func_error (InputMismatch x)
        | Ok _ -> (
            match check_same_type 1 return_type fun_return with
            | Error _ ->
                wrap_func_error
                  (ReturnTypeMismatch
                     (ReturnType fun_return, ReturnType return_type))
            | Ok _ ->
                let expected_args =
                  ((UnsizedType.AutoDiffable, func_type) :: mandatory_arg_tys)
                  @ variadic_arg_tys in
                check_compatible_arguments 0 expected_args args
                |> Result.map ~f:(fun x -> ((func_type, location), x))
                |> Result.map_error ~f:(fun x -> (expected_args, x, location)))
      else wrap_func_error (SuffixMismatch (FnPlain, suffix))
  | (_, x) :: _ -> TypeMismatch (minimal_func_type, x, None) |> wrap_err
  | [] -> Error ([], ArgNumMismatch (List.length mandatory_arg_tys, 0), location)

let suffix_str = function
  | Fun_kind.FnPlain -> "a pure function"
  | FnRng -> "an rng function"
  | FnDist (Density, _) -> "a probability density function"
  | FnDist (Mass, _) -> "a probability mass function"
  | FnTarget -> "an _lp function"
  | FnJacobian -> "a _jacobian function"

let index_str = function
  | 1 -> "first"
  | 2 -> "second"
  | 3 -> "third"
  | 4 -> "fourth"
  | n -> Fmt.(to_to_string @@ ordinal ()) n

let data_only_msg ppf () =
  let open Fmt in
  pf ppf "@[(%a@ %a.)@]" text
    "Local variables are assumed to depend on parameters; same goes for \
     function inputs unless they are marked with the keyword"
    (styled (`Fg `Green) (quote string))
    "data"

let expected_style pp = Fmt.(styled (`Fg `Green)) pp
let actual_style pp = Fmt.(styled (`Fg `Yellow)) pp
let arguments = Fmt.cardinal ~one:(Fmt.any "argument") ()
let quoted = Fmt.styled (`Fg `Green) Fmt.(quote string)

let pp_mismatch_details ~skipped ppf details =
  let open Fmt in
  let ctx = ref Map.empty in
  let n_skipped = List.length skipped in
  let pp_excluded_message =
    Fmt.if' (n_skipped > 0)
      (Fmt.styled `Faint (fun ppf s ->
           pf ppf " (excluding the %a %a)" (list ~sep:comma string) s arguments
             n_skipped)) in
  let pp_skipped_index_str ppf n =
    pf ppf "%s argument%a"
      (index_str (n - n_skipped))
      pp_excluded_message skipped in
  match details with
  | SuffixMismatch (expected, found) ->
      pf ppf "@[<hov>Expected %a but got %a.@]" (expected_style string)
        (suffix_str expected) (actual_style string) (suffix_str found)
  | ReturnTypeMismatch (expected, found) ->
      pf ppf
        "@[<hov>Expected function returning %a but got function returning %a.@]"
        (expected_style UnsizedType.pp_returntype)
        expected
        (actual_style UnsizedType.pp_returntype)
        found
  | InputMismatch (ArgNumMismatch (expected, found)) ->
      let n_expected = expected - n_skipped in
      let n_found = found - n_skipped in
      pf ppf "@[<hov>Expected %a %a%a@ but got %a %a.@]" (expected_style int)
        n_expected arguments n_expected pp_excluded_message skipped
        (actual_style int) n_found arguments n_found
  | InputMismatch (ArgError (n, DataOnlyError)) ->
      pf ppf "@[<hov>The@ %a is marked data-only.@ %a@]" pp_skipped_index_str n
        data_only_msg ()
  | InputMismatch
      (ArgError
         ( n
         , TypeMismatch
             ( expected
             , found
             , (* NB: these usages are always for first-order mismatches, so no
                  recursion here! *)
               _ ) )) ->
      pp_with_where ctx
        (fun ppf () ->
          pf ppf "@[<hov>The %a must be@ %a but got@ %a.@]" pp_skipped_index_str
            n
            (expected_style @@ pp_unsized_type ctx)
            expected
            (actual_style @@ pp_unsized_type ctx)
            found)
        ppf ()

let to_grace (name, arg_tys, (sigs, omitted)) =
  let open Fmt in
  let ctx = ref Map.empty in
  let rec pp_explain_rec ppf = function
    | ArgError (n, DataOnlyError) ->
        pf ppf "@[<hov>The@ %s@ argument%a@]" (index_str n) text
          " has an incompatible data-qualifier."
    | ArgError (n, TypeMismatch (expected, found, None)) ->
        pf ppf
          "@[<hv>The types for the %s argument are incompatible: one is@,\
          \ %a@ but the other is@,\
          \ %a@]"
          (index_str n) (pp_unsized_type ctx) expected (pp_unsized_type ctx)
          found
    | ArgError (n, TypeMismatch (_, _, Some (SuffixMismatch (expected, found))))
      ->
        pf ppf
          "@[<v>The %s argument is %s but the other is %s. These function \
           types are not compatible.@]"
          (index_str n) (suffix_str expected) (suffix_str found)
    | ArgError (n, TypeMismatch (expected, found, Some (InputMismatch err))) ->
        pf ppf
          "@[<v>The types for the %s argument are incompatible: one is@,\
          \ %a@ but the other is@,\
          \ %a@ @[<v>These are not compatible because:@ @[<hov>%a@]@]@]"
          (index_str n) (pp_fundef ctx) expected (pp_fundef ctx) found
          pp_explain_rec err
    | ArgError (n, TypeMismatch (expected, found, Some (ReturnTypeMismatch _)))
      ->
        pf ppf
          "@[<v>The %s argument must be@,\
          \ %a@ but got@,\
          \ %a@ The return types are different.@]"
          (index_str n) (pp_fundef ctx) expected (pp_fundef ctx) found
    | ArgNumMismatch (expected, found) ->
        pf ppf "One takes %d %a but the other takes %d %a." expected arguments
          expected found arguments found in
  let pp_explain ppf = function
    | ArgError (n, DataOnlyError) ->
        pf ppf "@[<hov>The@ %s@ argument must be %a.@ %a@]" (index_str n)
          (expected_style string) "data-only" data_only_msg ()
    | ArgError (n, TypeMismatch (expected, found, None)) ->
        pf ppf "@[<hv>The %s argument must be@, %a@ but got@, %a@]"
          (index_str n)
          (expected_style @@ pp_unsized_type ctx)
          expected
          (actual_style @@ pp_unsized_type ctx)
          found
    | ArgError (n, TypeMismatch (_, _, Some (SuffixMismatch (expected, found))))
      ->
        pf ppf
          "@[<v>The %s argument must be %a but got %a. These function types \
           are not compatible.@]"
          (index_str n) (expected_style string) (suffix_str expected)
          (actual_style string) (suffix_str found)
    | ArgError (n, TypeMismatch (expected, found, Some (InputMismatch err))) ->
        pf ppf
          "@[<v>The %s argument must be@,\
          \ %a@ but got@,\
          \ %a@ @[<v 2>These are not compatible because:@ @[<hov>%a@]@]@]"
          (index_str n)
          (expected_style @@ pp_fundef ctx)
          expected
          (actual_style @@ pp_fundef ctx)
          found pp_explain_rec err
    | ArgError (n, TypeMismatch (expected, found, Some (ReturnTypeMismatch _)))
      ->
        pf ppf
          "@[<v>The %s argument must be@,\
          \ %a@ but got@,\
          \ %a@ The return types are not compatible.@]"
          (index_str n)
          (expected_style @@ pp_fundef ctx)
          expected
          (actual_style @@ pp_fundef ctx)
          found
    | ArgNumMismatch (expected, found) ->
        pf ppf "Expected %a %a but found %a %a." (expected_style int) expected
          arguments expected (actual_style int) found arguments found in
  let pp_args =
    pp_with_where ctx (fun ppf ->
        pf ppf "(@[<hov>%a@])" (list ~sep:comma (pp_unsized_type ctx))) in
  let pp_signature ppf ((rt, args, _), err) =
    let fun_ty = UnsizedType.UFun (args, rt, FnPlain, AoS) in
    Fmt.pf ppf "%a@ @[<hov 2>  %a@]"
      (pp_with_where ctx (pp_fundef ctx))
      fun_ty pp_explain err in
  let pp_omitted =
    Fmt.if' omitted
      (Fmt.styled `Faint (any "@,(Additional signatures omitted)")) in
  let open Grace.Diagnostic in
  let summary =
    Message.createf "@[Ill-typed arguments supplied to function %a.@]" quoted
      name in
  let notes =
    [ Message.createf "@[<v>%a@ %a@]" (Fmt.styled `Bold string)
        "Supplied arguments:" pp_args arg_tys
    ; Message.createf "@[<v>%a@ %a%a@]" (Fmt.styled `Bold string)
        "Available signatures:"
        (list ~sep:cut pp_signature)
        sigs pp_omitted () ] in
  (~summary, ~notes)

let list_valid_assignmentoperator_rhs lt assop =
  (match assop with
    | Operator.Divide -> Stan_math_signatures.lookup_stan_math_function "divide"
    | assop -> Stan_math_signatures.operator_to_stan_math_signatures assop)
  |> List.concat_map ~f:(function
    | [(ad1, lhs); (ad2, rhs)], UnsizedType.ReturnType rtype, _, _
      when rtype = lhs
           && not
                ((assop = Operator.EltTimes || assop = Operator.EltDivide)
                && UnsizedType.is_scalar_type rtype) ->
        if rhs = UReal then
          [ ( [(ad1, lhs); (ad2, UInt)]
            , UnsizedType.Void
            , Fun_kind.FnPlain
            , Mem_pattern.SoA )
          ; ([(ad1, lhs); (ad2, UReal)], Void, FnPlain, SoA) ]
        else [([(ad1, lhs); (ad2, rhs)], Void, FnPlain, SoA)]
    | _ -> [])
  |> List.filter_map ~f:(fun (args, _, _, _) ->
      match args with
      | [(_, a); (_, b)] -> (
          match check_same_type 0 lt a with Ok _ -> Some b | Error _ -> None)
      | _ -> None)
  |> List.sort_uniq ~cmp:UnsizedType.compare
