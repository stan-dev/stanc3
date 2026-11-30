open Std
open Std.Compare
open Std.Sexp_conv
open Common

module Pattern = struct
  type litType = Int | Real | Imaginary | Str [@@deriving sexp_of, compare]

  type 'a t =
    | Var of string
    | Lit of litType * string
    | FunApp of 'a Fun_kind.t * 'a list
    | TernaryIf of 'a * 'a * 'a
    | EAnd of 'a * 'a
    | EOr of 'a * 'a
    | Indexed of 'a * 'a Index.t list
    | Promotion of 'a * UnsizedType.t * UnsizedType.autodifftype
    | TupleProjection of 'a * int
  [@@deriving sexp_of, map, compare, fold]

  let pp pp_e ppf = function
    | Var varname -> Fmt.string ppf varname
    | Lit (Str, str) -> Fmt.pf ppf "%S" str
    | Lit (_, str) -> Fmt.string ppf str
    | FunApp (Operator op, [lhs; rhs]) ->
        Fmt.pf ppf "(%a %a %a)" pp_e lhs Operator.pp op pp_e rhs
    | FunApp (Operator (Transpose as op), [v]) ->
        Fmt.pf ppf "(%a %a)" pp_e v Operator.pp op
    | FunApp (Operator op, [v]) -> Fmt.pf ppf "%a(%a)" Operator.pp op pp_e v
    | FunApp (fun_kind, args) ->
        Fmt.pf ppf "%a(@[<hov>%a@])" (Fun_kind.pp pp_e) fun_kind
          Fmt.(list pp_e ~sep:Fmt.comma)
          args
    | TernaryIf (pred, texpr, fexpr) ->
        Fmt.pf ppf "(@[%a@ ?@ %a@ :@ %a@])" pp_e pred pp_e texpr pp_e fexpr
    | Indexed (expr, indices) ->
        Fmt.pf ppf "@[%a%a@]" pp_e expr (Index.pp_indices pp_e) indices
    | TupleProjection (expr, ix) -> Fmt.pf ppf "@[%a.%d@]" pp_e expr ix
    | EAnd (l, r) -> Fmt.pf ppf "%a && %a" pp_e l pp_e r
    | EOr (l, r) -> Fmt.pf ppf "%a || %a" pp_e l pp_e r
    | Promotion (from, ut, ad) ->
        Fmt.pf ppf "promote(@[<hov>%a,@ %a,@ %a@])" pp_e from UnsizedType.pp ut
          UnsizedType.pp_tuple_autodifftype ad
end

(** Defined in a separate module so that we can define [Typed.t] in terms of the
    module name, since [ppx_deriving] does not support the [nonrec] keyword *)
module Fixed = struct
  (** Fixed-point of MIR expressions *)
  type 'a t = {pattern: 'a t Pattern.t; meta: 'a} [@@deriving compare, sexp_of]
end

include Fixed

let rec pp ppf {pattern; _} = (Pattern.pp pp) ppf pattern

let rec rewrite_bottom_up ~f t =
  let x = {t with pattern= Pattern.map (rewrite_bottom_up ~f) t.pattern} in
  f x

(** Expressions with associated location and type *)
module Typed = struct
  module Meta = struct
    type t =
      { type_: UnsizedType.t
      ; loc: (Location_span.t[@sexp.opaque] [@compare.ignore])
      ; adlevel: UnsizedType.autodifftype }
    [@@deriving create, sexp_of, compare]

    let empty =
      create ~type_:UnsizedType.UInt ~adlevel:UnsizedType.DataOnly
        ~loc:Location_span.empty ()
  end

  type t = Meta.t Fixed.t [@@deriving sexp_of, compare]

  let equal t1 t2 = compare t1 t2 = 0
  let type_of {meta= Meta.{type_; _}; _} = type_
  let adlevel_of {meta= Meta.{adlevel; _}; _} = adlevel
  let fun_arg {meta= Meta.{type_; adlevel; _}; _} = (adlevel, type_)
  let pp = pp

  (** Since the type [t] is now concrete (i.e. not a type _constructor_) we can
      construct a [Comparable.S] giving us [Map] and [Set] specialized to the
      type. *)
end

module Helpers = struct
  let int i = {meta= Typed.Meta.empty; pattern= Lit (Int, Int.to_string i)}

  let float i =
    { meta= {Typed.Meta.empty with type_= UReal}
    ; pattern= Lit (Real, Float.to_string i) }

  let complex (r, i) =
    { meta= {Typed.Meta.empty with type_= UComplex}
    ; pattern= FunApp (StanLib ("to_complex", FnPlain), [float r; float i]) }

  let str i = {meta= Typed.Meta.empty; pattern= Lit (Str, i)}
  let variable v = {meta= Typed.Meta.empty; pattern= Var v}
  let zero = int 0
  let one = int 1

  let unary_op op e =
    {meta= Typed.Meta.empty; pattern= FunApp (Operator op, [e])}

  let binop e1 op e2 =
    {meta= Typed.Meta.empty; pattern= FunApp (Operator op, [e1; e2])}

  let int_literal_value (expr : 'a t) =
    match expr.pattern with
    | Lit (Int, digits) -> Int.of_string_opt digits
    | _ -> None

  let%test_unit
      "int_literal_value accepts only integer literals that fit in an int" =
    assert (int_literal_value (int 42) = Some 42);
    assert (int_literal_value (variable "k") = None);
    assert (int_literal_value (binop (int 2) Plus (int 3)) = None);
    assert (
      int_literal_value {meta= (); pattern= Lit (Int, "999999999999999999999")}
      = None)

  let binop_list es op ~default =
    match es with
    | [] -> default
    | head :: rest ->
        List.fold_left ~init:head
          ~f:(fun accum next -> binop accum op next)
          rest

  let row_vector l =
    { meta= {Typed.Meta.empty with type_= URowVector}
    ; pattern= FunApp (CompilerInternal FnMakeRowVec, List.map ~f:float l) }

  let vector l =
    let v = unary_op Transpose (row_vector l) in
    {v with meta= {Typed.Meta.empty with type_= UVector}}

  let matrix l =
    { meta= {Typed.Meta.empty with type_= UMatrix}
    ; pattern= FunApp (CompilerInternal FnMakeRowVec, List.map ~f:row_vector l)
    }

  let complex_row_vector l =
    { meta= {Typed.Meta.empty with type_= UComplexRowVector}
    ; pattern= FunApp (CompilerInternal FnMakeRowVec, List.map ~f:complex l) }

  let complex_vector l =
    let v = unary_op Transpose (complex_row_vector l) in
    {v with meta= {Typed.Meta.empty with type_= UComplexVector}}

  let complex_matrix_from_rows l =
    { meta= {Typed.Meta.empty with type_= UComplexMatrix}
    ; pattern= FunApp (CompilerInternal FnMakeRowVec, l) }

  let matrix_from_rows l =
    { meta= {Typed.Meta.empty with type_= UMatrix}
    ; pattern= FunApp (CompilerInternal FnMakeRowVec, l) }

  let array_expr l =
    let type_ =
      List.hd l |> Option.value_map ~f:Typed.type_of ~default:UnsizedType.UReal
    in
    { meta= {Typed.Meta.empty with type_= UArray type_}
    ; pattern= FunApp (CompilerInternal FnMakeArray, l) }

  let array_literal_elements (expr : 'a t) =
    match expr.pattern with
    | FunApp (CompilerInternal FnMakeArray, elements) -> Some elements
    | _ -> None

  let%test_unit "array_literal_elements preserves element order" =
    let k = variable "k" in
    assert (array_literal_elements (array_expr [int 3; k]) = Some [int 3; k]);
    assert (array_literal_elements (variable "idx") = None)

  let tuple_expr l =
    let type_ = UnsizedType.UTuple (List.map ~f:Typed.type_of l) in
    { meta=
        { Typed.Meta.empty with
          type_
        ; adlevel= TupleAD (List.map ~f:Typed.adlevel_of l) }
    ; pattern= FunApp (CompilerInternal FnMakeTuple, l) }

  let transpose e =
    let new_type =
      match Typed.type_of e with
      | UnsizedType.URowVector -> UnsizedType.UVector
      | UVector -> URowVector
      | UComplexRowVector -> UComplexVector
      | UComplexVector -> UComplexRowVector
      | (UMatrix | UComplexMatrix) as t -> t
      | t ->
          Common.ICE.(
            internal_errorf "Cannot transpose %t" [UnsizedType.pp $ t])
          [@coverage off] in
    let expr = unary_op Transpose e in
    {expr with meta= {expr.meta with type_= new_type}}

  let loop_bottom = one

  let internal_funapp fn args meta =
    {meta; pattern= FunApp (CompilerInternal fn, args)}

  let contains_fn_kind is_fn_kind ?(init = false) e =
    let rec aux accu {pattern; _} =
      accu
      ||
      match pattern with
      | FunApp (kind, _) when is_fn_kind kind -> true
      | x -> Pattern.fold aux accu x in
    aux init e

  let%test "expr contains fn" =
    internal_funapp FnReadData [] ()
    |> contains_fn_kind (function
      | CompilerInternal FnReadData -> true
      | _ -> false)

  let rec infer_type_of_indexed ut indices =
    match (ut, indices) with
    | _, [] -> ut
    | _, [Index.All] | _, [Upfrom _] | _, [Between _] | _, [MultiIndex _] -> ut
    | ( (UnsizedType.UMatrix | UComplexMatrix)
      , [ (All | Upfrom _ | Between _ | MultiIndex _)
        ; (All | Upfrom _ | Between _ | MultiIndex _) ] ) ->
        ut
    | UMatrix, [Single _; (All | Upfrom _ | Between _ | MultiIndex _)] ->
        URowVector
    | UComplexMatrix, [Single _; (All | Upfrom _ | Between _ | MultiIndex _)] ->
        UComplexRowVector
    | UMatrix, [(All | Upfrom _ | Between _ | MultiIndex _); Single _] ->
        UVector
    | UComplexMatrix, [(All | Upfrom _ | Between _ | MultiIndex _); Single _] ->
        UComplexVector
    (* A single index selects a row: [x[1]] is [x[1, : ]]. *)
    | UMatrix, [Single _] -> URowVector
    | UComplexMatrix, [Single _] -> UComplexRowVector
    | UArray t, Single _ :: tl -> infer_type_of_indexed t tl
    | UArray t, (All | Upfrom _ | Between _ | MultiIndex _) :: tl ->
        UArray (infer_type_of_indexed t tl)
    | UMatrix, [Single _; Single _] | (UVector | URowVector), [Single _] ->
        UReal
    | UComplexMatrix, [Single _; Single _]
     |(UComplexVector | UComplexRowVector), [Single _] ->
        UComplex
    | ( (UInt | UReal | UComplex | UTuple _ | UFun _ | UMathLibraryFunction)
      , _ :: _ )
     |(UVector | URowVector | UComplexVector | UComplexRowVector), _ :: _ :: _
     |(UMatrix | UComplexMatrix), _ :: _ :: _ :: _ ->
        ICE.(internal_errorf "Can't index %t" [UnsizedType.pp $ ut])
        [@coverage off]

  (** [add_index expression index] returns an expression that (additionally)
      indexes into the input [expression] by [index].*)
  let add_int_index e i =
    let mtype = infer_type_of_indexed Typed.(type_of e) [i] in
    let meta = Typed.Meta.{e.meta with type_= mtype}
    and pattern =
      match e.pattern with
      | Var _ | TupleProjection _ -> Pattern.Indexed (e, [i])
      | Indexed (e, indices) -> Indexed (e, indices @ [i])
      | _ ->
          ICE.(internal_errorf "Expected Var or Indexed but found %t" [pp $ e])
          [@coverage off] in
    {meta; pattern}

  (** [add_tuple_index expression index] returns an expression that
      (additionally) projects into the input [expression] by the tuple index
      [index]. This will raise an error at runtime if [expression] does not have
      a tuple type. *)
  let add_tuple_index e i =
    let mtype =
      match Typed.type_of e with
      | UTuple ts -> List.nth ts (i - 1)
      | t ->
          ICE.(
            internal_errorf
              "Internal error: Attempted to apply tuple index to an expression \
               %t with non-tuple type: %t"
              [Typed.pp $ e; UnsizedType.pp $ t]) [@coverage off] in
    let adlevel =
      match Typed.adlevel_of e with
      | TupleAD ts -> List.nth ts (i - 1)
      | t ->
          ICE.(
            internal_errorf
              "Internal error: Attempted to apply tuple index to an expression \
               %t with type %t but non-tuple adtype: %t"
              [ Typed.pp $ e; UnsizedType.pp $ Typed.type_of e
              ; UnsizedType.pp_autodifftype $ t ]) [@coverage off] in
    let meta = Typed.Meta.{e.meta with type_= mtype; adlevel} in
    let pattern = Pattern.TupleProjection (e, i) in
    {meta; pattern}

  (** TODO: Make me tail recursive *)
  let rec collect_indices {pattern; _} =
    match pattern with
    | Indexed (obj, indices) -> collect_indices obj @ indices
    | _ -> []

  let compare_ignore_meta e1 e2 = compare (fun _ _ -> 0) e1 e2

  let%expect_test "infer type of indexed" =
    [ ( UnsizedType.UArray UMatrix
      , [Index.Single loop_bottom; Single loop_bottom] )
    ; (UArray (UArray UMatrix), [Single loop_bottom])
    ; (UArray UMatrix, [Single loop_bottom])
    ; (UArray UMatrix, [Upfrom loop_bottom; Single loop_bottom])
    ; ( UArray UMatrix
      , [Single loop_bottom; Single loop_bottom; Single loop_bottom] )
    ; ( UArray UMatrix
      , [Upfrom loop_bottom; Single loop_bottom; Single loop_bottom] )
    ; (UVector, [MultiIndex (variable "idx")])
    ; (URowVector, [MultiIndex (variable "idx")])
    ; (UMatrix, [MultiIndex (variable "idx")])
    ; (UMatrix, [MultiIndex (variable "idx"); Single loop_bottom])
    ; (UArray UVector, [MultiIndex (variable "idx")])
    ; (UArray UVector, [Single loop_bottom; MultiIndex (variable "idx")])
    ; (UMatrix, [Single loop_bottom; Between (loop_bottom, loop_bottom)])
    ; ( UMatrix
      , [Between (loop_bottom, loop_bottom); MultiIndex (variable "idx")] ) ]
    |> List.map ~f:(fun (ut, idx) -> infer_type_of_indexed ut idx)
    |> Fmt.(str "@[<hov>%a@]" (list ~sep:comma UnsizedType.pp))
    |> print_endline;
    [%expect
      {|
      row_vector, array[] matrix, matrix, array[] row_vector, real, array[] real,
      vector, row_vector, matrix, vector, array[] vector, vector, row_vector,
      matrix
      |}]
end
