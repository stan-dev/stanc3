(** Language functions defined internally by the compiler *)

open Std.Compare
open Std.Sexp_conv

type 'expr t =
  | FnLength
  | FnMakeArray
  | FnMakeTuple
  | FnMakeRowVec
  | FnInf
  | FnNegInf
  (* In AST_to_MIR being used as StanLib *)
  | FnReadData
  | FnReadDeserializer
  (* XXX move these to a backend specific file?*)
  | FnReadParam of
      { constrain: 'expr Transformation.t
      ; dims: 'expr list
      ; mem_pattern: Mem_pattern.t }
  | FnWriteParam of {unconstrain_opt: 'expr Transformation.t option; var: 'expr}
  | FnValidateSize
  | FnValidateSizePositive
  | FnValidateSizeUnitVector
  | FnCheck of {trans: 'expr Transformation.t; var_name: string; var: 'expr}
  | FnPrint
  | FnReject
  | FnFatalError
  | FnResizeToMatch
  | FnNaN
  | FnDeepCopy
  | FnToRef
  | FnReadWriteEventsOpenCL of string
  | FnReturnSoA of string
[@@deriving sexp_of, compare, map, fold]

let to_string
    ?(expr_to_string =
      fun _ ->
        (Common.ICE.internal_error
           "Should not be parsing expression from string in function renaming"
         [@coverage off])) x =
  Sexplib0.Sexp.to_string (sexp_of_t expr_to_string x) ^ "__"

let pp (pp_expr : 'a Fmt.t) ppf internal =
  Fmt.string ppf
    (to_string
       ~expr_to_string:(fun expr -> sexp_of_string (Fmt.str "%a" pp_expr expr))
       internal)

(* Does this function call change state? Can we call it twice with the same
   results?

   E.g., FnReadDeserializer moves the deserializer forward, so calling it again
   has different results

   Useful for optimizations *)
let can_side_effect = function
  | FnReadParam _ | FnReadData | FnReadDeserializer | FnWriteParam _
   |FnValidateSize | FnValidateSizePositive | FnValidateSizeUnitVector
   |FnReadWriteEventsOpenCL _ ->
      true
  | FnLength | FnMakeArray | FnMakeRowVec | FnInf | FnNegInf | FnPrint
   |FnReject | FnFatalError | FnResizeToMatch | FnNaN | FnDeepCopy | FnCheck _
   |FnToRef | FnMakeTuple | FnReturnSoA _ ->
      false
