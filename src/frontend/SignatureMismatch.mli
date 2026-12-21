open Middle

type type_mismatch = private
  | DataOnlyError
  | TypeMismatch of UnsizedType.t * UnsizedType.t * details option

and details =
  | SuffixMismatch of Fun_kind.suffix * Fun_kind.suffix
  | ReturnTypeMismatch of UnsizedType.returntype * UnsizedType.returntype
  | InputMismatch of function_mismatch

and function_mismatch = private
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

(** The match result for general (non-variadic) functions *)
type match_result =
  ( UnsizedType.returntype
    * (Middle.Fun_kind.suffix -> Ast.fun_kind)
    * Promotion.t list
    * Location_span.t option
  , signature_error list * bool )
  generic_match_result

val check_convertable_types :
     UnsizedType.autodifftype * UnsizedType.t
  -> UnsizedType.autodifftype * UnsizedType.t
  -> (Promotion.t, type_mismatch) result

val check_compatible_arguments_mod_conv :
     UnsizedType.argumentlist
  -> UnsizedType.argumentlist
  -> (Promotion.t list, function_mismatch) result

val check_compatible_arguments_no_promotion :
     UnsizedType.argumentlist
  -> UnsizedType.argumentlist
  -> (unit, function_mismatch) result

val unique_minimum_promotion :
  ('a * Promotion.t list) list -> ('a * Promotion.t list, 'a list option) result

val matching_function :
  Environment.t -> string -> UnsizedType.argumentlist -> match_result
(** Searches for a function of the given name which can support the required
    argument types. Requires a unique minimum option under type promotion *)

val matching_stanlib_function :
  string -> UnsizedType.argumentlist -> match_result
(** Same as [matching_function] but requires specifically that the function be
    from StanMath (uses [Environment.stan_math_environment]) *)

val check_variadic_args :
     allow_lpdf:bool
  -> UnsizedType.argumentlist
  -> UnsizedType.argumentlist
  -> Location_span.t option
  -> UnsizedType.t
  -> UnsizedType.argumentlist
  -> ( (UnsizedType.t * Location_span.t option) * Promotion.t list
     , UnsizedType.argumentlist * function_mismatch * Location_span.t option )
     result
(** Check variadic function arguments. If a match is found, returns [Ok] of the
    function type and a list of promotions (see [promote]) If none is found,
    returns [Error] of the list of args and a function_mismatch. *)

val data_only_msg : unit Fmt.t

val expected_style : 'a Fmt.t -> 'a Fmt.t
(** Add the formatting style for an expected value *)

val actual_style : 'a Fmt.t -> 'a Fmt.t
(** Add the formatting style for an incorrect actual value *)

val arguments : int Fmt.t
(** Formatter for "arguments" with correct pluralization *)

val quoted : string Fmt.t
(** Formatter for quoting a string *)

val pp_mismatch_details :
  skipped:string list -> Format.formatter -> details -> unit

val to_grace :
     string * UnsizedType.t list * (signature_error list * bool)
  -> (summary:Grace.Diagnostic.Message.t
     * notes:Grace.Diagnostic.Message.t list)

val list_valid_assignmentoperator_rhs :
  UnsizedType.t -> Operator.t -> UnsizedType.t list

val compare_errors : function_mismatch -> function_mismatch -> int
val compare_match_results : match_result -> match_result -> int
