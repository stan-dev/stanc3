open Middle
open Expr.Helpers
open Analysis_and_optimization.Dependence

let one = int 1
let two = int 2
let three = int 3
let six = int 6
let seven = int 7
let i = variable "i"
let i_plus_one = binop i Plus (int 1)
let i_minus_one = binop i Minus (int 1)
let i_mod_2 = binop i Modulo (int 2)
let i_mod_2_plus_one = binop i_mod_2 Plus (int 1)
let even_i = binop i Times (int 2)
let odd_i = binop even_i Plus (int 1)
let j = variable "j"
let even_j = binop (int 2) Times j
let odd_j = binop even_j Plus (int 1)
let k = variable "k"
let array_type = {Expr.Typed.Meta.empty with type_= UArray UInt}
let unknown_array = Index.MultiIndex Expr.{pattern= Var "idx"; meta= array_type}
let empty_array = Index.MultiIndex (internal_funapp FnMakeArray [] array_type)
let literal_array elements = Index.MultiIndex (array_expr elements)

(* Variables that keep their values between the two accesses. *)
let fixed_vars = Std.Set.Poly.of_list ["i"; "j"; "k"]
let no_fixed_vars = Std.Set.Poly.empty

(* Constructor branches of may_indices_overlap. *)

let%test_unit "All overlaps All, a single index, and an open-ended range" =
  assert (None = may_indices_overlap "" no_fixed_vars All All);
  assert (None = may_indices_overlap "" no_fixed_vars All (Single i));
  assert (None = may_indices_overlap "" no_fixed_vars All (Upfrom three))

let%test_unit "Two open-ended ranges can share an element" =
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom three) (Upfrom seven))

let%test_unit "Single, Single: integer literals overlap exactly when equal" =
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single three) (Single three));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single three) (Single six))

let%test_unit "Single, Upfrom: the starting index is included" =
  let range = Index.Upfrom three in
  assert (
    Some Independent = may_indices_overlap "" no_fixed_vars (Single two) range);
  assert (None = may_indices_overlap "" no_fixed_vars (Single three) range)

let%test_unit "Single, Between: both endpoints are included" =
  let range = Index.Between (three, six) in
  assert (
    Some Independent = may_indices_overlap "" no_fixed_vars (Single two) range);
  assert (None = may_indices_overlap "" no_fixed_vars (Single three) range);
  assert (None = may_indices_overlap "" no_fixed_vars (Single six) range);
  assert (
    Some Independent = may_indices_overlap "" no_fixed_vars (Single seven) range)

let%test_unit "Upfrom, Between: the bounded slice must reach the start" =
  let range = Index.Upfrom three in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars range (Between (one, two)));
  assert (
    None = may_indices_overlap "" no_fixed_vars range (Between (one, three)))

let%test_unit "Between, Between: a shared endpoint is enough to overlap" =
  let left = Index.Between (three, six) and right = Index.Between (six, seven) in
  assert (None = may_indices_overlap "" no_fixed_vars left right);
  assert (None = may_indices_overlap "" no_fixed_vars right left)

let%test_unit "Between, Between: a gap separates two nonempty slices" =
  let left = Index.Between (three, six) and right = Index.Between (one, two) in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars left right);
  assert (Some Independent = may_indices_overlap "" no_fixed_vars right left)

let%test_unit "Between, Between: [2:i] and [i:1] have disjoint outer bounds" =
  let left = Index.Between (two, i) and right = Index.Between (i, one) in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars left right);
  assert (Some Independent = may_indices_overlap "" fixed_vars left right)

let%test_unit "Between, Between: a reversed slice is empty in either position" =
  let reversed = Index.Between (six, three)
  and range = Index.Between (one, seven) in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars reversed range);
  assert (Some Independent = may_indices_overlap "" no_fixed_vars range reversed)

let%test_unit "All, MultiIndex: an empty integer array selects nothing" =
  assert (
    Some Independent = may_indices_overlap "" no_fixed_vars All empty_array);
  assert (
    Some Independent = may_indices_overlap "" no_fixed_vars empty_array All)

let%test_unit "Single, MultiIndex: an empty array has no matching member" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single three) empty_array)

let%test_unit "Single, MultiIndex: neither member matches" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single three)
        (literal_array [one; two]))

let%test_unit "Single, MultiIndex: the first member can be the only match" =
  let single = Index.Single three and array = literal_array [three; one] in
  assert (None = may_indices_overlap "" no_fixed_vars single array);
  assert (None = may_indices_overlap "" no_fixed_vars array single)

let%test_unit "Single, MultiIndex: the second member can be the only match" =
  let single = Index.Single three and array = literal_array [one; three] in
  assert (None = may_indices_overlap "" no_fixed_vars single array);
  assert (None = may_indices_overlap "" no_fixed_vars array single)

let%test_unit "Upfrom, MultiIndex: one array member reaches the start" =
  let range = Index.Upfrom three and array = literal_array [one; three] in
  assert (None = may_indices_overlap "" no_fixed_vars range array);
  assert (None = may_indices_overlap "" no_fixed_vars array range)

let%test_unit "Between, MultiIndex: two members can miss on opposite sides" =
  let range = Index.Between (three, six)
  and array = literal_array [two; seven] in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars range array);
  assert (Some Independent = may_indices_overlap "" no_fixed_vars array range)

let%test_unit "MultiIndex, MultiIndex: the arrays have no member in common" =
  let left = literal_array [three; six] and right = literal_array [one; two] in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars left right);
  assert (Some Independent = may_indices_overlap "" no_fixed_vars right left)

let%test_unit "MultiIndex, MultiIndex: only the second members coincide" =
  let left = literal_array [three; six] and right = literal_array [one; six] in
  assert (None = may_indices_overlap "" no_fixed_vars left right);
  assert (None = may_indices_overlap "" no_fixed_vars right left)

let%test_unit
    "MultiIndex, Between: an unknown array can select an element of [3:6]" =
  let range = Index.Between (three, six) in
  assert (None = may_indices_overlap "" no_fixed_vars unknown_array range);
  assert (None = may_indices_overlap "" no_fixed_vars range unknown_array)

let%test_unit "MultiIndex, Between: an unknown array is disjoint from [6:3]" =
  let reversed = Index.Between (six, three) in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars unknown_array reversed);
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars reversed unknown_array)

let%test_unit "Single, Single: v[i] and v[i + 1] are disjoint when i is fixed" =
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single i) (Single i_plus_one));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single i) (Single i_plus_one));
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Single i) (Single i_plus_one))

let%test_unit
    "Single, Single: v[i] and v[(i % 2) + 1] have opposite parity when i is \
     fixed" =
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single i) (Single i_mod_2_plus_one));
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Single i) (Single i_mod_2_plus_one))

let%test_unit "All, Between: v[(i + 1):i] is empty in both modes" =
  let reversed = Index.Between (i_plus_one, i)
  and forward = Index.Between (i, i_plus_one) in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars All reversed);
  assert (Some Independent = may_indices_overlap "" fixed_vars All reversed);
  assert (None = may_indices_overlap "" no_fixed_vars All forward);
  assert (None = may_indices_overlap "" fixed_vars All forward)

let%test_unit
    "Single, Single: immutable indices still allow independent RNG draws" =
  let draw =
    Expr.
      { pattern= FunApp (StanLib ("categorical_rng", FnRng), [vector [0.5; 0.5]])
      ; meta= Typed.Meta.empty } in
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single draw)
        (Single (binop draw Plus one)));
  assert (
    None
    = may_indices_overlap "" fixed_vars (Single draw)
        (Single (binop draw Plus one)))

let%test_unit "Single, Between: equal stable even bounds exclude 3" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars
        (Between (even_i, even_i))
        (Single three));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single three)
        (Between (even_i, even_i)))

let%test_unit "Single, Between: independent even RNG bounds can enclose 3" =
  let draw =
    Expr.
      { pattern= FunApp (StanLib ("categorical_rng", FnRng), [vector [0.5; 0.5]])
      ; meta= Typed.Meta.empty } in
  let even_draw = binop two Times draw in
  let range = Index.Between (even_draw, even_draw) in
  assert (None = may_indices_overlap "" fixed_vars range (Single three));
  assert (None = may_indices_overlap "" fixed_vars (Single three) range)

let pp_index ppf (index : Expr.Typed.t Index.t) : unit =
  match index with
  | MultiIndex {pattern= FunApp (CompilerInternal FnMakeArray, []); _} ->
      Fmt.string ppf "v[empty_int_array]"
  | MultiIndex {pattern= FunApp (CompilerInternal FnMakeArray, es); _} ->
      Fmt.pf ppf "v[{%a}]" (Fmt.list ~sep:(Fmt.any ", ") Expr.Typed.pp) es
  | _ -> Fmt.pf ppf "v[%a]" (Index.pp Expr.Typed.pp) index

let expect_result ~immutable left right ~expected actual =
  if actual <> expected then
    Fmt.failwith "%a vs %a (immutable=%b): expected %b, got %b" pp_index left
      pp_index right immutable expected actual

(* Arithmetic guards, exercised through Single and Upfrom. *)

let%test_unit "With fixed i, i+1 falls below a range starting at 2+i" =
  let start = binop two Plus i in
  let element = binop i Plus one in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "With fixed i, i-1 falls below a range starting at i+1" =
  let start = binop i Plus one in
  let element = binop i Minus one in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "With fixed i, 1+i falls below a range starting at i-(-2)" =
  let start = binop i Minus (int (-2)) in
  let element = binop one Plus i in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "With fixed i, i-2 falls below a range starting at i-1" =
  let start = binop i Minus one in
  let element = binop i Minus two in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "With fixed i, i falls below a range starting at i-(-1)" =
  let start = binop i Minus (int (-1)) in
  let element = i in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "With fixed i, i-1 falls below a range starting at i" =
  let start = i in
  let element = binop i Minus one in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "With fixed i, i falls below a range starting at 1+i" =
  let start = binop one Plus i in
  let element = i in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "With fixed i, (-1)+i falls below a range starting at i" =
  let start = i in
  let element = binop (int (-1)) Plus i in
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom start) (Single element));
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom element) (Single start));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom element) (Single start))

let%test_unit "Single, Upfrom: commuting a literal summand preserves a gap" =
  let check start element =
    let left = Index.Upfrom start and right = Index.Single element in
    expect_result ~immutable:true left right ~expected:false
      (may_indices_overlap "" fixed_vars left right <> Some Independent) in
  check (binop two Plus i) (binop one Plus i);
  check (binop i Plus two) (binop i Plus one);
  check (binop i Plus two) (binop one Plus i);
  check (binop one Plus i) (binop i Minus one);
  check (binop i Minus (int (-2))) (binop i Plus one);
  check (binop i Plus one) i;
  check i (binop i Plus (int (-1)))

let%test_unit "Single, Upfrom: different variables can close an offset gap" =
  let check start element =
    let left = Index.Upfrom start and right = Index.Single element in
    expect_result ~immutable:true left right ~expected:true
      (may_indices_overlap "" fixed_vars left right <> Some Independent) in
  check (binop two Plus i) (binop j Plus one);
  check (binop i Plus one) (binop j Minus one);
  check (binop i Minus (int (-2))) (binop one Plus j);
  check (binop i Minus one) (binop j Minus two);
  check (binop i Minus (int (-1))) j;
  check i (binop j Minus one);
  check (binop one Plus i) j;
  check i (binop (int (-1)) Plus j)

let%test_unit "Single, Upfrom: independent draws can close an offset gap" =
  let draw =
    Expr.
      { pattern= FunApp (StanLib ("categorical_rng", FnRng), [vector [0.5; 0.5]])
      ; meta= Typed.Meta.empty } in
  let check start element =
    let left = Index.Upfrom start and right = Index.Single element in
    expect_result ~immutable:true left right ~expected:true
      (may_indices_overlap "" fixed_vars left right <> Some Independent) in
  check (binop two Plus draw) (binop draw Plus one);
  check (binop draw Plus one) (binop draw Minus one);
  check (binop draw Minus (int (-2))) (binop one Plus draw);
  check (binop draw Minus one) (binop draw Minus two);
  check (binop draw Minus (int (-1))) draw;
  check draw (binop draw Minus one);
  check (binop one Plus draw) draw;
  check draw (binop (int (-1)) Plus draw)

let%test_unit "Single, Upfrom: remainder excludes the divisor" =
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom one) (Single i_mod_2));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Upfrom two) (Single i_mod_2))

let%test_unit "Single, Upfrom: remainder plus one can reach the divisor" =
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Upfrom two)
        (Single i_mod_2_plus_one));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Upfrom three)
        (Single i_mod_2_plus_one))

let%test_unit
    "Single, Upfrom: zero and negative divisors leave the upper bound unknown" =
  let zero_divisor = binop i Modulo (int 0)
  and negative_divisor = binop i Modulo (int (-2)) in
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Upfrom three) (Single zero_divisor));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Upfrom three)
        (Single negative_divisor));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Upfrom three)
        (Single (binop zero_divisor Plus one)));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Upfrom three)
        (Single (binop negative_divisor Plus one)))

let%test_unit "Single, Single: unary plus and minus preserve parity" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars
        (Single (unary_op PPlus even_i))
        (Single three));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars
        (Single (unary_op PMinus even_i))
        (Single three));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars
        (Single (unary_op PPlus odd_i))
        (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars
        (Single (unary_op PMinus odd_i))
        (Single two))

let%test_unit "Single, Single: adding like parities gives an even sum" =
  let even_plus_even = Index.Single (binop even_i Plus even_j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars even_plus_even (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars even_plus_even (Single three));
  let odd_plus_odd = Index.Single (binop odd_i Plus odd_j) in
  assert (None = may_indices_overlap "" no_fixed_vars odd_plus_odd (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars odd_plus_odd (Single three))

let%test_unit "Single, Single: adding opposite parities gives an odd sum" =
  let even_plus_odd = Index.Single (binop even_i Plus odd_j) in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars even_plus_odd (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars even_plus_odd (Single three));
  let odd_plus_even = Index.Single (binop odd_i Plus even_j) in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars odd_plus_even (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_plus_even (Single three))

let%test_unit "Single, Single: an unknown summand can give either parity" =
  let unknown_plus_even = Index.Single (binop i Plus even_j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars unknown_plus_even (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars unknown_plus_even (Single three));
  let odd_plus_unknown = Index.Single (binop odd_i Plus j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_plus_unknown (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_plus_unknown (Single three))

let%test_unit
    "Single, Single: subtracting like parities gives an even difference" =
  let even_minus_even = Index.Single (binop even_i Minus even_j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars even_minus_even (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars even_minus_even (Single three));
  let odd_minus_odd = Index.Single (binop odd_i Minus odd_j) in
  assert (None = may_indices_overlap "" no_fixed_vars odd_minus_odd (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars odd_minus_odd (Single three))

let%test_unit
    "Single, Single: subtracting opposite parities gives an odd difference" =
  let even_minus_odd = Index.Single (binop even_i Minus odd_j) in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars even_minus_odd (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars even_minus_odd (Single three));
  let odd_minus_even = Index.Single (binop odd_i Minus even_j) in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars odd_minus_even (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_minus_even (Single three))

let%test_unit
    "Single, Single: an unknown operand can give either parity in a difference"
    =
  let unknown_minus_even = Index.Single (binop i Minus even_j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars unknown_minus_even (Single two));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars unknown_minus_even (Single three));
  let odd_minus_unknown = Index.Single (binop odd_i Minus j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_minus_unknown (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_minus_unknown (Single three))

let%test_unit
    "Single, Single: an even factor on either side makes the product even" =
  let even_times_unknown = Index.Single (binop even_i Times j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars even_times_unknown (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars even_times_unknown (Single three));
  let unknown_times_even = Index.Single (binop i Times even_j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars unknown_times_even (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars unknown_times_even (Single three))

let%test_unit "Single, Single: two odd factors give an odd product" =
  let odd_times_odd = Index.Single (binop odd_i Times odd_j) in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars odd_times_odd (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_times_odd (Single three))

let%test_unit
    "Single, Single: an odd factor times an unknown factor can have either \
     parity" =
  let odd_times_unknown = Index.Single (binop odd_i Times j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_times_unknown (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars odd_times_unknown (Single three));
  let unknown_times_odd = Index.Single (binop i Times odd_j) in
  assert (
    None = may_indices_overlap "" no_fixed_vars unknown_times_odd (Single two));
  assert (
    None = may_indices_overlap "" no_fixed_vars unknown_times_odd (Single three))

let%test_unit "Single, Single: even offsets preserve the parity of i % 2" =
  let check shifted =
    let left = Index.Single shifted in
    expect_result ~immutable:true left (Single i) ~expected:true
      (may_indices_overlap "" fixed_vars left (Single i) <> Some Independent);
    expect_result ~immutable:true left (Single i_plus_one) ~expected:false
      (may_indices_overlap "" fixed_vars left (Single i_plus_one)
      <> Some Independent) in
  check (binop i_mod_2 Plus two);
  check (binop two Plus i_mod_2);
  check (binop i_mod_2 Minus two)

let%test_unit "Single, Single: odd offsets flip the parity of i % 2" =
  let check shifted =
    let right = Index.Single shifted in
    expect_result ~immutable:false (Single i) right ~expected:true
      (may_indices_overlap "" no_fixed_vars (Single i) right <> Some Independent);
    expect_result ~immutable:true (Single i) right ~expected:false
      (may_indices_overlap "" fixed_vars (Single i) right <> Some Independent);
    expect_result ~immutable:true (Single j) right ~expected:true
      (may_indices_overlap "" fixed_vars (Single j) right <> Some Independent)
  in
  check (binop i_mod_2 Plus one);
  check (binop one Plus i_mod_2);
  check (binop i_mod_2 Minus one)

let%test_unit
    "Upfrom, Between, MultiIndex: an empty integer array selects nothing" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars empty_array (Upfrom one));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars empty_array (Between (one, seven)));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars empty_array unknown_array);
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars unknown_array empty_array)

let%test_unit "Between: v[7:((i % 2) + 1)] is empty" =
  let reversed = Index.Between (seven, i_mod_2_plus_one) in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars All reversed);
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars reversed unknown_array)

let%test_unit "Between: v[(2i + 1):2i] is empty even when i may change" =
  let reversed = Index.Between (odd_i, even_i) in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Upfrom one) reversed);
  assert (
    Some Independent = may_indices_overlap "" no_fixed_vars reversed (Single j))

let%test_unit "All, Between: v[1:i] and v[i:i] can be nonempty" =
  assert (None = may_indices_overlap "" no_fixed_vars All (Between (one, i)));
  assert (None = may_indices_overlap "" no_fixed_vars All (Between (i, i)))

let%test_unit
    "All: a selection in the first position overlaps the whole dimension" =
  assert (None = may_indices_overlap "" no_fixed_vars (Single i) All);
  assert (None = may_indices_overlap "" no_fixed_vars (Upfrom three) All);
  assert (None = may_indices_overlap "" no_fixed_vars (Between (one, i)) All)

let%test_unit "MultiIndex: an unknown array can select any element" =
  assert (None = may_indices_overlap "" no_fixed_vars unknown_array All);
  assert (
    None = may_indices_overlap "" no_fixed_vars unknown_array (Single three));
  assert (None = may_indices_overlap "" no_fixed_vars unknown_array (Upfrom i));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars unknown_array (literal_array [one]))

let%test_unit "Upfrom, Upfrom: symbolic starts can always meet" =
  assert (
    None = may_indices_overlap "" fixed_vars (Upfrom i) (Upfrom i_plus_one));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Upfrom i_mod_2) (Upfrom k))

let%test_unit
    "Single, Single: a remainder can equal a literal below the divisor" =
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single i_mod_2) (Single one));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single i_mod_2) (Single two));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single i_mod_2_plus_one)
        (Single two));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single i_mod_2_plus_one)
        (Single three))

let%test_unit "Single, Single: values of the same parity can coincide" =
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single one) (Single odd_i));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single two) (Single even_j));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single one) (Single even_i));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single odd_j) (Single six))

let%test_unit
    "Single, Single: v[i - 1] and v[i + 1] are disjoint when i is fixed" =
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single i_minus_one)
        (Single i_plus_one));
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Single i_minus_one) (Single i_plus_one))

let%test_unit
    "Single, Single: v[i % 2] and v[(i % 2) + 1] are disjoint when i is fixed" =
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single i_mod_2)
        (Single i_mod_2_plus_one));
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Single i_mod_2)
        (Single i_mod_2_plus_one))

let%test_unit "Single, Between: v[k:k] selects the same element as v[k]" =
  let singleton = Index.Between (k, k) in
  assert (None = may_indices_overlap "" fixed_vars singleton (Single k));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Between (seven, seven)) (Single two))

let%test_unit "Single, MultiIndex: one possibly equal member is enough" =
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single i) (literal_array [seven; i]));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single one)
        (literal_array [two; odd_i]));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single three)
        (literal_array [i_mod_2; i_mod_2_plus_one]));
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single odd_i)
        (literal_array [even_i; even_j]))

let%test_unit "Single, MultiIndex: v[i] misses v[{i + 1}] when i is fixed" =
  let array = literal_array [i_plus_one] in
  assert (None = may_indices_overlap "" no_fixed_vars (Single i) array);
  assert (Some Independent = may_indices_overlap "" fixed_vars (Single i) array);
  assert (Some Independent = may_indices_overlap "" fixed_vars array (Single i))

let%test_unit
    "MultiIndex, MultiIndex: arrays of odd and even members cannot meet" =
  let left = literal_array [odd_i] and right = literal_array [even_j; two] in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars left right);
  assert (Some Independent = may_indices_overlap "" no_fixed_vars right left)

let%test_unit
    "MultiIndex, MultiIndex: {i, i % 2} misses {i + 1} when i is fixed" =
  let left = literal_array [i; i_mod_2] and right = literal_array [i_plus_one] in
  assert (None = may_indices_overlap "" no_fixed_vars left right);
  assert (Some Independent = may_indices_overlap "" fixed_vars left right)

let%test_unit "Single, Upfrom: v[2i] falls below v[(2i + 1):] when i is fixed" =
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single even_i) (Upfrom odd_i));
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Single even_i) (Upfrom odd_i))

let%test_unit
    "Single, Upfrom: v[6:6] and v[7:7] are compared like v[6] and v[7]" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Between (six, six)) (Upfrom seven));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars
        (Between (seven, seven))
        (Upfrom seven))

let%test_unit "Single, Upfrom: an unknown element can reach any start" =
  assert (None = may_indices_overlap "" no_fixed_vars (Single j) (Upfrom seven));
  assert (None = may_indices_overlap "" no_fixed_vars (Single k) (Upfrom i));
  assert (
    None = may_indices_overlap "" fixed_vars (Single i_plus_one) (Upfrom i))

let%test_unit "Upfrom, MultiIndex: every member below the start misses" =
  let array = literal_array [i; i_minus_one] in
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Upfrom three)
        (literal_array [one; i_mod_2]));
  assert (None = may_indices_overlap "" no_fixed_vars (Upfrom i_plus_one) array);
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom i_plus_one) array)

let%test_unit
    "Upfrom, MultiIndex: v[i:] meets v[{i - 1, i + 1}] when i is fixed" =
  let array = literal_array [i_minus_one; i_plus_one] in
  assert (None = may_indices_overlap "" fixed_vars (Upfrom i) array);
  assert (None = may_indices_overlap "" fixed_vars array (Upfrom i))

let%test_unit "Upfrom, Between: v[7:] misses v[(i % 2):((i % 2) + 1)]" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Upfrom seven)
        (Between (i_mod_2, i_mod_2_plus_one)))

let%test_unit "Upfrom, Between: v[(i + 1):] misses v[1:i] only when i is fixed"
    =
  let range = Index.Between (one, i) in
  assert (None = may_indices_overlap "" no_fixed_vars (Upfrom i_plus_one) range);
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Upfrom i_plus_one) range);
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars range (Upfrom i_plus_one));
  assert (None = may_indices_overlap "" fixed_vars (Upfrom i) range)

let%test_unit
    "Single, Between: a symbolic element can lie between symbolic bounds" =
  assert (
    None
    = may_indices_overlap "" fixed_vars (Single i) (Between (one, i_plus_one)));
  assert (
    None = may_indices_overlap "" no_fixed_vars (Single k) (Between (i, j)));
  assert (
    None
    = may_indices_overlap "" no_fixed_vars (Single i_mod_2_plus_one)
        (Between (two, seven)))

let%test_unit "Single, Between: v[i % 2] lies below v[2:3]" =
  assert (
    Some Independent
    = may_indices_overlap "" no_fixed_vars (Single i_mod_2)
        (Between (two, three)))

let%test_unit
    "Single, Between: v[i - 1] lies below v[i:(i + 1)] when i is fixed" =
  let range = Index.Between (i, i_plus_one) in
  assert (None = may_indices_overlap "" no_fixed_vars (Single i_minus_one) range);
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars (Single i_minus_one) range)

let%test_unit "Between, MultiIndex: v[i:(i + 1)] and v[{i - 1, i}] share only i"
    =
  let range = Index.Between (i, i_plus_one) in
  assert (
    None
    = may_indices_overlap "" fixed_vars range (literal_array [i_minus_one; i]));
  assert (
    Some Independent
    = may_indices_overlap "" fixed_vars range (literal_array [i_minus_one]))

let%test_unit "Between, Between: a remainder upper bound leaves a gap below 2" =
  let left = Index.Between (j, i_mod_2) and right = Index.Between (two, k) in
  assert (Some Independent = may_indices_overlap "" no_fixed_vars left right);
  assert (Some Independent = may_indices_overlap "" no_fixed_vars right left)

let%test_unit
    "Between, Between: v[1:i] and v[(i + 1):7] meet only when i may change" =
  let left = Index.Between (one, i)
  and right = Index.Between (i_plus_one, seven) in
  assert (None = may_indices_overlap "" no_fixed_vars left right);
  assert (Some Independent = may_indices_overlap "" fixed_vars left right)

let%test_unit "Between, Between: v[1:i] and v[i:7] share i" =
  let left = Index.Between (one, i) and right = Index.Between (i, seven) in
  assert (None = may_indices_overlap "" fixed_vars left right);
  assert (None = may_indices_overlap "" fixed_vars right left)

(* Distances in a loop over i, where k keeps its value and the body writes j. *)

let loop_fixed_vars = Std.Set.Poly.singleton "k"

let%test_unit "Loop: v[i + c] and v[i + d] meet at distance c - d" =
  assert (
    Some (Distance (int 0))
    = may_overlap "i" loop_fixed_vars [Subscript (Single i)]
        [Subscript (Single i)]);
  assert (
    Some (Distance (int (-1)))
    = may_overlap "i" loop_fixed_vars [Subscript (Single i)]
        [Subscript (Single i_plus_one)]);
  assert (
    Some (Distance (int 2))
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single i_plus_one)]
        [Subscript (Single i_minus_one)]);
  assert (
    Some (Distance (int (-1)))
    = may_indices_overlap "i" loop_fixed_vars (Single i) (Single i_plus_one))

let%test_unit "Loop: the loop variable changes even when listed as fixed" =
  let even_i_plus_two = binop even_i Plus two in
  assert (
    None
    = may_overlap "i"
        (Std.Set.Poly.of_list ["i"; "k"])
        [Subscript (Single even_i)]
        [Subscript (Single even_i_plus_two)]);
  assert (
    Some Independent
    = may_overlap "" fixed_vars
        [Subscript (Single even_i)]
        [Subscript (Single even_i_plus_two)])

let%test_unit "Loop: a dimension without the loop variable adds no constraint" =
  assert (
    Some (Distance (int 0))
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single i); Subscript (Single k)]
        [Subscript (Single i); Subscript (Single k)]);
  assert (
    Some (Distance (int (-1)))
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single k); Subscript (Single i)]
        [Subscript (Single k); Subscript (Single i_plus_one)])

let%test_unit "Loop: one independent dimension makes the accesses independent" =
  assert (
    Some Independent
    = may_overlap "i" loop_fixed_vars [Subscript (Single k)]
        [Subscript (Single (binop k Plus one))]);
  assert (
    Some Independent
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single i); Subscript (Single one)]
        [Subscript (Single i); Subscript (Single two)]);
  assert (
    Some Independent
    = may_overlap "i" loop_fixed_vars
        [Subscript (Between (one, two))]
        [Subscript (Between (three, six))])

let%test_unit "Loop: two dimensions with different distances never meet" =
  assert (
    Some Independent
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single i_plus_one); Subscript (Single i)]
        [Subscript (Single i); Subscript (Single i)]);
  assert (
    Some (Distance (int 1))
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single i_plus_one); Subscript (Single i_plus_one)]
        [Subscript (Single i); Subscript (Single i)])

let%test_unit "Loop: an index that reads a written variable can meet anywhere" =
  assert (
    None
    = may_overlap "i" loop_fixed_vars [Subscript (Single j)]
        [Subscript (Single (binop j Plus one))]);
  assert (
    None
    = may_overlap "i" loop_fixed_vars [Subscript (Single i)]
        [Subscript (Single j)])

let%test_unit "Loop: v[i] can meet a fixed element in some iteration" =
  assert (
    None
    = may_overlap "i" loop_fixed_vars [Subscript (Single i)]
        [Subscript (Single one)]);
  assert (
    None
    = may_overlap "i" loop_fixed_vars [Subscript (Single k)]
        [Subscript (Single i)])

let%test_unit "Loop: an RNG index can meet at any distance" =
  let draw =
    Expr.
      { pattern= FunApp (StanLib ("categorical_rng", FnRng), [vector [0.5; 0.5]])
      ; meta= Typed.Meta.empty } in
  assert (
    None
    = may_overlap "i" loop_fixed_vars [Subscript (Single draw)]
        [Subscript (Single (binop draw Plus one))])

let%test_unit "Loop: changing indices can still be independent" =
  assert (
    Some Independent
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single i_mod_2)]
        [Subscript (Single three)]);
  assert (
    Some Independent
    = may_overlap "i" loop_fixed_vars
        [Subscript (Single even_i)]
        [Subscript (Single odd_j)])

let%test_unit "Loop: tuple fields must match before the distance counts" =
  assert (
    Some Independent
    = may_overlap "i" loop_fixed_vars [TupleField 1] [TupleField 2]);
  assert (
    Some (Distance (int (-1)))
    = may_overlap "i" loop_fixed_vars
        [TupleField 1; Subscript (Single i)]
        [TupleField 1; Subscript (Single i_plus_one)])

let%test_unit "Loop: a whole variable or a mixed step gives no distance" =
  assert (None = may_overlap "i" loop_fixed_vars [] [Subscript (Single i)]);
  assert (None = may_overlap "i" loop_fixed_vars [Subscript (Single i)] []);
  assert (
    None = may_overlap "i" loop_fixed_vars [Subscript (Single i)] [TupleField 1]);
  assert (
    None = may_overlap "i" loop_fixed_vars [TupleField 1] [Subscript (Single i)])
