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

(* Constructor branches of may_indices_overlap. *)

let%test_unit "All overlaps All, a single index, and an open-ended range" =
  assert (may_indices_overlap All All);
  assert (may_indices_overlap All (Single i));
  assert (may_indices_overlap All (Upfrom three))

let%test_unit "Two open-ended ranges can share an element" =
  assert (may_indices_overlap (Upfrom three) (Upfrom seven))

let%test_unit "Single, Single: integer literals overlap exactly when equal" =
  assert (may_indices_overlap (Single three) (Single three));
  assert (not (may_indices_overlap (Single three) (Single six)))

let%test_unit "Single, Upfrom: the starting index is included" =
  let range = Index.Upfrom three in
  assert (not (may_indices_overlap (Single two) range));
  assert (may_indices_overlap (Single three) range)

let%test_unit "Single, Between: both endpoints are included" =
  let range = Index.Between (three, six) in
  assert (not (may_indices_overlap (Single two) range));
  assert (may_indices_overlap (Single three) range);
  assert (may_indices_overlap (Single six) range);
  assert (not (may_indices_overlap (Single seven) range))

let%test_unit "Upfrom, Between: the bounded slice must reach the start" =
  let range = Index.Upfrom three in
  assert (not (may_indices_overlap range (Between (one, two))));
  assert (may_indices_overlap range (Between (one, three)))

let%test_unit "Between, Between: a shared endpoint is enough to overlap" =
  let left = Index.Between (three, six) and right = Index.Between (six, seven) in
  assert (may_indices_overlap left right);
  assert (may_indices_overlap right left)

let%test_unit "Between, Between: a gap separates two nonempty slices" =
  let left = Index.Between (three, six) and right = Index.Between (one, two) in
  assert (not (may_indices_overlap left right));
  assert (not (may_indices_overlap right left))

let%test_unit "Between, Between: [2:i] and [i:1] have disjoint outer bounds" =
  let left = Index.Between (two, i) and right = Index.Between (i, one) in
  assert (not (may_indices_overlap ~immutable:false left right));
  assert (not (may_indices_overlap ~immutable:true left right))

let%test_unit "Between, Between: a reversed slice is empty in either position" =
  let reversed = Index.Between (six, three)
  and range = Index.Between (one, seven) in
  assert (not (may_indices_overlap reversed range));
  assert (not (may_indices_overlap range reversed))

let%test_unit "All, MultiIndex: an empty integer array selects nothing" =
  assert (not (may_indices_overlap All empty_array));
  assert (not (may_indices_overlap empty_array All))

let%test_unit "Single, MultiIndex: an empty array has no matching member" =
  assert (not (may_indices_overlap (Single three) empty_array))

let%test_unit "Single, MultiIndex: neither member matches" =
  assert (not (may_indices_overlap (Single three) (literal_array [one; two])))

let%test_unit "Single, MultiIndex: the first member can be the only match" =
  let single = Index.Single three and array = literal_array [three; one] in
  assert (may_indices_overlap single array);
  assert (may_indices_overlap array single)

let%test_unit "Single, MultiIndex: the second member can be the only match" =
  let single = Index.Single three and array = literal_array [one; three] in
  assert (may_indices_overlap single array);
  assert (may_indices_overlap array single)

let%test_unit "Upfrom, MultiIndex: one array member reaches the start" =
  let range = Index.Upfrom three and array = literal_array [one; three] in
  assert (may_indices_overlap range array);
  assert (may_indices_overlap array range)

let%test_unit "Between, MultiIndex: two members can miss on opposite sides" =
  let range = Index.Between (three, six)
  and array = literal_array [two; seven] in
  assert (not (may_indices_overlap range array));
  assert (not (may_indices_overlap array range))

let%test_unit "MultiIndex, MultiIndex: the arrays have no member in common" =
  let left = literal_array [three; six] and right = literal_array [one; two] in
  assert (not (may_indices_overlap left right));
  assert (not (may_indices_overlap right left))

let%test_unit "MultiIndex, MultiIndex: only the second members coincide" =
  let left = literal_array [three; six] and right = literal_array [one; six] in
  assert (may_indices_overlap left right);
  assert (may_indices_overlap right left)

let%test_unit
    "MultiIndex, Between: an unknown array can select an element of [3:6]" =
  let range = Index.Between (three, six) in
  assert (may_indices_overlap unknown_array range);
  assert (may_indices_overlap range unknown_array)

let%test_unit "MultiIndex, Between: an unknown array is disjoint from [6:3]" =
  let reversed = Index.Between (six, three) in
  assert (not (may_indices_overlap unknown_array reversed));
  assert (not (may_indices_overlap reversed unknown_array))

let%test_unit "Single, Single: v[i] and v[i + 1] are disjoint when i is fixed" =
  assert (may_indices_overlap (Single i) (Single i_plus_one));
  assert (may_indices_overlap ~immutable:false (Single i) (Single i_plus_one));
  assert (
    not (may_indices_overlap ~immutable:true (Single i) (Single i_plus_one)))

let%test_unit
    "Single, Single: v[i] and v[(i % 2) + 1] have opposite parity when i is \
     fixed" =
  assert (
    may_indices_overlap ~immutable:false (Single i) (Single i_mod_2_plus_one));
  assert (
    not
      (may_indices_overlap ~immutable:true (Single i) (Single i_mod_2_plus_one)))

let%test_unit "All, Between: v[(i + 1):i] is empty in both modes" =
  let reversed = Index.Between (i_plus_one, i)
  and forward = Index.Between (i, i_plus_one) in
  assert (not (may_indices_overlap ~immutable:false All reversed));
  assert (not (may_indices_overlap ~immutable:true All reversed));
  assert (may_indices_overlap ~immutable:false All forward);
  assert (may_indices_overlap ~immutable:true All forward)

let%test_unit
    "Single, Single: immutable indices still allow independent RNG draws" =
  let draw =
    Expr.
      { pattern= FunApp (StanLib ("categorical_rng", FnRng), [vector [0.5; 0.5]])
      ; meta= Typed.Meta.empty } in
  assert (
    may_indices_overlap ~immutable:false (Single draw)
      (Single (binop draw Plus one)));
  assert (
    may_indices_overlap ~immutable:true (Single draw)
      (Single (binop draw Plus one)))

let%test_unit "Single, Between: equal stable even bounds exclude 3" =
  assert (not (may_indices_overlap (Between (even_i, even_i)) (Single three)));
  assert (not (may_indices_overlap (Single three) (Between (even_i, even_i))))

let%test_unit "Single, Between: independent even RNG bounds can enclose 3" =
  let draw =
    Expr.
      { pattern= FunApp (StanLib ("categorical_rng", FnRng), [vector [0.5; 0.5]])
      ; meta= Typed.Meta.empty } in
  let even_draw = binop two Times draw in
  let range = Index.Between (even_draw, even_draw) in
  assert (may_indices_overlap ~immutable:true range (Single three));
  assert (may_indices_overlap ~immutable:true (Single three) range)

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
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "With fixed i, i-1 falls below a range starting at i+1" =
  let start = binop i Plus one in
  let element = binop i Minus one in
  assert (
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "With fixed i, 1+i falls below a range starting at i-(-2)" =
  let start = binop i Minus (int (-2)) in
  let element = binop one Plus i in
  assert (
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "With fixed i, i-2 falls below a range starting at i-1" =
  let start = binop i Minus one in
  let element = binop i Minus two in
  assert (
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "With fixed i, i falls below a range starting at i-(-1)" =
  let start = binop i Minus (int (-1)) in
  let element = i in
  assert (
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "With fixed i, i-1 falls below a range starting at i" =
  let start = i in
  let element = binop i Minus one in
  assert (
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "With fixed i, i falls below a range starting at 1+i" =
  let start = binop one Plus i in
  let element = i in
  assert (
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "With fixed i, (-1)+i falls below a range starting at i" =
  let start = i in
  let element = binop (int (-1)) Plus i in
  assert (
    not (may_indices_overlap ~immutable:true (Upfrom start) (Single element)));
  assert (may_indices_overlap ~immutable:false (Upfrom start) (Single element));
  assert (may_indices_overlap ~immutable:true (Upfrom element) (Single start));
  assert (may_indices_overlap ~immutable:false (Upfrom element) (Single start))

let%test_unit "Single, Upfrom: commuting a literal summand preserves a gap" =
  let check start element =
    let left = Index.Upfrom start and right = Index.Single element in
    expect_result ~immutable:true left right ~expected:false
      (may_indices_overlap ~immutable:true left right) in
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
      (may_indices_overlap ~immutable:true left right) in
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
      (may_indices_overlap ~immutable:true left right) in
  check (binop two Plus draw) (binop draw Plus one);
  check (binop draw Plus one) (binop draw Minus one);
  check (binop draw Minus (int (-2))) (binop one Plus draw);
  check (binop draw Minus one) (binop draw Minus two);
  check (binop draw Minus (int (-1))) draw;
  check draw (binop draw Minus one);
  check (binop one Plus draw) draw;
  check draw (binop (int (-1)) Plus draw)

let%test_unit "Single, Upfrom: remainder excludes the divisor" =
  assert (may_indices_overlap (Upfrom one) (Single i_mod_2));
  assert (not (may_indices_overlap (Upfrom two) (Single i_mod_2)))

let%test_unit "Single, Upfrom: remainder plus one can reach the divisor" =
  assert (may_indices_overlap (Upfrom two) (Single i_mod_2_plus_one));
  assert (not (may_indices_overlap (Upfrom three) (Single i_mod_2_plus_one)))

let%test_unit
    "Single, Upfrom: zero and negative divisors leave the upper bound unknown" =
  let zero_divisor = binop i Modulo (int 0)
  and negative_divisor = binop i Modulo (int (-2)) in
  assert (may_indices_overlap (Upfrom three) (Single zero_divisor));
  assert (may_indices_overlap (Upfrom three) (Single negative_divisor));
  assert (
    may_indices_overlap (Upfrom three) (Single (binop zero_divisor Plus one)));
  assert (
    may_indices_overlap (Upfrom three)
      (Single (binop negative_divisor Plus one)))

let%test_unit "Single, Single: unary plus and minus preserve parity" =
  assert (
    not (may_indices_overlap (Single (unary_op PPlus even_i)) (Single three)));
  assert (
    not (may_indices_overlap (Single (unary_op PMinus even_i)) (Single three)));
  assert (not (may_indices_overlap (Single (unary_op PPlus odd_i)) (Single two)));
  assert (
    not (may_indices_overlap (Single (unary_op PMinus odd_i)) (Single two)))

let%test_unit "Single, Single: adding like parities gives an even sum" =
  let even_plus_even = Index.Single (binop even_i Plus even_j) in
  assert (may_indices_overlap even_plus_even (Single two));
  assert (not (may_indices_overlap even_plus_even (Single three)));
  let odd_plus_odd = Index.Single (binop odd_i Plus odd_j) in
  assert (may_indices_overlap odd_plus_odd (Single two));
  assert (not (may_indices_overlap odd_plus_odd (Single three)))

let%test_unit "Single, Single: adding opposite parities gives an odd sum" =
  let even_plus_odd = Index.Single (binop even_i Plus odd_j) in
  assert (not (may_indices_overlap even_plus_odd (Single two)));
  assert (may_indices_overlap even_plus_odd (Single three));
  let odd_plus_even = Index.Single (binop odd_i Plus even_j) in
  assert (not (may_indices_overlap odd_plus_even (Single two)));
  assert (may_indices_overlap odd_plus_even (Single three))

let%test_unit "Single, Single: an unknown summand can give either parity" =
  let unknown_plus_even = Index.Single (binop i Plus even_j) in
  assert (may_indices_overlap unknown_plus_even (Single two));
  assert (may_indices_overlap unknown_plus_even (Single three));
  let odd_plus_unknown = Index.Single (binop odd_i Plus j) in
  assert (may_indices_overlap odd_plus_unknown (Single two));
  assert (may_indices_overlap odd_plus_unknown (Single three))

let%test_unit
    "Single, Single: subtracting like parities gives an even difference" =
  let even_minus_even = Index.Single (binop even_i Minus even_j) in
  assert (may_indices_overlap even_minus_even (Single two));
  assert (not (may_indices_overlap even_minus_even (Single three)));
  let odd_minus_odd = Index.Single (binop odd_i Minus odd_j) in
  assert (may_indices_overlap odd_minus_odd (Single two));
  assert (not (may_indices_overlap odd_minus_odd (Single three)))

let%test_unit
    "Single, Single: subtracting opposite parities gives an odd difference" =
  let even_minus_odd = Index.Single (binop even_i Minus odd_j) in
  assert (not (may_indices_overlap even_minus_odd (Single two)));
  assert (may_indices_overlap even_minus_odd (Single three));
  let odd_minus_even = Index.Single (binop odd_i Minus even_j) in
  assert (not (may_indices_overlap odd_minus_even (Single two)));
  assert (may_indices_overlap odd_minus_even (Single three))

let%test_unit
    "Single, Single: an unknown operand can give either parity in a difference"
    =
  let unknown_minus_even = Index.Single (binop i Minus even_j) in
  assert (may_indices_overlap unknown_minus_even (Single two));
  assert (may_indices_overlap unknown_minus_even (Single three));
  let odd_minus_unknown = Index.Single (binop odd_i Minus j) in
  assert (may_indices_overlap odd_minus_unknown (Single two));
  assert (may_indices_overlap odd_minus_unknown (Single three))

let%test_unit
    "Single, Single: an even factor on either side makes the product even" =
  let even_times_unknown = Index.Single (binop even_i Times j) in
  assert (may_indices_overlap even_times_unknown (Single two));
  assert (not (may_indices_overlap even_times_unknown (Single three)));
  let unknown_times_even = Index.Single (binop i Times even_j) in
  assert (may_indices_overlap unknown_times_even (Single two));
  assert (not (may_indices_overlap unknown_times_even (Single three)))

let%test_unit "Single, Single: two odd factors give an odd product" =
  let odd_times_odd = Index.Single (binop odd_i Times odd_j) in
  assert (not (may_indices_overlap odd_times_odd (Single two)));
  assert (may_indices_overlap odd_times_odd (Single three))

let%test_unit
    "Single, Single: an odd factor times an unknown factor can have either \
     parity" =
  let odd_times_unknown = Index.Single (binop odd_i Times j) in
  assert (may_indices_overlap odd_times_unknown (Single two));
  assert (may_indices_overlap odd_times_unknown (Single three));
  let unknown_times_odd = Index.Single (binop i Times odd_j) in
  assert (may_indices_overlap unknown_times_odd (Single two));
  assert (may_indices_overlap unknown_times_odd (Single three))

let%test_unit "Single, Single: even offsets preserve the parity of i % 2" =
  let check shifted =
    let left = Index.Single shifted in
    expect_result ~immutable:true left (Single i) ~expected:true
      (may_indices_overlap ~immutable:true left (Single i));
    expect_result ~immutable:true left (Single i_plus_one) ~expected:false
      (may_indices_overlap ~immutable:true left (Single i_plus_one)) in
  check (binop i_mod_2 Plus two);
  check (binop two Plus i_mod_2);
  check (binop i_mod_2 Minus two)

let%test_unit "Single, Single: odd offsets flip the parity of i % 2" =
  let check shifted =
    let right = Index.Single shifted in
    expect_result ~immutable:false (Single i) right ~expected:true
      (may_indices_overlap ~immutable:false (Single i) right);
    expect_result ~immutable:true (Single i) right ~expected:false
      (may_indices_overlap ~immutable:true (Single i) right);
    expect_result ~immutable:true (Single j) right ~expected:true
      (may_indices_overlap ~immutable:true (Single j) right) in
  check (binop i_mod_2 Plus one);
  check (binop one Plus i_mod_2);
  check (binop i_mod_2 Minus one)

let%test_unit
    "Upfrom, Between, MultiIndex: an empty integer array selects nothing" =
  assert (not (may_indices_overlap empty_array (Upfrom one)));
  assert (not (may_indices_overlap empty_array (Between (one, seven))));
  assert (not (may_indices_overlap empty_array unknown_array));
  assert (not (may_indices_overlap unknown_array empty_array))

let%test_unit "Between: v[7:((i % 2) + 1)] is empty" =
  let reversed = Index.Between (seven, i_mod_2_plus_one) in
  assert (not (may_indices_overlap All reversed));
  assert (not (may_indices_overlap reversed unknown_array))

let%test_unit "Between: v[(2i + 1):2i] is empty even when i may change" =
  let reversed = Index.Between (odd_i, even_i) in
  assert (not (may_indices_overlap ~immutable:false (Upfrom one) reversed));
  assert (not (may_indices_overlap ~immutable:false reversed (Single j)))

let%test_unit "All, Between: v[1:i] and v[i:i] can be nonempty" =
  assert (may_indices_overlap All (Between (one, i)));
  assert (may_indices_overlap All (Between (i, i)))

let%test_unit
    "All: a selection in the first position overlaps the whole dimension" =
  assert (may_indices_overlap (Single i) All);
  assert (may_indices_overlap (Upfrom three) All);
  assert (may_indices_overlap (Between (one, i)) All)

let%test_unit "MultiIndex: an unknown array can select any element" =
  assert (may_indices_overlap unknown_array All);
  assert (may_indices_overlap unknown_array (Single three));
  assert (may_indices_overlap unknown_array (Upfrom i));
  assert (may_indices_overlap unknown_array (literal_array [one]))

let%test_unit "Upfrom, Upfrom: symbolic starts can always meet" =
  assert (may_indices_overlap ~immutable:true (Upfrom i) (Upfrom i_plus_one));
  assert (may_indices_overlap (Upfrom i_mod_2) (Upfrom k))

let%test_unit
    "Single, Single: a remainder can equal a literal below the divisor" =
  assert (may_indices_overlap (Single i_mod_2) (Single one));
  assert (not (may_indices_overlap (Single i_mod_2) (Single two)));
  assert (may_indices_overlap (Single i_mod_2_plus_one) (Single two));
  assert (not (may_indices_overlap (Single i_mod_2_plus_one) (Single three)))

let%test_unit "Single, Single: values of the same parity can coincide" =
  assert (may_indices_overlap (Single one) (Single odd_i));
  assert (may_indices_overlap (Single two) (Single even_j));
  assert (not (may_indices_overlap (Single one) (Single even_i)));
  assert (not (may_indices_overlap (Single odd_j) (Single six)))

let%test_unit
    "Single, Single: v[i - 1] and v[i + 1] are disjoint when i is fixed" =
  assert (
    may_indices_overlap ~immutable:false (Single i_minus_one)
      (Single i_plus_one));
  assert (
    not
      (may_indices_overlap ~immutable:true (Single i_minus_one)
         (Single i_plus_one)))

let%test_unit
    "Single, Single: v[i % 2] and v[(i % 2) + 1] are disjoint when i is fixed" =
  assert (
    may_indices_overlap ~immutable:false (Single i_mod_2)
      (Single i_mod_2_plus_one));
  assert (
    not
      (may_indices_overlap ~immutable:true (Single i_mod_2)
         (Single i_mod_2_plus_one)))

let%test_unit "Single, Between: v[k:k] selects the same element as v[k]" =
  let singleton = Index.Between (k, k) in
  assert (may_indices_overlap ~immutable:true singleton (Single k));
  assert (not (may_indices_overlap (Between (seven, seven)) (Single two)))

let%test_unit "Single, MultiIndex: one possibly equal member is enough" =
  assert (may_indices_overlap (Single i) (literal_array [seven; i]));
  assert (may_indices_overlap (Single one) (literal_array [two; odd_i]));
  assert (
    not
      (may_indices_overlap (Single three)
         (literal_array [i_mod_2; i_mod_2_plus_one])));
  assert (
    not (may_indices_overlap (Single odd_i) (literal_array [even_i; even_j])))

let%test_unit "Single, MultiIndex: v[i] misses v[{i + 1}] when i is fixed" =
  let array = literal_array [i_plus_one] in
  assert (may_indices_overlap ~immutable:false (Single i) array);
  assert (not (may_indices_overlap ~immutable:true (Single i) array));
  assert (not (may_indices_overlap ~immutable:true array (Single i)))

let%test_unit
    "MultiIndex, MultiIndex: arrays of odd and even members cannot meet" =
  let left = literal_array [odd_i] and right = literal_array [even_j; two] in
  assert (not (may_indices_overlap left right));
  assert (not (may_indices_overlap right left))

let%test_unit
    "MultiIndex, MultiIndex: {i, i % 2} misses {i + 1} when i is fixed" =
  let left = literal_array [i; i_mod_2] and right = literal_array [i_plus_one] in
  assert (may_indices_overlap ~immutable:false left right);
  assert (not (may_indices_overlap ~immutable:true left right))

let%test_unit "Single, Upfrom: v[2i] falls below v[(2i + 1):] when i is fixed" =
  assert (may_indices_overlap ~immutable:false (Single even_i) (Upfrom odd_i));
  assert (
    not (may_indices_overlap ~immutable:true (Single even_i) (Upfrom odd_i)))

let%test_unit
    "Single, Upfrom: v[6:6] and v[7:7] are compared like v[6] and v[7]" =
  assert (not (may_indices_overlap (Between (six, six)) (Upfrom seven)));
  assert (may_indices_overlap (Between (seven, seven)) (Upfrom seven))

let%test_unit "Single, Upfrom: an unknown element can reach any start" =
  assert (may_indices_overlap (Single j) (Upfrom seven));
  assert (may_indices_overlap (Single k) (Upfrom i));
  assert (may_indices_overlap ~immutable:true (Single i_plus_one) (Upfrom i))

let%test_unit "Upfrom, MultiIndex: every member below the start misses" =
  let array = literal_array [i; i_minus_one] in
  assert (
    not (may_indices_overlap (Upfrom three) (literal_array [one; i_mod_2])));
  assert (may_indices_overlap ~immutable:false (Upfrom i_plus_one) array);
  assert (not (may_indices_overlap ~immutable:true (Upfrom i_plus_one) array))

let%test_unit
    "Upfrom, MultiIndex: v[i:] meets v[{i - 1, i + 1}] when i is fixed" =
  let array = literal_array [i_minus_one; i_plus_one] in
  assert (may_indices_overlap ~immutable:true (Upfrom i) array);
  assert (may_indices_overlap ~immutable:true array (Upfrom i))

let%test_unit "Upfrom, Between: v[7:] misses v[(i % 2):((i % 2) + 1)]" =
  assert (
    not
      (may_indices_overlap (Upfrom seven) (Between (i_mod_2, i_mod_2_plus_one))))

let%test_unit "Upfrom, Between: v[(i + 1):] misses v[1:i] only when i is fixed"
    =
  let range = Index.Between (one, i) in
  assert (may_indices_overlap ~immutable:false (Upfrom i_plus_one) range);
  assert (not (may_indices_overlap ~immutable:true (Upfrom i_plus_one) range));
  assert (not (may_indices_overlap ~immutable:true range (Upfrom i_plus_one)));
  assert (may_indices_overlap ~immutable:true (Upfrom i) range)

let%test_unit
    "Single, Between: a symbolic element can lie between symbolic bounds" =
  assert (
    may_indices_overlap ~immutable:true (Single i) (Between (one, i_plus_one)));
  assert (may_indices_overlap (Single k) (Between (i, j)));
  assert (may_indices_overlap (Single i_mod_2_plus_one) (Between (two, seven)))

let%test_unit "Single, Between: v[i % 2] lies below v[2:3]" =
  assert (not (may_indices_overlap (Single i_mod_2) (Between (two, three))))

let%test_unit
    "Single, Between: v[i - 1] lies below v[i:(i + 1)] when i is fixed" =
  let range = Index.Between (i, i_plus_one) in
  assert (may_indices_overlap ~immutable:false (Single i_minus_one) range);
  assert (not (may_indices_overlap ~immutable:true (Single i_minus_one) range))

let%test_unit "Between, MultiIndex: v[i:(i + 1)] and v[{i - 1, i}] share only i"
    =
  let range = Index.Between (i, i_plus_one) in
  assert (
    may_indices_overlap ~immutable:true range (literal_array [i_minus_one; i]));
  assert (
    not
      (may_indices_overlap ~immutable:true range (literal_array [i_minus_one])))

let%test_unit "Between, Between: a remainder upper bound leaves a gap below 2" =
  let left = Index.Between (j, i_mod_2) and right = Index.Between (two, k) in
  assert (not (may_indices_overlap left right));
  assert (not (may_indices_overlap right left))

let%test_unit
    "Between, Between: v[1:i] and v[(i + 1):7] meet only when i may change" =
  let left = Index.Between (one, i)
  and right = Index.Between (i_plus_one, seven) in
  assert (may_indices_overlap ~immutable:false left right);
  assert (not (may_indices_overlap ~immutable:true left right))

let%test_unit "Between, Between: v[1:i] and v[i:7] share i" =
  let left = Index.Between (one, i) and right = Index.Between (i, seven) in
  assert (may_indices_overlap ~immutable:true left right);
  assert (may_indices_overlap ~immutable:true right left)
