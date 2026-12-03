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
let i_div_2 = binop i Divide (int 2)
let i_plus_one_div_2 = binop i_plus_one Divide (int 2)
let i_mod_2 = binop i Modulo (int 2)
let i_mod_2_plus_one = binop i_mod_2 Plus (int 1)
let even_i = binop i Times (int 2)
let odd_i = binop even_i Plus (int 1)
let j = variable "j"
let even_j = binop (int 2) Times j
let odd_j = binop even_j Plus (int 1)
let i_plus_j = binop i Plus j
let i_minus_j = binop i Minus j
let i_times_j = binop i Times j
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

(* The exhaustive cases below vary the operands of each branch. *)

let scalars =
  [ one; two; three; six; seven; i; i_plus_one; i_minus_one; i_div_2
  ; i_plus_one_div_2; i_mod_2; i_mod_2_plus_one; even_i; odd_i; j; even_j; odd_j
  ; i_plus_j; i_minus_j; i_times_j; k ]

let pairs xs ys = List.concat_map (fun x -> List.map (fun y -> (x, y)) ys) xs

let arrays_from members =
  List.map (fun x -> literal_array [x]) members
  @ List.map (fun (x, y) -> literal_array [x; y]) (pairs members members)

let arrays_containing member =
  literal_array [member]
  :: (List.map (fun x -> literal_array [member; x]) scalars
     @ List.map (fun x -> literal_array [x; member]) scalars)

(* Each of these stable scalar expressions selects the same element with x or
   x:x. *)
let singles_and_singleton_slices xs =
  List.concat_map (fun x -> [Index.Single x; Index.Between (x, x)]) xs

let ranges starts ends =
  List.map (fun (lo, hi) -> Index.Between (lo, hi)) (pairs starts ends)

let open_ranges = List.map (fun x -> Index.Upfrom x) scalars

let all_indices =
  [Index.All; unknown_array; empty_array]
  @ List.map (fun x -> Index.Single x) scalars
  @ open_ranges @ ranges scalars scalars @ arrays_from scalars

let both_modes run =
  run false;
  run true

let both_orders lefts rights check =
  List.iter
    (fun left ->
      List.iter
        (fun right ->
          check left right;
          check right left)
        rights)
    lefts

let%test_unit "MultiIndex: the empty integer array is disjoint from every index"
    =
  both_modes (fun immutable ->
      both_orders [empty_array] all_indices (fun left right ->
          expect_result ~immutable left right ~expected:false
            (may_indices_overlap ~immutable left right)))

(* For each start, list the ends strictly below it and the ends that can reach
   it. Inside one slice the bounds always see fixed variables. Across two
   accesses the caller chooses the mode. *)
type range_start =
  { start: Expr.Typed.t
  ; ends_below: Expr.Typed.t list
  ; ends_in_reach: Expr.Typed.t list }

let range_starts ~immutable =
  let start value ~below ~in_reach =
    {start= value; ends_below= below; ends_in_reach= in_reach} in
  let unrestricted x = start x ~below:[] ~in_reach:scalars in
  let unbounded_ends =
    [ i; i_plus_one; i_minus_one; i_div_2; i_plus_one_div_2; even_i; odd_i; j
    ; even_j; odd_j; i_plus_j; i_minus_j; i_times_j; k ] in
  List.map unrestricted
    [ one; i_minus_one; i_div_2; i_plus_one_div_2; i_mod_2; even_i; j; even_j
    ; i_plus_j; i_minus_j; i_times_j; k ]
  @ [ start two ~below:[one; i_mod_2]
        ~in_reach:([two; three; six; seven; i_mod_2_plus_one] @ unbounded_ends)
    ; start three
        ~below:[one; two; i_mod_2; i_mod_2_plus_one]
        ~in_reach:([three; six; seven] @ unbounded_ends)
    ; start six
        ~below:[one; two; three; i_mod_2; i_mod_2_plus_one]
        ~in_reach:([six; seven] @ unbounded_ends)
    ; start seven
        ~below:[one; two; three; six; i_mod_2; i_mod_2_plus_one]
        ~in_reach:(seven :: unbounded_ends) ]
  @
  if immutable then
    [ start i ~below:[i_minus_one]
        ~in_reach:
          [ one; two; three; six; seven; i; i_plus_one; i_div_2; i_plus_one_div_2
          ; i_mod_2; i_mod_2_plus_one; even_i; odd_i; j; even_j; odd_j; i_plus_j
          ; i_minus_j; i_times_j; k ]
    ; start i_plus_one ~below:[i; i_minus_one]
        ~in_reach:
          [ one; two; three; six; seven; i_plus_one; i_div_2; i_plus_one_div_2
          ; i_mod_2; i_mod_2_plus_one; even_i; odd_i; j; even_j; odd_j; i_plus_j
          ; i_minus_j; i_times_j; k ]
    ; start i_mod_2_plus_one ~below:[i_mod_2]
        ~in_reach:
          [ one; two; three; six; seven; i; i_plus_one; i_minus_one; i_div_2
          ; i_plus_one_div_2; i_mod_2_plus_one; even_i; odd_i; j; even_j; odd_j
          ; i_plus_j; i_minus_j; i_times_j; k ]
    ; start odd_i ~below:[even_i]
        ~in_reach:
          [ one; two; three; six; seven; i; i_plus_one; i_minus_one; i_div_2
          ; i_plus_one_div_2; i_mod_2; i_mod_2_plus_one; odd_i; j; even_j; odd_j
          ; i_plus_j; i_minus_j; i_times_j; k ]
    ; start odd_j ~below:[even_j]
        ~in_reach:
          [ one; two; three; six; seven; i; i_plus_one; i_minus_one; i_div_2
          ; i_plus_one_div_2; i_mod_2; i_mod_2_plus_one; even_i; odd_i; j; odd_j
          ; i_plus_j; i_minus_j; i_times_j; k ] ]
  else List.map unrestricted [i; i_plus_one; i_mod_2_plus_one; odd_i; odd_j]

(* Upper endpoints of potentially nonempty slices with two distinct bounds. *)
let proper_ends =
  List.map
    (fun {start; ends_in_reach; _} ->
      (start, List.filter (fun hi -> hi <> start) ends_in_reach))
    (range_starts ~immutable:true)

let proper_ranges =
  List.concat_map (fun (lo, ends) -> ranges [lo] ends) proper_ends

let%test_unit "Between: reversed bounds select nothing against any index" =
  List.iter
    (fun {start; ends_below; _} ->
      both_modes (fun immutable ->
          both_orders (ranges [start] ends_below) all_indices (fun left right ->
              expect_result ~immutable left right ~expected:false
                (may_indices_overlap ~immutable left right))))
    (range_starts ~immutable:true)

let possibly_nonempty =
  [Index.All; unknown_array]
  @ singles_and_singleton_slices scalars
  @ open_ranges @ proper_ranges @ arrays_from scalars

let%test_unit
    "All: the whole dimension may overlap every potentially nonempty selection"
    =
  both_modes (fun immutable ->
      both_orders [Index.All] possibly_nonempty (fun left right ->
          expect_result ~immutable left right ~expected:true
            (may_indices_overlap ~immutable left right)))

let%test_unit
    "MultiIndex: an unknown array may overlap any potentially nonempty \
     selection" =
  both_modes (fun immutable ->
      both_orders [unknown_array] possibly_nonempty (fun left right ->
          expect_result ~immutable left right ~expected:true
            (may_indices_overlap ~immutable left right)))

let%test_unit "Upfrom, Upfrom: open-ended ranges can always meet" =
  both_modes (fun immutable ->
      List.iter
        (fun (left, right) ->
          expect_result ~immutable left right ~expected:true
            (may_indices_overlap ~immutable left right))
        (pairs open_ranges open_ranges))

(* Each pair is an example of two scalar values that can coincide. A possible
   match suffices even when the other elements of an index array differ. *)
let possible_matches ~immutable =
  let unrestricted =
    [i_div_2; i_plus_one_div_2; j; i_plus_j; i_minus_j; i_times_j; k] in
  List.map (fun x -> (x, x)) scalars
  @ pairs unrestricted scalars
  @ pairs [one; three; seven; odd_i; odd_j] [odd_i; odd_j]
  @ pairs [two; six; even_i; even_j] [even_i; even_j]
  @ pairs [i_mod_2] [one; even_i; odd_i; even_j; odd_j]
  @ pairs [i_mod_2_plus_one] [one; two; even_i; odd_i; even_j; odd_j]
  @
  if immutable then
    pairs
      [i; i_plus_one; i_minus_one]
      [one; two; three; six; seven; even_i; odd_i; even_j; odd_j]
    @ [ (i, i_mod_2); (i_plus_one, i_mod_2_plus_one)
      ; (i_minus_one, i_mod_2_plus_one) ]
  else pairs [i; i_plus_one; i_minus_one] scalars @ [(i_mod_2, i_mod_2_plus_one)]

(* Every member on the left differs from every member on the right. The mixed
   groups cover arrays whose two members miss for different reasons, e.g. {1,
   2*i} and {3, 7}: 1 differs from either literal and 2*i is even. *)
let disjoint_member_groups ~immutable =
  [ ([one; three; seven; odd_i; odd_j], [two; six; even_i; even_j])
  ; ([one; two; i_mod_2; i_mod_2_plus_one], [three; six; seven])
  ; ([one; two; six; i_mod_2; i_mod_2_plus_one; even_i; even_j], [three; seven])
  ; ([one; three; six; i_mod_2], [two; seven])
  ; ([one; seven; i_mod_2], [two; three; six])
  ; ([one; two; three; seven; i_mod_2; i_mod_2_plus_one; odd_i; odd_j], [six])
  ; ([one; three], [two; six; seven; even_i; even_j])
  ; ([one; seven], [two; three; six; even_i; even_j])
  ; ([one; three; seven; i_mod_2; odd_i; odd_j], [two; six])
  ; ([one; two; three; i_mod_2; i_mod_2_plus_one], [six; seven])
  ; ([one; two; seven; i_mod_2; i_mod_2_plus_one], [three; six])
  ; ([one; three; six; seven; i_mod_2; odd_i; odd_j], [two])
  ; ([one; six; seven; i_mod_2], [two; three]) ]
  @
  if immutable then
    [ ( [two; three; six; seven; i_plus_one; i_minus_one; i_mod_2_plus_one]
      , [i_mod_2] ); ([i; i_mod_2], [i_plus_one; i_minus_one; i_mod_2_plus_one])
    ; ([two; three; i_mod_2_plus_one], [six; seven; i_mod_2])
    ; ([two; six; seven; i_mod_2_plus_one], [three; i_mod_2])
    ; ([three; six; seven; i; i_mod_2], [i_mod_2_plus_one])
    ; ([i; i_plus_one; i_mod_2], [i_minus_one])
    ; ([i; i_minus_one; i_mod_2], [i_plus_one])
    ; ([two; three; six; i_mod_2_plus_one], [seven; i_mod_2])
    ; ([two; three; seven; i_mod_2_plus_one], [six; i_mod_2]) ]
  else []

let%test_unit "Single: a scalar or singleton slice can select the same value" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (x, y) ->
          both_orders
            (singles_and_singleton_slices [x])
            (singles_and_singleton_slices [y])
            check)
        (possible_matches ~immutable))

let%test_unit
    "Single: distinct values select different elements, including singleton \
     slices" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (xs, ys) ->
          both_orders
            (singles_and_singleton_slices xs)
            (singles_and_singleton_slices ys)
            check)
        (disjoint_member_groups ~immutable))

let%test_unit
    "Single, MultiIndex: one matching member suffices in either array position"
    =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (x, y) ->
          both_orders
            (singles_and_singleton_slices [x])
            (arrays_containing y) check;
          both_orders
            (singles_and_singleton_slices [y])
            (arrays_containing x) check)
        (possible_matches ~immutable))

let%test_unit
    "Single, MultiIndex: an array drawn from distinct values misses the element"
    =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (xs, ys) ->
          both_orders (singles_and_singleton_slices xs) (arrays_from ys) check;
          both_orders (singles_and_singleton_slices ys) (arrays_from xs) check)
        (disjoint_member_groups ~immutable))

let%test_unit
    "MultiIndex, MultiIndex: one possible match anywhere in the two arrays \
     suffices" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (x, y) ->
          both_orders (arrays_containing x) (arrays_containing y) check)
        (possible_matches ~immutable))

let%test_unit
    "MultiIndex, MultiIndex: arrays drawn from disjoint member lists cannot \
     meet" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (xs, ys) -> both_orders (arrays_from xs) (arrays_from ys) check)
        (disjoint_member_groups ~immutable))

let%test_unit "Single, Upfrom: the selected element is below the start" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun {start; ends_below; _} ->
          both_orders
            (singles_and_singleton_slices ends_below)
            [Index.Upfrom start] check)
        (range_starts ~immutable))

let%test_unit "Single, Upfrom: the selected element can reach the start" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun {start; ends_in_reach; _} ->
          both_orders
            (singles_and_singleton_slices ends_in_reach)
            [Index.Upfrom start] check)
        (range_starts ~immutable))

let%test_unit "Upfrom, MultiIndex: every member is below the start" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun {start; ends_below; _} ->
          both_orders [Index.Upfrom start] (arrays_from ends_below) check)
        (range_starts ~immutable))

let%test_unit "Upfrom, MultiIndex: an array member can reach the start" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun {start; ends_in_reach; _} ->
          List.iter
            (fun member ->
              both_orders [Index.Upfrom start] (arrays_containing member) check)
            ends_in_reach)
        (range_starts ~immutable))

let common xs ys = List.filter (fun x -> List.mem x ys) xs

let slices_ending_in ends =
  List.concat_map
    (fun (lo, possible_ends) -> ranges [lo] (common possible_ends ends))
    proper_ends

let%test_unit
    "Upfrom, Between: the bounded slice ends before the open range starts" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun {start; ends_below; _} ->
          both_orders [Index.Upfrom start] (slices_ending_in ends_below) check)
        (range_starts ~immutable))

let%test_unit "Upfrom, Between: the bounded slice reaches the open range" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun {start; ends_in_reach; _} ->
          both_orders [Index.Upfrom start]
            (slices_ending_in ends_in_reach)
            check)
        (range_starts ~immutable))

(* Choose lo and hi around a member. lo:hi itself must be a possible slice even
   when the member belongs to a different access with changing indices. *)
let slices_around ~immutable member =
  let starts = range_starts ~immutable in
  let ends_from_member =
    (List.find (fun r -> r.start = member) starts).ends_in_reach in
  List.concat_map
    (fun {start= lo; ends_in_reach; _} ->
      if List.mem member ends_in_reach then
        ranges [lo] (common (List.assoc lo proper_ends) ends_from_member)
      else [])
    starts

let%test_unit
    "Single, Between: the selected element can lie between the two bounds" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun member ->
          both_orders
            (singles_and_singleton_slices [member])
            (slices_around ~immutable member)
            check)
        scalars)

let%test_unit "Between, MultiIndex: one member inside the slice is sufficient" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun member ->
          both_orders
            (slices_around ~immutable member)
            (arrays_containing member) check)
        scalars)

(* For lo:hi, collect the fixtures strictly below lo or strictly above hi. A
   two-element array can miss on opposite sides of the same slice. *)
let slices_and_outside_members ~immutable =
  let starts = range_starts ~immutable in
  let above hi =
    List.filter_map
      (fun {start; ends_below; _} ->
        if List.mem hi ends_below then Some start else None)
      starts in
  List.concat_map
    (fun {start= lo; ends_below; _} ->
      List.map
        (fun hi -> (Index.Between (lo, hi), ends_below @ above hi))
        (List.assoc lo proper_ends))
    starts

let%test_unit "Single, Between: the selected element is outside the slice" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (range, outside) ->
          both_orders [range] (singles_and_singleton_slices outside) check)
        (slices_and_outside_members ~immutable))

let%test_unit "Between, MultiIndex: every member is outside the slice" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun (range, outside) ->
          both_orders [range] (arrays_from outside) check)
        (slices_and_outside_members ~immutable))

let%test_unit
    "Between, Between: a gap between the inner endpoints is sufficient" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:false
          (may_indices_overlap ~immutable left right) in
      List.iter
        (fun {start= later_start; ends_below= earlier_ends; _} ->
          both_orders
            (ranges scalars earlier_ends)
            (ranges [later_start] scalars)
            check)
        (range_starts ~immutable))

let%test_unit
    "Between, Between: each nonempty slice reaches the start of the other" =
  both_modes (fun immutable ->
      let check left right =
        expect_result ~immutable left right ~expected:true
          (may_indices_overlap ~immutable left right) in
      let starts = range_starts ~immutable in
      List.iter
        (fun (left, right) ->
          let left_ends =
            common (List.assoc left.start proper_ends) right.ends_in_reach
          and right_ends =
            common (List.assoc right.start proper_ends) left.ends_in_reach in
          List.iter
            (fun (a, b) -> check a b)
            (pairs
               (ranges [left.start] left_ends)
               (ranges [right.start] right_ends)))
        (pairs starts starts))
