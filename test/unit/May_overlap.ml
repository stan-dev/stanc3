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

let base_idxs =
  [ one; two; three; six; seven; i; i_plus_one; i_minus_one; i_div_2
  ; i_plus_one_div_2; i_mod_2; i_mod_2_plus_one; even_i; odd_i; j; even_j; odd_j
  ; i_plus_j; i_minus_j; i_times_j; k ]

(* All selects the whole dimension. *)
let all : Expr.Typed.t Index.t = Index.All
let single_lst = List.map (fun e -> Index.Single e) base_idxs
let upfrom_lst = List.map (fun e -> Index.Upfrom e) base_idxs

let between_lst =
  List.concat_map
    (fun lo -> List.map (fun hi -> Index.Between (lo, hi)) base_idxs)
    base_idxs

(* MultiIndex accepts an integer array, including the empty array. *)
let multi_idx =
  Index.MultiIndex
    Expr.{pattern= Var "idx"; meta= {Typed.Meta.empty with type_= UArray UInt}}

let multi_empty =
  Index.MultiIndex
    (internal_funapp FnMakeArray []
       {Expr.Typed.Meta.empty with type_= UArray UInt})

let multi_lst =
  let singletons =
    List.map (fun e -> Index.MultiIndex (array_expr [e])) base_idxs in
  let pairs =
    List.concat_map
      (fun first ->
        List.map
          (fun second -> Index.MultiIndex (array_expr [first; second]))
          base_idxs)
      base_idxs in
  multi_idx :: multi_empty :: (singletons @ pairs)

let all_indices = all :: (single_lst @ upfrom_lst @ between_lst @ multi_lst)

(* Every index on the left should be provably disjoint from every index on the
   right. Read each row in both directions. Unlisted pairs may overlap. *)
let expected_disjoint ~immutable =
  let between lows highs =
    List.concat_map
      (fun lo -> List.map (fun hi -> Index.Between (lo, hi)) highs)
      lows in
  let singles xs = List.map (fun x -> Index.Single x) xs in
  let upper_bounds xs = singles xs @ between base_idxs xs in
  let lower_bounds xs =
    singles xs @ List.map (fun x -> Index.Upfrom x) xs @ between xs base_idxs
  in
  let singletons xs = singles xs @ List.map (fun x -> Index.Between (x, x)) xs in
  let always_disjoint =
    [ (all_indices, [multi_empty])
      (* These cover v[*] and empty rhs i.e. v[(i + 1):i] *)
    ; (all_indices, between [two; three; six; seven] [one; i_mod_2])
    ; (all_indices, between [three; six; seven] [two; i_mod_2_plus_one])
    ; (all_indices, between [six; seven] [three])
    ; (all_indices, between [seven] [six])
    ; (all_indices, between [i; i_plus_one] [i_minus_one])
    ; (all_indices, [Index.Between (i_plus_one, i)])
    ; (all_indices, between [odd_i] [even_i])
    ; (all_indices, between [odd_j] [even_j])
    ; (all_indices, between [i_mod_2_plus_one] [i_mod_2])
      (* Known gaps: v[1] and v[2], v[i % 2] and v[2]*)
    ; (upper_bounds [one; i_mod_2], lower_bounds [two; three; six; seven])
    ; (upper_bounds [two; i_mod_2_plus_one], lower_bounds [three; six; seven])
    ; (upper_bounds [three], lower_bounds [six; seven])
    ; (upper_bounds [six], lower_bounds [seven])
      (* Single elements of opposite parity, including singleton between. *)
    ; ( singletons [two; six; even_i; even_j]
      , singletons [one; three; seven; odd_i; odd_j] ) ] in
  let disjoint_when_fixed =
    [ (upper_bounds [i_minus_one], lower_bounds [i; i_plus_one])
    ; (upper_bounds [i], lower_bounds [i_plus_one])
    ; (upper_bounds [even_i], lower_bounds [odd_i])
    ; (upper_bounds [even_j], lower_bounds [odd_j])
    ; (upper_bounds [i_mod_2], lower_bounds [i_mod_2_plus_one])
      (* The remainder has the same parity as i for a fixed i. *)
    ; (singletons [i; i_mod_2], singletons [i_mod_2_plus_one])
    ; (singletons [i_minus_one; i_plus_one], singletons [i_mod_2])
    ; ([Single i], [Single i_plus_one]); ([Single i], [Single i_minus_one]) ]
  in
  if immutable then always_disjoint @ disjoint_when_fixed else always_disjoint

let listed_disjoint ~immutable =
  let pairs = Hashtbl.create 4096 in
  List.iter
    (fun (left, right) ->
      List.iter
        (fun a ->
          List.iter
            (fun b ->
              Hashtbl.replace pairs (a, b) ();
              Hashtbl.replace pairs (b, a) ())
            right)
        left)
    (expected_disjoint ~immutable);
  Hashtbl.mem pairs

(* v[{a, b}] is disjoint from another selection when both v[a] and v[b] are
   disjoint from it. Keep the empty array and v[idx] as table entries. *)
let members (index : Expr.Typed.t Index.t) : Expr.Typed.t Index.t list =
  match index with
  | MultiIndex
      {pattern= FunApp (CompilerInternal FnMakeArray, (_ :: _ as es)); _} ->
      List.map (fun e -> Index.Single e) es
  | _ -> [index]

let pp_index ppf (index : Expr.Typed.t Index.t) : unit =
  match index with
  | MultiIndex {pattern= FunApp (CompilerInternal FnMakeArray, []); _} ->
      Fmt.string ppf "v[empty_int_array]"
  | MultiIndex {pattern= FunApp (CompilerInternal FnMakeArray, es); _} ->
      Fmt.pf ppf "v[{%a}]" (Fmt.list ~sep:(Fmt.any ", ") Expr.Typed.pp) es
  | _ -> Fmt.pf ppf "v[%a]" (Index.pp Expr.Typed.pp) index

let check_overlap_combos ~immutable ~listed_disjoint idx_lst jdx_lst : bool =
  let same_family = idx_lst = jdx_lst in
  let missed = ref (0, []) and unlisted = ref (0, []) in
  let check idx jdx expected =
    let actual = may_indices_overlap ~immutable idx jdx in
    if actual <> expected then
      let failures = if actual then missed else unlisted in
      let count, examples = !failures in
      let examples =
        if List.length examples < 3 && not (List.mem (jdx, idx) examples) then
          (idx, jdx) :: examples
        else examples in
      failures := (count + 1, examples) in
  List.iter
    (fun idx ->
      List.iter
        (fun jdx ->
          let expected =
            not
              (List.for_all
                 (fun x ->
                   List.for_all (fun y -> listed_disjoint (x, y)) (members jdx))
                 (members idx)) in
          check idx jdx expected;
          if not same_family then check jdx idx expected)
        jdx_lst)
    idx_lst;
  let report ~expected ~actual (count, examples) =
    if count = 0 then []
    else
      Fmt.str "  Expected %s, got %s in %d ordered call%s" expected actual count
        (if count = 1 then "" else "s")
      :: List.rev_map
           (fun (left, right) ->
             Fmt.str "    %a vs %a" pp_index left pp_index right)
           examples in
  let disjoint = "false (disjoint)" and may_overlap = "true (may overlap)" in
  let failures =
    report ~expected:may_overlap ~actual:disjoint !unlisted
    @ report ~expected:disjoint ~actual:may_overlap !missed in
  if failures <> [] then
    Fmt.epr "may_indices_overlap ~immutable:%b@.%s@." immutable
      (String.concat "\n" failures);
  failures = []

let test_overlap_combos =
  let fixed_pairs = listed_disjoint ~immutable:true
  and mutable_pairs = listed_disjoint ~immutable:false in
  fun left right ->
    let fixed_ok =
      check_overlap_combos ~immutable:true ~listed_disjoint:fixed_pairs left
        right in
    let mutable_ok =
      check_overlap_combos ~immutable:false ~listed_disjoint:mutable_pairs left
        right in
    fixed_ok && mutable_ok

let%test "All, All" = test_overlap_combos [all] [all]
let%test "All, Single" = test_overlap_combos [all] single_lst
let%test "All, Upfrom" = test_overlap_combos [all] upfrom_lst
let%test "All, Between" = test_overlap_combos [all] between_lst
let%test "All, MultiIndex" = test_overlap_combos [all] multi_lst
let%test "Single, Single" = test_overlap_combos single_lst single_lst
let%test "Single, Upfrom" = test_overlap_combos single_lst upfrom_lst
let%test "Single, Between" = test_overlap_combos single_lst between_lst
let%test "Single, MultiIndex" = test_overlap_combos single_lst multi_lst
let%test "Upfrom, Upfrom" = test_overlap_combos upfrom_lst upfrom_lst
let%test "Upfrom, Between" = test_overlap_combos upfrom_lst between_lst
let%test "Upfrom, MultiIndex" = test_overlap_combos upfrom_lst multi_lst
let%test "Between, Between" = test_overlap_combos between_lst between_lst
let%test "Between, MultiIndex" = test_overlap_combos between_lst multi_lst
let%test "MultiIndex, MultiIndex" = test_overlap_combos multi_lst multi_lst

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
