open Std
open Middle
open Analysis_and_optimization.Dataflow_types
module Access = Analysis_and_optimization.Dependence

let pp_index_expr ppf (expr : Expr.Typed.t) =
  match Expr.Helpers.array_literal_elements expr with
  | Some elements ->
      Fmt.pf ppf "{%a}" (Fmt.list ~sep:Fmt.comma Expr.Typed.pp) elements
  | None -> Expr.Typed.pp ppf expr

let location_text (location : Access.location) =
  Fmt.str "%s%a" location.variable
    (Access.pp_access_path pp_index_expr)
    location.path

let print_accesses statement (accesses : Access.accesses) =
  let paths locations =
    match
      List.map locations ~f:location_text |> List.sort ~cmp:String.compare
    with
    | [] -> "none"
    | paths -> String.concat ~sep:", " paths in
  Fmt.pr "%s@.  reads: %s@.  writes: %s@." statement (paths accesses.reads)
    (paths accesses.writes)

let print_assignment_accesses source =
  let describe = Test_utils.describe_line source in
  LabelMap.iter (Test_utils.statement_map source)
    ~f:(fun ~key:_ ~data:(stmt, loc) ->
      match stmt with
      | Stmt.Pattern.Assignment _ ->
          print_accesses
            (describe loc.Location_span.begin_loc.line_num)
            (Access.collect_accesses stmt)
      | _ -> ())

let%expect_test
    "Access collection: index expressions contribute their own reads" =
  print_assignment_accesses
    {|
      data {
        array[3] int<lower=1, upper=2> idx;
        vector[4] w;
      }
      model {
        vector[4] v;
        v[idx[1]] = w[idx[2] * idx[3]];
      }
    |};
  [%expect
    {|
    line 7: v[idx[1]] = w[idx[2] * idx[3]];
      reads: idx[1], idx[2], idx[3], w[(idx[2] * idx[3])]
      writes: v[idx[1]]
    |}]

let%expect_test "Access collection: tuple fields precede element indices" =
  print_assignment_accesses
    {|
      data {
        array[1] int<lower=1, upper=4> idx;
        vector[4] v;
      }
      model {
        tuple(vector[4], real) t;
        t.1[idx[1]] = v[2];
      }
    |};
  [%expect
    {|
    line 7: t.1[idx[1]] = v[2];
      reads: idx[1], v[2]
      writes: t.1[idx[1]]
    |}]

let%expect_test "Access collection: tuple fields have separate paths" =
  print_assignment_accesses
    {|
      data {
        tuple(real, real) source;
      }
      model {
        tuple(real, real) t;
        t.1 = source.2;
      }
    |};
  [%expect
    {|
    line 6: t.1 = source.2;
      reads: source.2
      writes: t.1
    |}]

let%expect_test
    "Access collection: tuple element reads keep the field and index" =
  print_assignment_accesses
    {|
      data {
        tuple(vector[4], real) t;
      }
      model {
        real x = t.1[2];
      }
    |};
  [%expect
    {|
    line 5: real x = t.1[2];
      reads: t.1[2]
      writes: x
    |}]

let%expect_test "Access collection: array elements and nested tuple fields" =
  print_assignment_accesses
    {|
      data {
        array[2] tuple(tuple(real, vector[3]), real) source;
      }
      model {
        array[2] tuple(tuple(real, vector[3]), real) t;
        t[2].1.2[3] = source[1].1.2[2];
      }
    |};
  [%expect
    {|
    line 6: t[2].1.2[3] = source[1].1.2[2];
      reads: source[1].1.2[2]
      writes: t[2].1.2[3]
    |}]

let%expect_test "Access collection: slices retain their bounds" =
  print_assignment_accesses
    {|
      data {
        vector[4] w;
      }
      model {
        vector[4] v;
        v[1:2] = w[2:3];
      }
    |};
  [%expect
    {|
    line 6: v[1:2] = w[2:3];
      reads: w[2:3]
      writes: v[1:2]
    |}]

let%expect_test "Access collection: compound assignment reads its destination" =
  print_assignment_accesses
    {|
      model {
        vector[4] v;
        v[1] = 1;
        v[1] += 1;
      }
    |};
  [%expect
    {|
    line 3: v[1] = 1;
      reads: none
      writes: v[1]
    line 4: v[1] += 1;
      reads: v[1]
      writes: v[1]
    |}]

let%expect_test "Access collection: nested slices retain the base selection" =
  print_assignment_accesses
    {|
      data {
        vector[4] w;
      }
      model {
        real z = w[2:3][1];
      }
    |};
  [%expect
    {|
    line 5: real z = w[2:3][1];
      reads: w[2:3]
      writes: z
    |}]

let%expect_test "Indexing a computed vector or slice also reads the outer index"
    =
  print_assignment_accesses
    {|data { vector[4] v; int<lower=1, upper=3> i; }
      model {
        real x = reverse(v)[i];
        real y = v[2:4][i];
      }|};
  [%expect
    {|
    line 3: real x = reverse(v)[i];
      reads: i, v
      writes: x
    line 4: real y = v[2:4][i];
      reads: i, v[2:4]
      writes: y
    |}]

let check_overlap first_path second_path expected =
  let actual = Access.may_overlap first_path second_path in
  if actual <> expected then
    Fmt.failwith "Overlap of v%a and v%a: expected %b, got %b"
      (Access.pp_access_path pp_index_expr)
      first_path
      (Access.pp_access_path pp_index_expr)
      second_path expected actual

let check_write_comparison ?(block = `Model) ~written_vars ~previous_line
    ~next_line ~may_overlap ~previous_overwritten source =
  let statements = Test_utils.statement_map ~block source in
  let describe = Test_utils.describe_line source in
  let write_on_line line =
    let _, (stmt, _) =
      Test_utils.statement_on_line statements
        ~line_of:(fun loc -> loc.Location_span.begin_loc.line_num)
        line in
    match (stmt, (Access.collect_accesses stmt).writes) with
    | Stmt.Pattern.Assignment _, [write] -> write
    | _ ->
        Fmt.failwith "Expected an assignment with one write on %s"
          (describe line) in
  if previous_line >= next_line then
    Fmt.failwith "Expected %s to precede %s" (describe previous_line)
      (describe next_line);
  let previous = write_on_line previous_line
  and next = write_on_line next_line in
  let overlap =
    Access.Location.same_var previous next
    && Access.may_overlap previous.path next.path in
  let overwritten =
    Access.is_overwritten (Set.Poly.of_list written_vars) previous next in
  if (overlap, overwritten) <> (may_overlap, previous_overwritten) then
    Fmt.failwith
      "previous %s\n\
       next %s\n\
       may_overlap: expected %b, got %b\n\
       previous_overwritten: expected %b, got %b"
      (describe previous_line) (describe next_line) may_overlap overlap
      previous_overwritten overwritten

let%test_unit "Overwrite: different literal elements retain the earlier write" =
  check_write_comparison ~written_vars:["v"] ~previous_line:3 ~next_line:4
    ~may_overlap:false ~previous_overwritten:false
    {|
      model {
        vector[4] v;
        v[1] = 1;
        v[2] = 2;
      }
    |}

let%test_unit "Overwrite: the same literal element replaces the earlier write" =
  check_write_comparison ~written_vars:["v"] ~previous_line:3 ~next_line:4
    ~may_overlap:true ~previous_overwritten:true
    {|
      model {
        vector[4] v;
        v[1] = 1;
        v[1] = 2;
      }
    |}

let%test_unit "Overwrite: the same stable index replaces the earlier write" =
  check_write_comparison ~written_vars:["v"] ~previous_line:6 ~next_line:7
    ~may_overlap:true ~previous_overwritten:true
    {|
      data {
        int<lower=1, upper=4> k;
      }
      model {
        vector[4] v;
        v[k] = 1;
        v[k] = 2;
      }
    |}

let%test_unit "Overwrite: changing the scalar index retains the earlier write" =
  check_write_comparison ~written_vars:["v"; "k"] ~previous_line:4 ~next_line:6
    ~may_overlap:true ~previous_overwritten:false
    {|
      model {
        vector[4] v;
        int k = 1;
        v[k] = 1;
        k = 2;
        v[k] = 2;
      }
    |}

let%test_unit "Overwrite: different symbolic indices can alias" =
  check_write_comparison ~written_vars:["v"] ~previous_line:7 ~next_line:8
    ~may_overlap:true ~previous_overwritten:false
    {|
      data {
        int<lower=1, upper=4> k;
        int<lower=1, upper=4> j;
      }
      model {
        vector[4] v;
        v[k] = 1;
        v[j] = 2;
      }
    |}

let%test_unit "Overwrite: algebraic equivalence is not yet used" =
  check_write_comparison ~written_vars:["v"] ~previous_line:6 ~next_line:7
    ~may_overlap:true ~previous_overwritten:false
    {|
      data {
        int<lower=1, upper=2> k;
      }
      model {
        vector[4] v;
        v[k + k] = 1;
        v[2 * k] = 2;
      }
    |}

let%test_unit "Overwrite: stable indirect indices replace the earlier write" =
  check_write_comparison ~written_vars:["v"] ~previous_line:7 ~next_line:8
    ~may_overlap:true ~previous_overwritten:true
    {|
      data {
        int<lower=1, upper=4> k;
        array[4] int<lower=1, upper=4> idx;
      }
      model {
        vector[4] v;
        v[idx[k]] = 1;
        v[idx[k]] = 2;
      }
    |}

let%test_unit "Overwrite: changing k in v[idx[k]] retains the earlier write" =
  check_write_comparison ~written_vars:["v"; "k"] ~previous_line:5 ~next_line:7
    ~may_overlap:true ~previous_overwritten:false
    {|
      data { array[2] int<lower=1, upper=4> idx; }
      model {
        vector[4] v;
        int k = 1;
        v[idx[k]] = 1;
        k = 2;
        v[idx[k]] = 2;
      }
    |}

let%test_unit "Overwrite: nonlinear indices can alias a symbolic element" =
  check_write_comparison ~written_vars:["v"] ~previous_line:7 ~next_line:8
    ~may_overlap:true ~previous_overwritten:false
    {|
      data {
        int<lower=1, upper=2> k;
        int<lower=1, upper=4> j;
      }
      model {
        vector[4] v;
        v[k * k] = 1;
        v[j] = 2;
      }
    |}

let%test_unit "Overwrite: changing the index array retains the earlier write" =
  check_write_comparison ~written_vars:["v"; "idx"] ~previous_line:4
    ~next_line:6 ~may_overlap:true ~previous_overwritten:false
    {|
      model {
        vector[4] v;
        array[1] int idx = {1};
        v[idx[1]] = 1;
        idx[1] = 2;
        v[idx[1]] = 2;
      }
    |}

let%test_unit "Overwrite: different tuple fields remain distinct" =
  check_write_comparison ~written_vars:["t"] ~previous_line:3 ~next_line:4
    ~may_overlap:false ~previous_overwritten:false
    {|
      model {
        tuple(real, real) t;
        t.1 = 1;
        t.2 = 2;
      }
    |}

let%test_unit "Overwrite: an element write does not replace the whole vector" =
  check_write_comparison ~written_vars:["v"] ~previous_line:3 ~next_line:4
    ~may_overlap:true ~previous_overwritten:false
    {|
      model {
        vector[4] v;
        v = rep_vector(1, 4);
        v[1] = 2;
      }
    |}

let%test_unit "Overwrite: a whole-vector write replaces an element" =
  check_write_comparison ~written_vars:["v"] ~previous_line:3 ~next_line:4
    ~may_overlap:true ~previous_overwritten:true
    {|
      model {
        vector[4] v;
        v[1] = 1;
        v = rep_vector(2, 4);
      }
    |}

let%test_unit "Overwrite: different variables remain distinct" =
  check_write_comparison ~written_vars:["v"; "w"] ~previous_line:4 ~next_line:5
    ~may_overlap:false ~previous_overwritten:false
    {|
      model {
        vector[4] v;
        vector[4] w;
        v[1] = 1;
        w = rep_vector(2, 4);
      }
    |}

let%test_unit "Overwrite: whole writes to different variables remain distinct" =
  check_write_comparison ~written_vars:["v"; "w"] ~previous_line:4 ~next_line:5
    ~may_overlap:false ~previous_overwritten:false
    {|
      model {
        vector[4] v;
        vector[4] w;
        v = rep_vector(1, 4);
        w = rep_vector(2, 4);
      }
    |}

let%test_unit "Overwrite: disjoint slices retain the earlier write" =
  check_write_comparison ~written_vars:["v"] ~previous_line:3 ~next_line:4
    ~may_overlap:false ~previous_overwritten:false
    {|
      model {
        vector[4] v;
        v[1:2] = rep_vector(1, 2);
        v[3:4] = rep_vector(2, 2);
      }
    |}

let%test_unit "Overwrite: t[1].2 and t[2].2 are disjoint" =
  check_write_comparison ~written_vars:["t"] ~previous_line:3 ~next_line:4
    ~may_overlap:false ~previous_overwritten:false
    {|
      model {
        array[2] tuple(real, real) t;
        t[1].2 = 1;
        t[2].2 = 2;
      }
    |}

let%test_unit "Overwrite: t[1].2 and t[1].1 are disjoint" =
  check_write_comparison ~written_vars:["t"] ~previous_line:3 ~next_line:4
    ~may_overlap:false ~previous_overwritten:false
    {|
      model {
        array[2] tuple(real, real) t;
        t[1].2 = 1;
        t[1].1 = 2;
      }
    |}

let%test_unit "Overwrite: the same tuple field replaces the earlier write" =
  check_write_comparison ~written_vars:["t"] ~previous_line:3 ~next_line:4
    ~may_overlap:true ~previous_overwritten:true
    {|
      model {
        array[2] tuple(real, real) t;
        t[1].2 = 1;
        t[1].2 = 2;
      }
    |}

let%test_unit "Overwrite: an element does not replace its enclosing tuple field"
    =
  check_write_comparison ~written_vars:["t"] ~previous_line:3 ~next_line:4
    ~may_overlap:true ~previous_overwritten:false
    {|
      model {
        tuple(vector[4], real) t;
        t.1 = rep_vector(1, 4);
        t.1[2] = 2;
      }
    |}

let%test_unit "Overwrite: a tuple field replaces its contained element" =
  check_write_comparison ~written_vars:["t"] ~previous_line:3 ~next_line:4
    ~may_overlap:true ~previous_overwritten:true
    {|
      model {
        tuple(vector[4], real) t;
        t.1[2] = 1;
        t.1 = rep_vector(2, 4);
      }
    |}

let%test_unit "Overwrite: repeated RNG calls can select different elements" =
  check_write_comparison ~block:(`Function "f_rng") ~written_vars:["v"]
    ~previous_line:4 ~next_line:5 ~may_overlap:true ~previous_overwritten:false
    {|
      functions {
        void f_rng(vector theta) {
          vector[num_elements(theta)] v;
          v[categorical_rng(theta)] = 1;
          v[categorical_rng(theta)] = 2;
        }
      }
      model {}
    |}

let%expect_test "Loop headers write the induction variable" =
  let source =
    {|
        data {
          int N;
        }
        model {
          for (n in 1:N) {
            print(n);
          }
        }
      |}
  in
  let _, (header, _) =
    Test_utils.statement_on_line
      (Test_utils.statement_map source)
      ~line_of:(fun loc -> loc.Location_span.begin_loc.line_num)
      5 in
  print_accesses
    (Test_utils.describe_line source 5)
    (Access.collect_accesses header);
  [%expect
    {|
    line 5: for (n in 1:N) {
      reads: N
      writes: n
    |}]

let%expect_test "Target-modifying calls retain the target read and write" =
  print_assignment_accesses
    {|
      functions {
        real f_lp(real a) {
          target += a;
          return a;
        }
      }
      parameters {
        real a;
      }
      model {
        real b = f_lp(a);
      }
    |};
  [%expect
    {|
    line 11: real b = f_lp(a);
      reads: a, target
      writes: b, target
    |}]

let check_read_overlap ~expected source =
  let reads =
    Test_utils.statement_map source
    |> LabelMap.bindings
    |> List.concat_map ~f:(fun (_, (pattern, _)) ->
        (Access.collect_accesses pattern).reads)
    |> List.filter ~f:(fun read -> String.equal read.Access.variable "v") in
  match reads with
  | [first; second] ->
      check_overlap first.path second.path expected;
      check_overlap second.path first.path expected
  | _ ->
      Fmt.failwith "Expected two reads of v, got %d in:\n%s" (List.length reads)
        (String.trim source)

open Expr.Helpers

let k = variable "k"
let j = variable "j"

let idx =
  {(variable "idx") with meta= {Expr.Typed.Meta.empty with type_= UArray UInt}}

let check_subscripts first second ~expected =
  let path = List.map ~f:(fun index -> Access.Subscript index) in
  let first = path first and second = path second in
  check_overlap first second expected;
  check_overlap second first expected

let check_indices first second ~expected =
  check_subscripts [first] [second] ~expected

let%test_unit "A whole dimension overlaps itself and every scalar index" =
  check_indices All All ~expected:true;
  check_indices All (Single (int 2)) ~expected:true;
  check_indices All (Single (int 1)) ~expected:true;
  check_indices All (Single (int 10)) ~expected:true;
  check_indices All (Single k) ~expected:true

let%test_unit "A whole dimension overlaps an open-ended range" =
  check_indices All (Upfrom (int 3)) ~expected:true;
  check_indices All (Upfrom (int 1)) ~expected:true;
  check_indices All (Upfrom (int 10)) ~expected:true;
  check_indices All (Upfrom k) ~expected:true

let%test_unit "A whole dimension overlaps a bounded range that can be nonempty"
    =
  check_indices All (Between (int 1, int 2)) ~expected:true;
  check_indices All (Between (int 1, int 10)) ~expected:true;
  check_indices All (Between (int 5, int 5)) ~expected:true;
  check_indices All (Between (k, j)) ~expected:true

let%test_unit "A whole dimension overlaps an index array that can be nonempty" =
  check_indices All (MultiIndex (array_expr [int 1; int 3])) ~expected:true;
  check_indices All (MultiIndex (array_expr [int 1])) ~expected:true;
  check_indices All
    (MultiIndex (array_expr [int 10; int 1; int 10]))
    ~expected:true;
  check_indices All (MultiIndex idx) ~expected:true;
  check_indices All (MultiIndex (array_expr [k; j])) ~expected:true

let%test_unit "Two literal indices overlap exactly when they are equal" =
  check_indices (Single (int 1)) (Single (int 1)) ~expected:true;
  check_indices (Single (int 1)) (Single (int 2)) ~expected:false;
  check_indices (Single (int 10)) (Single (int 10)) ~expected:true;
  check_indices (Single (int 1)) (Single (int 10)) ~expected:false

let%test_unit "Identical scalar index expressions overlap" =
  let twice_k = binop (int 2) Times k in
  let sum = binop k Plus (binop (int 1) Times j) in
  check_indices (Single twice_k) (Single twice_k) ~expected:true;
  check_indices (Single k) (Single k) ~expected:true;
  check_indices (Single sum) (Single sum) ~expected:true

let%test_unit "An unknown scalar index can match a literal or another variable"
    =
  check_indices (Single k) (Single j) ~expected:true;
  check_indices (Single (int 1)) (Single k) ~expected:true

let%test_unit "Even and odd scalar indices are disjoint" =
  let twice_k = binop (int 2) Times k and twice_j = binop (int 2) Times j in
  check_indices (Single twice_k)
    (Single (binop twice_k Plus (int 1)))
    ~expected:false;
  check_indices (Single twice_k)
    (Single (binop twice_j Plus (int 1)))
    ~expected:false;
  check_indices
    (Single (binop k Times (int 2)))
    (Single (binop twice_j Minus (int 1)))
    ~expected:false;
  check_indices
    (Single (unary_op PMinus twice_k))
    (Single (binop twice_j Plus (int 1)))
    ~expected:false

let%test_unit "Matching or unknown parity allows scalar indices to overlap" =
  let twice_k = binop (int 2) Times k and twice_j = binop (int 2) Times j in
  let product = binop k Times j in
  check_indices
    (Single (binop twice_k Plus (int 1)))
    (Single (binop twice_j Plus (int 3)))
    ~expected:true;
  check_indices (Single twice_k) (Single twice_j) ~expected:true;
  check_indices (Single product) (Single (int 2)) ~expected:true;
  check_indices (Single product) (Single (int 3)) ~expected:true;
  check_indices (Single (binop k Plus (int 1))) (Single twice_j) ~expected:true

let%test_unit
    "An open-ended range includes its lower bound and everything above it" =
  check_indices (Single (int 2)) (Upfrom (int 3)) ~expected:false;
  check_indices (Single (int 4)) (Upfrom (int 3)) ~expected:true;
  check_indices (Single (int 3)) (Upfrom (int 3)) ~expected:true;
  check_indices (Single (int 10)) (Upfrom (int 10)) ~expected:true;
  check_indices (Single (int 1)) (Upfrom (int 10)) ~expected:false

let%test_unit
    "A scalar and an open-ended range can overlap when either index is unknown"
    =
  check_indices (Single k) (Upfrom (int 3)) ~expected:true;
  check_indices (Single (int 3)) (Upfrom k) ~expected:true;
  check_indices (Single k) (Upfrom j) ~expected:true

let%test_unit
    "A bounded range includes its endpoints and excludes elements outside it" =
  check_indices (Single (int 2)) (Between (int 1, int 2)) ~expected:true;
  check_indices (Single (int 3)) (Between (int 1, int 2)) ~expected:false;
  check_indices (Single (int 2)) (Between (int 2, int 4)) ~expected:true;
  check_indices (Single (int 4)) (Between (int 2, int 4)) ~expected:true;
  check_indices (Single (int 1)) (Between (int 2, int 4)) ~expected:false;
  check_indices (Single (int 3)) (Between (int 3, int 3)) ~expected:true

let%test_unit "A scalar can fall in a range with an unknown index or bound" =
  check_indices (Single (int 1)) (Between (int 1, k)) ~expected:true;
  check_indices (Single k) (Between (int 2, int 4)) ~expected:true

let%test_unit "A scalar overlaps an index array when it matches any element" =
  check_indices
    (Single (int 2))
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:false;
  check_indices
    (Single (int 3))
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices
    (Single (int 1))
    (MultiIndex (array_expr [int 1]))
    ~expected:true;
  check_indices
    (Single (int 2))
    (MultiIndex (array_expr [int 1]))
    ~expected:false;
  check_indices
    (Single (int 10))
    (MultiIndex (array_expr [int 10; int 1; int 10]))
    ~expected:true;
  check_indices
    (Single (int 10))
    (MultiIndex (array_expr [int 1; int 9]))
    ~expected:false

let%test_unit "An unknown scalar or array element can be a match" =
  check_indices
    (Single (int 2))
    (MultiIndex (array_expr [int 1; k]))
    ~expected:true;
  check_indices (Single k)
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices (Single (int 2)) (MultiIndex idx) ~expected:true

let%test_unit "Two open-ended ranges can always overlap" =
  check_indices (Upfrom (int 2)) (Upfrom (int 3)) ~expected:true;
  check_indices (Upfrom (int 1)) (Upfrom (int 1)) ~expected:true;
  check_indices (Upfrom (int 3)) (Upfrom (int 3)) ~expected:true;
  check_indices (Upfrom (int 1)) (Upfrom (int 10)) ~expected:true;
  check_indices (Upfrom (int 10)) (Upfrom (int 10)) ~expected:true;
  check_indices (Upfrom k) (Upfrom j) ~expected:true

let%test_unit
    "An open-ended range overlaps a bounded range that reaches its lower bound"
    =
  check_indices (Upfrom (int 3)) (Between (int 1, int 2)) ~expected:false;
  check_indices (Upfrom (int 3)) (Between (int 3, int 4)) ~expected:true;
  check_indices (Upfrom (int 3)) (Between (int 1, int 3)) ~expected:true;
  check_indices (Upfrom (int 3)) (Between (int 4, int 5)) ~expected:true;
  check_indices (Upfrom (int 10)) (Between (int 10, int 10)) ~expected:true

let%test_unit
    "Unknown bounds can leave the intersection of two ranges undecided" =
  check_indices (Upfrom k) (Between (int 1, int 2)) ~expected:true;
  check_indices (Upfrom (int 3)) (Between (int 1, j)) ~expected:true;
  check_indices (Between (int 1, k)) (Between (j, int 4)) ~expected:true

let%test_unit
    "An index array overlaps an open-ended range if any element reaches its \
     lower bound" =
  check_indices
    (Upfrom (int 3))
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices
    (Upfrom (int 3))
    (MultiIndex (array_expr [int 1; int 2]))
    ~expected:false;
  check_indices
    (Upfrom (int 3))
    (MultiIndex (array_expr [int 4; int 5]))
    ~expected:true;
  check_indices
    (Upfrom (int 10))
    (MultiIndex (array_expr [int 10; int 1; int 10]))
    ~expected:true;
  check_indices
    (Upfrom (int 10))
    (MultiIndex (array_expr [int 1; int 9]))
    ~expected:false

let%test_unit "An unknown lower bound or array element can allow overlap" =
  check_indices (Upfrom k)
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices (Upfrom (int 3)) (MultiIndex idx) ~expected:true;
  check_indices
    (Upfrom (int 3))
    (MultiIndex (array_expr [int 1; k]))
    ~expected:true

let%test_unit "Two ranges sharing an endpoint overlap" =
  check_indices (Between (int 1, int 2)) (Between (int 2, int 4)) ~expected:true;
  check_indices (Between (int 1, int 3)) (Between (int 3, int 5)) ~expected:true

let%test_unit "Ranges are disjoint when one ends before the other starts" =
  check_indices
    (Between (int 1, int 2))
    (Between (int 3, int 4))
    ~expected:false

let%test_unit "Two ranges overlap when one contains the other" =
  check_indices (Between (int 2, int 4)) (Between (int 2, int 4)) ~expected:true;
  check_indices
    (Between (int 1, int 10))
    (Between (int 2, int 3))
    ~expected:true;
  check_indices
    (Between (int 5, int 5))
    (Between (int 1, int 10))
    ~expected:true;
  check_indices
    (Between (int 10, int 10))
    (Between (int 10, int 10))
    ~expected:true

let%test_unit
    "A known bound can prove disjointness even if the other bound is unknown" =
  check_indices (Single (int 1)) (Between (int 2, k)) ~expected:false;
  check_indices (Single (int 10)) (Between (k, int 9)) ~expected:false;
  check_indices (Upfrom (int 3)) (Between (k, int 2)) ~expected:false;
  check_indices (Between (k, int 2)) (Between (int 3, j)) ~expected:false;
  check_indices (Between (int 5, k)) (Between (j, int 4)) ~expected:false;
  check_indices
    (Between (k, int 2))
    (MultiIndex (array_expr [int 3; int 4]))
    ~expected:false;
  check_indices
    (Between (int 3, j))
    (MultiIndex (array_expr [int 1; int 2]))
    ~expected:false

let%test_unit "A reversed range is empty" =
  check_indices All (Between (int 3, int 2)) ~expected:false;
  check_indices All (Between (int 10, int 1)) ~expected:false;
  check_indices (Single (int 3)) (Between (int 4, int 3)) ~expected:false;
  check_indices (Upfrom (int 3)) (Between (int 4, int 3)) ~expected:false;
  check_indices
    (Between (int 3, int 2))
    (Between (int 1, int 4))
    ~expected:false;
  check_indices
    (Between (int 3, int 2))
    (Between (int 4, int 3))
    ~expected:false;
  check_indices
    (Between (int 3, int 2))
    (MultiIndex (array_expr [int 2; int 3]))
    ~expected:false

let%test_unit
    "A bounded range overlaps an index array if it contains any element" =
  check_indices
    (Between (int 2, int 2))
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:false;
  check_indices
    (Between (int 2, int 3))
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices
    (Between (int 2, int 4))
    (MultiIndex (array_expr [int 2; int 4]))
    ~expected:true;
  check_indices
    (Between (int 2, int 4))
    (MultiIndex (array_expr [int 3]))
    ~expected:true;
  check_indices
    (Between (int 2, int 4))
    (MultiIndex (array_expr [int 1; int 5]))
    ~expected:false;
  check_indices
    (Between (int 2, int 4))
    (MultiIndex (array_expr [int 4; int 2; int 4]))
    ~expected:true

let%test_unit
    "An unknown index array or array element can intersect a bounded range" =
  check_indices (Between (int 1, int 2)) (MultiIndex idx) ~expected:true;
  check_indices
    (Between (int 2, int 4))
    (MultiIndex (array_expr [k]))
    ~expected:true

let%test_unit "Two index arrays overlap when they share an element" =
  check_indices
    (MultiIndex (array_expr [int 1; int 3]))
    (MultiIndex (array_expr [int 2; int 4]))
    ~expected:false;
  check_indices
    (MultiIndex (array_expr [int 1; int 3]))
    (MultiIndex (array_expr [int 3; int 4]))
    ~expected:true;
  check_indices
    (MultiIndex (array_expr [int 1; int 3]))
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices
    (MultiIndex (array_expr [int 1]))
    (MultiIndex (array_expr [int 2]))
    ~expected:false;
  check_indices
    (MultiIndex (array_expr [int 1]))
    (MultiIndex (array_expr [int 1]))
    ~expected:true

let%test_unit "Array order and repeated indices do not change overlap" =
  check_indices
    (MultiIndex (array_expr [int 1; int 1]))
    (MultiIndex (array_expr [int 2; int 2]))
    ~expected:false;
  check_indices
    (MultiIndex (array_expr [int 3; int 1]))
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices
    (MultiIndex (array_expr [int 1; int 1]))
    (MultiIndex (array_expr [int 1; int 1]))
    ~expected:true

let%test_unit "An unknown element can belong to both index arrays" =
  check_indices (MultiIndex idx)
    (MultiIndex (array_expr [int 1; int 3]))
    ~expected:true;
  check_indices (MultiIndex idx) (MultiIndex idx) ~expected:true;
  check_indices
    (MultiIndex (array_expr [k]))
    (MultiIndex (array_expr [j]))
    ~expected:true;
  check_indices
    (MultiIndex (array_expr [int 1; k]))
    (MultiIndex (array_expr [int 2; int 3]))
    ~expected:true

let%test_unit "Different columns remain disjoint after All" =
  check_subscripts [All; Single (int 1)] [All; Single (int 2)] ~expected:false

let%test_unit "Overlapping row ranges share a column" =
  check_subscripts
    [Between (int 1, int 2); Single (int 1)]
    [Between (int 2, int 3); Single (int 1)]
    ~expected:true

let%test_unit "Different columns separate unknown row selections" =
  check_subscripts
    [MultiIndex idx; Single (int 1)]
    [Between (k, int 4); Single (int 2)]
    ~expected:false

let%test_unit "Disjoint column ranges separate matching row arrays" =
  check_subscripts
    [MultiIndex (array_expr [int 1; int 3]); Between (int 1, int 2)]
    [MultiIndex (array_expr [int 1; int 3]); Between (int 3, int 4)]
    ~expected:false

let%test_unit "A whole column overlaps a whole row at their intersection" =
  check_subscripts [All; Single (int 1)] [Single (int 1); All] ~expected:true

let%test_unit "A whole row is disjoint from an element in another row" =
  check_subscripts
    [Single (int 1)]
    [Single (int 2); Single (int 1)]
    ~expected:false

let%test_unit "A whole row overlaps an element in that row" =
  check_subscripts
    [Single (int 1)]
    [Single (int 1); Single (int 2)]
    ~expected:true

let%test_unit "An omitted lower bound starts at one" =
  check_read_overlap ~expected:false
    {|model {
        vector[10] v;
        print(v[3:]);
        print(v[:2]);
      }|}

let%test_unit "Nested slice: position one overlaps original element two" =
  check_read_overlap ~expected:true
    {|
      model {
        vector[4] v;
        print(v[2:4][1]);
        print(v[2]);
      }
    |}

let%test_unit "Nested slice: an element outside the base slice is disjoint" =
  check_read_overlap ~expected:false
    {|
      model {
        vector[4] v;
        print(v[2:4][1]);
        print(v[1]);
      }
    |}

let%test_unit "Nested slice: the retained base slice can overestimate overlap" =
  (* The first element of v[2:4] is v[2]. We record the whole slice as a read,
     so v[3] also shows up as a possible overlap. *)
  check_read_overlap ~expected:true
    {|
      model {
        vector[4] v;
        print(v[2:4][1]);
        print(v[3]);
      }
    |}

let%test_unit "Empty selections never overlap any index form" =
  let empty = Index.MultiIndex (internal_funapp FnMakeArray [] idx.meta) in
  let reversed = Index.Between (int 3, int 2) in
  List.iter
    [ Index.All; Single (int 2); Upfrom (int 2); Between (int 1, int 3)
    ; MultiIndex (array_expr [int 2]); MultiIndex idx; empty; reversed ]
    ~f:(fun index ->
      check_indices empty index ~expected:false;
      check_indices reversed index ~expected:false)
