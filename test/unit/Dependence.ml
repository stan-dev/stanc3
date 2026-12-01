open Std
open Middle
open Analysis_and_optimization.Dataflow_types
module Access = Analysis_and_optimization.Dependence

let pp_index_expr ppf (expr : Expr.Typed.t) =
  match Expr.Helpers.array_literal_elements expr with
  | Some elements ->
      Fmt.pf ppf "{%a}" (Fmt.list ~sep:Fmt.comma Expr.Typed.pp) elements
  | None -> Expr.Typed.pp ppf expr

let pp_access_path ppf path =
  let pp_indices reversed =
    Index.pp_indices pp_index_expr ppf (List.rev reversed) in
  let rec pp_steps indices = function
    | Access.Subscript index :: rest -> pp_steps (index :: indices) rest
    | TupleField field :: rest ->
        pp_indices indices;
        Fmt.pf ppf ".%d" field;
        pp_steps [] rest
    | [] -> pp_indices indices in
  pp_steps [] path

let%expect_test
    "pp_access_path groups consecutive subscripts before a tuple field" =
  let single i = Access.Subscript (Index.Single (Expr.Helpers.int i)) in
  Fmt.pr "t%a@." pp_access_path [single 1; single 2; TupleField 3; single 4];
  [%expect {| t[1, 2].3[4] |}]

let location_text (location : Access.location) =
  Fmt.str "%s%a" location.variable pp_access_path location.path

let get_statements source =
  let mir = Test_utils.mir_of_string source in
  let statement_map = Dataflow_utils.label_statements mir.log_prob in
  let statements = LabelMap.bindings statement_map in
  (statement_map, statements)

let get_read_write label_num statement_map =
  let statement, _ = LabelMap.find label_num statement_map in
  let {Access.reads; writes} = Access.collect_accesses statement in
  let reads = List.map reads ~f:location_text |> List.sort ~cmp:String.compare in
  let writes = List.map writes ~f:location_text in
  (reads, writes)

let%expect_test
    "collect_accesses reads the indices on both sides of an assignment" =
  let source =
    {|data {
  array[3] int<lower=1, upper=2> idx;
  vector[4] w;
}
model {
  vector[4] v;
  v[idx[1]] = w[idx[2] * idx[3]];
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      array[3] int<lower=1, upper=2> idx;
      vector[4] w;
    }
    model {
      vector[4] v; // label: 3
      v[idx[1]] = w[idx[2] * idx[3]]; // label: 4
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["idx[1]"; "idx[2]"; "idx[3]"; "w[(idx[2] * idx[3])]"]);
  assert (writes = ["v[idx[1]]"])

let%expect_test "Access collection: tuple fields precede element indices" =
  let source =
    {|data {
  array[1] int<lower=1, upper=4> idx;
  vector[4] v;
}
model {
  tuple(vector[4], real) t;
  t.1[idx[1]] = v[2];
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      array[1] int<lower=1, upper=4> idx;
      vector[4] v;
    }
    model {
      tuple(vector[4], real) t; // label: 3
      t.1[idx[1]] = v[2]; // label: 4
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["idx[1]"; "v[2]"]);
  assert (writes = ["t.1[idx[1]]"])

let%expect_test "Access collection: tuple fields have separate paths" =
  let source =
    {|data {
  tuple(real, real) source;
}
model {
  tuple(real, real) t;
  t.1 = source.2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      tuple(real, real) source;
    }
    model {
      tuple(real, real) t; // label: 3
      t.1 = source.2; // label: 4
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["source.2"]);
  assert (writes = ["t.1"])

let%expect_test
    "Access collection: tuple element reads keep the field and index" =
  let source =
    {|data {
  tuple(vector[4], real) t;
}
model {
  real x = t.1[2];
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      tuple(vector[4], real) t;
    }
    model {
      real x = t.1[2]; // label: 3, 4
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["t.1[2]"]);
  assert (writes = ["x"])

let%expect_test "Access collection: array elements and nested tuple fields" =
  let source =
    {|data {
  array[2] tuple(tuple(real, vector[3]), real) source;
}
model {
  array[2] tuple(tuple(real, vector[3]), real) t;
  t[2].1.2[3] = source[1].1.2[2];
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      array[2] tuple(tuple(real, vector[3]), real) source;
    }
    model {
      array[2] tuple(tuple(real, vector[3]), real) t; // label: 3
      t[2].1.2[3] = source[1].1.2[2]; // label: 4
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["source[1].1.2[2]"]);
  assert (writes = ["t[2].1.2[3]"])

let%expect_test "Access collection: slices retain their bounds" =
  let source =
    {|data {
  vector[4] w;
}
model {
  vector[4] v;
  v[1:2] = w[2:3];
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[4] w;
    }
    model {
      vector[4] v; // label: 3
      v[1:2] = w[2:3]; // label: 4
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["w[2:3]"]);
  assert (writes = ["v[1:2]"])

let%expect_test "Access collection: compound assignment reads its destination" =
  let source = {|model {
  vector[4] v;
  v[1] = 1;
  v[1] += 1;
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      v[1] = 1; // label: 4
      v[1] += 1; // label: 5
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = []);
  assert (writes = ["v[1]"]);
  let reads, writes = get_read_write 5 statement_map in
  assert (reads = ["v[1]"]);
  assert (writes = ["v[1]"])

let%expect_test "Access collection: nested slices retain the base selection" =
  let source = {|data {
  vector[4] w;
}
model {
  real z = w[2:3][1];
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[4] w;
    }
    model {
      real z = w[2:3][1]; // label: 3, 4
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["w[2:3]"]);
  assert (writes = ["z"])

let%expect_test "Indexing a computed vector or slice also reads the outer index"
    =
  let source =
    {|data {
  vector[4] v;
  int<lower=1, upper=3> i;
}
model {
  real x = reverse(v)[i];
  real y = v[2:4][i];
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[4] v;
      int<lower=1, upper=3> i;
    }
    model {
      real x = reverse(v)[i]; // label: 3, 4
      real y = v[2:4][i]; // label: 5, 6
    }
    |}];
  let reads, writes = get_read_write 4 statement_map in
  assert (reads = ["i"; "v"]);
  assert (writes = ["x"]);
  let reads, writes = get_read_write 6 statement_map in
  assert (reads = ["i"; "v[2:4]"]);
  assert (writes = ["y"])

(** Looks up [previous_label] and [next_label] in [statement_map]. Each must
    write exactly one location. The checks are for the following 1. [same_var]:
    Whether the writes target the same variable ([]) 2. [may_overlap]: Whether
    they could touch a common element 3. [previous_overwritten]: Whether the
    analysis can prove that the later write covers the entire earlier write.
    [written_vars] contains the variables written in the region being analyzed.
*)
let assert_overwritten ?(same_var = true) statement_map written_vars
    previous_label next_label ~may_overlap ~previous_overwritten =
  let first, _ = LabelMap.find previous_label statement_map in
  let second, _ = LabelMap.find next_label statement_map in
  match
    ( (Access.collect_accesses first).writes
    , (Access.collect_accesses second).writes )
  with
  | [previous], [next] ->
      let same_variable = Access.Location.same_var previous next in
      let overlap =
        same_variable && Access.may_overlap previous.path next.path in
      assert (same_variable = same_var);
      assert (overlap = may_overlap);
      assert (
        Access.is_overwritten written_vars previous next = previous_overwritten)
  | _ -> failwith "Expected each assignment to write one location"

let%expect_test "Overwrite: different literal elements retain the earlier write"
    =
  let source = {|model {
  vector[4] v;
  v[1] = 1;
  v[2] = 2;
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      v[1] = 1; // label: 4
      v[2] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:false
    ~previous_overwritten:false

let%expect_test "Overwrite: the same literal element replaces the earlier write"
    =
  let source = {|model {
  vector[4] v;
  v[1] = 1;
  v[1] = 2;
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      v[1] = 1; // label: 4
      v[1] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:true

let%expect_test "Overwrite: the same stable index replaces the earlier write" =
  let source =
    {|data {
  int<lower=1, upper=4> k;
}
model {
  vector[4] v;
  v[k] = 1;
  v[k] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      int<lower=1, upper=4> k;
    }
    model {
      vector[4] v; // label: 3
      v[k] = 1; // label: 4
      v[k] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:true

let%expect_test "Overwrite: changing the scalar index retains the earlier write"
    =
  let source =
    {|model {
  vector[4] v;
  int k = 1;
  v[k] = 1;
  k = 2;
  v[k] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      int k = 1; // label: 4, 5
      v[k] = 1; // label: 6
      k = 2; // label: 7
      v[k] = 2; // label: 8
    }
    |}];
  let written_vars = Set.Poly.of_list ["v"; "k"] in
  assert_overwritten statement_map written_vars 6 8 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: different symbolic indices can alias" =
  let source =
    {|data {
  int<lower=1, upper=4> k;
  int<lower=1, upper=4> j;
}
model {
  vector[4] v;
  v[k] = 1;
  v[j] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      int<lower=1, upper=4> k;
      int<lower=1, upper=4> j;
    }
    model {
      vector[4] v; // label: 3
      v[k] = 1; // label: 4
      v[j] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: algebraic equivalence is not yet used" =
  let source =
    {|data {
  int<lower=1, upper=2> k;
}
model {
  vector[4] v;
  v[k + k] = 1;
  v[2 * k] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      int<lower=1, upper=2> k;
    }
    model {
      vector[4] v; // label: 3
      v[k + k] = 1; // label: 4
      v[2 * k] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: stable indirect indices replace the earlier write" =
  let source =
    {|data {
  int<lower=1, upper=4> k;
  array[4] int<lower=1, upper=4> idx;
}
model {
  vector[4] v;
  v[idx[k]] = 1;
  v[idx[k]] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      int<lower=1, upper=4> k;
      array[4] int<lower=1, upper=4> idx;
    }
    model {
      vector[4] v; // label: 3
      v[idx[k]] = 1; // label: 4
      v[idx[k]] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:true

let%expect_test "Overwrite: changing k in v[idx[k]] retains the earlier write" =
  let source =
    {|data {
  array[2] int<lower=1, upper=4> idx;
}
model {
  vector[4] v;
  int k = 1;
  v[idx[k]] = 1;
  k = 2;
  v[idx[k]] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      array[2] int<lower=1, upper=4> idx;
    }
    model {
      vector[4] v; // label: 3
      int k = 1; // label: 4, 5
      v[idx[k]] = 1; // label: 6
      k = 2; // label: 7
      v[idx[k]] = 2; // label: 8
    }
    |}];
  let written_vars = Set.Poly.of_list ["v"; "k"] in
  assert_overwritten statement_map written_vars 6 8 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: nonlinear indices can alias a symbolic element" =
  let source =
    {|data {
  int<lower=1, upper=2> k;
  int<lower=1, upper=4> j;
}
model {
  vector[4] v;
  v[k * k] = 1;
  v[j] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      int<lower=1, upper=2> k;
      int<lower=1, upper=4> j;
    }
    model {
      vector[4] v; // label: 3
      v[k * k] = 1; // label: 4
      v[j] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: changing the index array retains the earlier write"
    =
  let source =
    {|model {
  vector[4] v;
  array[1] int idx = {1};
  v[idx[1]] = 1;
  idx[1] = 2;
  v[idx[1]] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      array[1] int idx = {1}; // label: 4, 5
      v[idx[1]] = 1; // label: 6
      idx[1] = 2; // label: 7
      v[idx[1]] = 2; // label: 8
    }
    |}];
  let written_vars = Set.Poly.of_list ["v"; "idx"] in
  assert_overwritten statement_map written_vars 6 8 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: different tuple fields remain distinct" =
  let source = {|model {
  tuple(real, real) t;
  t.1 = 1;
  t.2 = 2;
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      tuple(real, real) t; // label: 3
      t.1 = 1; // label: 4
      t.2 = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "t" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:false
    ~previous_overwritten:false

let%expect_test "Overwrite: an element write does not replace the whole vector"
    =
  let source =
    {|model {
  vector[4] v;
  v = rep_vector(1, 4);
  v[1] = 2;
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      v = rep_vector(1, 4); // label: 4
      v[1] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: a whole-vector write replaces an element" =
  let source =
    {|model {
  vector[4] v;
  v[1] = 1;
  v = rep_vector(2, 4);
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      v[1] = 1; // label: 4
      v = rep_vector(2, 4); // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:true

let%expect_test "Overwrite: different variables remain distinct" =
  let source =
    {|model {
  vector[4] v;
  vector[4] w;
  v[1] = 1;
  w = rep_vector(2, 4);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      vector[4] w; // label: 4
      v[1] = 1; // label: 5
      w = rep_vector(2, 4); // label: 6
    }
    |}];
  let written_vars = Set.Poly.of_list ["v"; "w"] in
  assert_overwritten ~same_var:false statement_map written_vars 5 6
    ~may_overlap:false ~previous_overwritten:false

let%expect_test "Overwrite: whole writes to different variables remain distinct"
    =
  let source =
    {|model {
  vector[4] v;
  vector[4] w;
  v = rep_vector(1, 4);
  w = rep_vector(2, 4);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      vector[4] w; // label: 4
      v = rep_vector(1, 4); // label: 5
      w = rep_vector(2, 4); // label: 6
    }
    |}];
  let written_vars = Set.Poly.of_list ["v"; "w"] in
  assert_overwritten ~same_var:false statement_map written_vars 5 6
    ~may_overlap:false ~previous_overwritten:false

let%expect_test "Overwrite: disjoint slices retain the earlier write" =
  let source =
    {|model {
  vector[4] v;
  v[1:2] = rep_vector(1, 2);
  v[3:4] = rep_vector(2, 2);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      v[1:2] = rep_vector(1, 2); // label: 4
      v[3:4] = rep_vector(2, 2); // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:false
    ~previous_overwritten:false

let%expect_test "Overwrite: t[1].2 and t[2].2 are disjoint" =
  let source =
    {|model {
  array[2] tuple(real, real) t;
  t[1].2 = 1;
  t[2].2 = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      array[2] tuple(real, real) t; // label: 3
      t[1].2 = 1; // label: 4
      t[2].2 = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "t" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:false
    ~previous_overwritten:false

let%expect_test "Overwrite: t[1].2 and t[1].1 are disjoint" =
  let source =
    {|model {
  array[2] tuple(real, real) t;
  t[1].2 = 1;
  t[1].1 = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      array[2] tuple(real, real) t; // label: 3
      t[1].2 = 1; // label: 4
      t[1].1 = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "t" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:false
    ~previous_overwritten:false

let%expect_test "Overwrite: the same tuple field replaces the earlier write" =
  let source =
    {|model {
  array[2] tuple(real, real) t;
  t[1].2 = 1;
  t[1].2 = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      array[2] tuple(real, real) t; // label: 3
      t[1].2 = 1; // label: 4
      t[1].2 = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "t" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:true

let%expect_test
    "Overwrite: an element does not replace its enclosing tuple field" =
  let source =
    {|model {
  tuple(vector[4], real) t;
  t.1 = rep_vector(1, 4);
  t.1[2] = 2;
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      tuple(vector[4], real) t; // label: 3
      t.1 = rep_vector(1, 4); // label: 4
      t.1[2] = 2; // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "t" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Overwrite: a tuple field replaces its contained element" =
  let source =
    {|model {
  tuple(vector[4], real) t;
  t.1[2] = 1;
  t.1 = rep_vector(2, 4);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      tuple(vector[4], real) t; // label: 3
      t.1[2] = 1; // label: 4
      t.1 = rep_vector(2, 4); // label: 5
    }
    |}];
  let written_vars = Set.Poly.singleton "t" in
  assert_overwritten statement_map written_vars 4 5 ~may_overlap:true
    ~previous_overwritten:true

let%expect_test "Overwrite: repeated RNG calls can select different elements" =
  let source =
    {|functions {
  void f_rng(vector theta) {
    vector[num_elements(theta)] v;
    v[categorical_rng(theta)] = 1;
    v[categorical_rng(theta)] = 2;
  }
}
model {}|}
  in
  let mir = Test_utils.mir_of_string source in
  let body = Test_utils.function_body_exn mir "f_rng" in
  let statement_map = Dataflow_utils.label_statements [body] in
  let statements = LabelMap.bindings statement_map in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    functions {
      void f_rng(vector theta) {
        vector[num_elements(theta)] v; // label: 3, 4, 5
        v[categorical_rng(theta)] = 1; // label: 6
        v[categorical_rng(theta)] = 2; // label: 7
      }
    }
    model {}
    |}];
  let written_vars = Set.Poly.singleton "v" in
  assert_overwritten statement_map written_vars 6 7 ~may_overlap:true
    ~previous_overwritten:false

let%expect_test "Loop headers write the induction variable" =
  let source =
    {|data {
  int N;
}
model {
  for (n in 1:N) {
    print(n);
  }
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      int N;
    }
    model {
      for (n in 1:N) { // label: 3
        print(n); // label: 5
      }
    }
    |}];
  let reads, writes = get_read_write 3 statement_map in
  assert (reads = ["N"]);
  assert (writes = ["n"])

let%expect_test "An assignment from an _lp call reads its indexed argument" =
  let source =
    {|functions {
  real f_lp(real a) {
    target += a;
    return a;
  }
}
parameters {
  vector[2] a;
}
model {
  real b = f_lp(a[1]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    functions {
      real f_lp(real a) {
        target += a;
        return a;
      }
    }
    parameters {
      vector[2] a; // label: 2
    }
    model {
      real b = f_lp(a[1]); // label: 4, 5
    }
    |}];
  let reads, writes = get_read_write 5 statement_map in
  assert (reads = ["a[1]"]);
  assert (writes = ["b"])

let read_path_of_v statement_map label =
  let statement, _ = LabelMap.find label statement_map in
  match
    List.filter (Access.collect_accesses statement).reads ~f:(fun read ->
        String.equal read.Access.variable "v")
  with
  | [read] -> read.path
  | _ -> Fmt.failwith "Expected one read of v at label %d" label

let%expect_test "A whole dimension overlaps itself and every scalar index" =
  let source =
    {|data {
  vector[10] v;
  int k;
}
model {
  print(v[:]);
  print(v[:]);
  print(v[2]);
  print(v[1]);
  print(v[10]);
  print(v[k]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
    }
    model {
      print(v[:]); // label: 3
      print(v[:]); // label: 4
      print(v[2]); // label: 5
      print(v[1]); // label: 6
      print(v[10]); // label: 7
      print(v[k]); // label: 8
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 3) (path 5));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3));
  assert (Access.may_overlap (path 3) (path 8));
  assert (Access.may_overlap (path 8) (path 3))

let%expect_test "A whole dimension overlaps an open-ended range" =
  let source =
    {|data {
  vector[10] v;
  int k;
}
model {
  print(v[:]);
  print(v[3:]);
  print(v[1:]);
  print(v[10:]);
  print(v[k:]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
    }
    model {
      print(v[:]); // label: 3
      print(v[3:]); // label: 4
      print(v[1:]); // label: 5
      print(v[10:]); // label: 6
      print(v[k:]); // label: 7
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 3) (path 5));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3))

let%expect_test
    "A whole dimension overlaps a bounded range that can be nonempty" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[:]);
  print(v[1:2]);
  print(v[1:10]);
  print(v[5:5]);
  print(v[k:j]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[:]); // label: 3
      print(v[1:2]); // label: 4
      print(v[1:10]); // label: 5
      print(v[5:5]); // label: 6
      print(v[k:j]); // label: 7
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 3) (path 5));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3))

let%expect_test "A whole dimension overlaps an index array that can be nonempty"
    =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
  array[3] int idx;
}
model {
  print(v[:]);
  print(v[{1, 3}]);
  print(v[{1}]);
  print(v[{10, 1, 10}]);
  print(v[idx]);
  print(v[{k, j}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
      array[3] int idx;
    }
    model {
      print(v[:]); // label: 3
      print(v[{1, 3}]); // label: 4
      print(v[{1}]); // label: 5
      print(v[{10, 1, 10}]); // label: 6
      print(v[idx]); // label: 7
      print(v[{k, j}]); // label: 8
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 3) (path 5));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3));
  assert (Access.may_overlap (path 3) (path 8));
  assert (Access.may_overlap (path 8) (path 3))

let%expect_test "Two literal indices overlap exactly when they are equal" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[1]);
  print(v[1]);
  print(v[2]);
  print(v[10]);
  print(v[10]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[1]); // label: 3
      print(v[1]); // label: 4
      print(v[2]); // label: 5
      print(v[10]); // label: 6
      print(v[10]); // label: 7
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (not (Access.may_overlap (path 3) (path 5)));
  assert (not (Access.may_overlap (path 5) (path 3)));
  assert (Access.may_overlap (path 6) (path 7));
  assert (Access.may_overlap (path 7) (path 6));
  assert (not (Access.may_overlap (path 5) (path 6)));
  assert (not (Access.may_overlap (path 3) (path 6)));
  assert (not (Access.may_overlap (path 6) (path 3)))

let%expect_test "Identical scalar index expressions overlap" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[2 * k]);
  print(v[2 * k]);
  print(v[k]);
  print(v[k]);
  print(v[k + 1 * j]);
  print(v[k + 1 * j]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[2 * k]); // label: 3
      print(v[2 * k]); // label: 4
      print(v[k]); // label: 5
      print(v[k]); // label: 6
      print(v[k + 1 * j]); // label: 7
      print(v[k + 1 * j]); // label: 8
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 7) (path 8));
  assert (Access.may_overlap (path 8) (path 7))

let%expect_test
    "An unknown scalar index can match a literal or another variable" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[k]);
  print(v[j]);
  print(v[1]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[k]); // label: 3
      print(v[j]); // label: 4
      print(v[1]); // label: 5
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 3) (path 5))

let%expect_test "Even and odd scalar indices are disjoint" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[2 * k]);
  print(v[2 * k + 1]);
  print(v[2 * j + 1]);
  print(v[k * 2]);
  print(v[2 * j - 1]);
  print(v[-(2 * k)]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[2 * k]); // label: 3
      print(v[2 * k + 1]); // label: 4
      print(v[2 * j + 1]); // label: 5
      print(v[k * 2]); // label: 6
      print(v[2 * j - 1]); // label: 7
      print(v[-(2 * k)]); // label: 8
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (not (Access.may_overlap (path 3) (path 5)));
  assert (not (Access.may_overlap (path 5) (path 3)));
  assert (not (Access.may_overlap (path 6) (path 7)));
  assert (not (Access.may_overlap (path 7) (path 6)));
  assert (not (Access.may_overlap (path 8) (path 5)));
  assert (not (Access.may_overlap (path 5) (path 8)))

let%expect_test "Matching or unknown parity allows scalar indices to overlap" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[2 * k + 1]);
  print(v[2 * j + 3]);
  print(v[2 * k]);
  print(v[2 * j]);
  print(v[k * j]);
  print(v[2]);
  print(v[3]);
  print(v[k + 1]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[2 * k + 1]); // label: 3
      print(v[2 * j + 3]); // label: 4
      print(v[2 * k]); // label: 5
      print(v[2 * j]); // label: 6
      print(v[k * j]); // label: 7
      print(v[2]); // label: 8
      print(v[3]); // label: 9
      print(v[k + 1]); // label: 10
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 7) (path 8));
  assert (Access.may_overlap (path 8) (path 7));
  assert (Access.may_overlap (path 7) (path 9));
  assert (Access.may_overlap (path 9) (path 7));
  assert (Access.may_overlap (path 10) (path 6));
  assert (Access.may_overlap (path 6) (path 10))

let%expect_test
    "An open-ended range includes its lower bound and everything above it" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[2]);
  print(v[3:]);
  print(v[4]);
  print(v[3]);
  print(v[10]);
  print(v[10:]);
  print(v[1]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[2]); // label: 3
      print(v[3:]); // label: 4
      print(v[4]); // label: 5
      print(v[3]); // label: 6
      print(v[10]); // label: 7
      print(v[10:]); // label: 8
      print(v[1]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (Access.may_overlap (path 5) (path 4));
  assert (Access.may_overlap (path 4) (path 5));
  assert (Access.may_overlap (path 6) (path 4));
  assert (Access.may_overlap (path 4) (path 6));
  assert (Access.may_overlap (path 7) (path 8));
  assert (Access.may_overlap (path 8) (path 7));
  assert (not (Access.may_overlap (path 9) (path 8)));
  assert (not (Access.may_overlap (path 8) (path 9)))

let%expect_test
    "A scalar and an open-ended range can overlap when either index is unknown"
    =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[k]);
  print(v[3:]);
  print(v[3]);
  print(v[k:]);
  print(v[j:]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[k]); // label: 3
      print(v[3:]); // label: 4
      print(v[3]); // label: 5
      print(v[k:]); // label: 6
      print(v[j:]); // label: 7
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3))

let%expect_test
    "A bounded range includes its endpoints and excludes elements outside it" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[2]);
  print(v[1:2]);
  print(v[3]);
  print(v[2:4]);
  print(v[4]);
  print(v[1]);
  print(v[3:3]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[2]); // label: 3
      print(v[1:2]); // label: 4
      print(v[3]); // label: 5
      print(v[2:4]); // label: 6
      print(v[4]); // label: 7
      print(v[1]); // label: 8
      print(v[3:3]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (not (Access.may_overlap (path 5) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 5)));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (Access.may_overlap (path 7) (path 6));
  assert (Access.may_overlap (path 6) (path 7));
  assert (not (Access.may_overlap (path 8) (path 6)));
  assert (not (Access.may_overlap (path 6) (path 8)));
  assert (Access.may_overlap (path 5) (path 9));
  assert (Access.may_overlap (path 9) (path 5))

let%expect_test "A scalar can fall in a range with an unknown index or bound" =
  let source =
    {|data {
  vector[10] v;
  int k;
}
model {
  print(v[1]);
  print(v[1:k]);
  print(v[k]);
  print(v[2:4]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
    }
    model {
      print(v[1]); // label: 3
      print(v[1:k]); // label: 4
      print(v[k]); // label: 5
      print(v[2:4]); // label: 6
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5))

let%expect_test "A scalar overlaps an index array when it matches any element" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[2]);
  print(v[{1, 3}]);
  print(v[3]);
  print(v[1]);
  print(v[{1}]);
  print(v[10]);
  print(v[{10, 1, 10}]);
  print(v[{1, 9}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[2]); // label: 3
      print(v[{1, 3}]); // label: 4
      print(v[3]); // label: 5
      print(v[1]); // label: 6
      print(v[{1}]); // label: 7
      print(v[10]); // label: 8
      print(v[{10, 1, 10}]); // label: 9
      print(v[{1, 9}]); // label: 10
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (Access.may_overlap (path 5) (path 4));
  assert (Access.may_overlap (path 4) (path 5));
  assert (Access.may_overlap (path 6) (path 7));
  assert (Access.may_overlap (path 7) (path 6));
  assert (not (Access.may_overlap (path 3) (path 7)));
  assert (not (Access.may_overlap (path 7) (path 3)));
  assert (Access.may_overlap (path 8) (path 9));
  assert (Access.may_overlap (path 9) (path 8));
  assert (not (Access.may_overlap (path 8) (path 10)));
  assert (not (Access.may_overlap (path 10) (path 8)))

let%expect_test "An unknown scalar or array element can be a match" =
  let source =
    {|data {
  vector[10] v;
  int k;
  array[3] int idx;
}
model {
  print(v[2]);
  print(v[{1, k}]);
  print(v[k]);
  print(v[{1, 3}]);
  print(v[idx]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      array[3] int idx;
    }
    model {
      print(v[2]); // label: 3
      print(v[{1, k}]); // label: 4
      print(v[k]); // label: 5
      print(v[{1, 3}]); // label: 6
      print(v[idx]); // label: 7
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3))

let%expect_test "Two open-ended ranges can always overlap" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[2:]);
  print(v[3:]);
  print(v[1:]);
  print(v[1:]);
  print(v[3:]);
  print(v[10:]);
  print(v[10:]);
  print(v[k:]);
  print(v[j:]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[2:]); // label: 3
      print(v[3:]); // label: 4
      print(v[1:]); // label: 5
      print(v[1:]); // label: 6
      print(v[3:]); // label: 7
      print(v[10:]); // label: 8
      print(v[10:]); // label: 9
      print(v[k:]); // label: 10
      print(v[j:]); // label: 11
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 4) (path 7));
  assert (Access.may_overlap (path 7) (path 4));
  assert (Access.may_overlap (path 5) (path 8));
  assert (Access.may_overlap (path 8) (path 5));
  assert (Access.may_overlap (path 8) (path 9));
  assert (Access.may_overlap (path 9) (path 8));
  assert (Access.may_overlap (path 10) (path 11));
  assert (Access.may_overlap (path 11) (path 10))

let%expect_test
    "An open-ended range overlaps a bounded range that reaches its lower bound"
    =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[3:]);
  print(v[1:2]);
  print(v[3:4]);
  print(v[1:3]);
  print(v[4:5]);
  print(v[10:]);
  print(v[10:10]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[3:]); // label: 3
      print(v[1:2]); // label: 4
      print(v[3:4]); // label: 5
      print(v[1:3]); // label: 6
      print(v[4:5]); // label: 7
      print(v[10:]); // label: 8
      print(v[10:10]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (Access.may_overlap (path 3) (path 5));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3));
  assert (Access.may_overlap (path 8) (path 9));
  assert (Access.may_overlap (path 9) (path 8))

let%expect_test
    "Unknown bounds can leave the intersection of two ranges undecided" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[k:]);
  print(v[1:2]);
  print(v[3:]);
  print(v[1:j]);
  print(v[1:k]);
  print(v[j:4]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[k:]); // label: 3
      print(v[1:2]); // label: 4
      print(v[3:]); // label: 5
      print(v[1:j]); // label: 6
      print(v[1:k]); // label: 7
      print(v[j:4]); // label: 8
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 7) (path 8));
  assert (Access.may_overlap (path 8) (path 7))

let%expect_test
    "An index array overlaps an open-ended range if any element reaches its \
     lower bound" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[3:]);
  print(v[{1, 3}]);
  print(v[{1, 2}]);
  print(v[{4, 5}]);
  print(v[10:]);
  print(v[{10, 1, 10}]);
  print(v[{1, 9}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[3:]); // label: 3
      print(v[{1, 3}]); // label: 4
      print(v[{1, 2}]); // label: 5
      print(v[{4, 5}]); // label: 6
      print(v[10:]); // label: 7
      print(v[{10, 1, 10}]); // label: 8
      print(v[{1, 9}]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (not (Access.may_overlap (path 3) (path 5)));
  assert (not (Access.may_overlap (path 5) (path 3)));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (Access.may_overlap (path 7) (path 8));
  assert (Access.may_overlap (path 8) (path 7));
  assert (not (Access.may_overlap (path 7) (path 9)));
  assert (not (Access.may_overlap (path 9) (path 7)))

let%expect_test "An unknown lower bound or array element can allow overlap" =
  let source =
    {|data {
  vector[10] v;
  int k;
  array[3] int idx;
}
model {
  print(v[k:]);
  print(v[{1, 3}]);
  print(v[3:]);
  print(v[idx]);
  print(v[{1, k}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      array[3] int idx;
    }
    model {
      print(v[k:]); // label: 3
      print(v[{1, 3}]); // label: 4
      print(v[3:]); // label: 5
      print(v[idx]); // label: 6
      print(v[{1, k}]); // label: 7
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 5) (path 7));
  assert (Access.may_overlap (path 7) (path 5))

let%expect_test "Two ranges sharing an endpoint overlap" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[1:2]);
  print(v[2:4]);
  print(v[1:3]);
  print(v[3:5]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[1:2]); // label: 3
      print(v[2:4]); // label: 4
      print(v[1:3]); // label: 5
      print(v[3:5]); // label: 6
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5))

let%expect_test "Ranges are disjoint when one ends before the other starts" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[1:2]);
  print(v[3:4]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[1:2]); // label: 3
      print(v[3:4]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)))

let%expect_test "Two ranges overlap when one contains the other" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[2:4]);
  print(v[2:4]);
  print(v[1:10]);
  print(v[2:3]);
  print(v[5:5]);
  print(v[10:10]);
  print(v[10:10]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[2:4]); // label: 3
      print(v[2:4]); // label: 4
      print(v[1:10]); // label: 5
      print(v[2:3]); // label: 6
      print(v[5:5]); // label: 7
      print(v[10:10]); // label: 8
      print(v[10:10]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 7) (path 5));
  assert (Access.may_overlap (path 5) (path 7));
  assert (Access.may_overlap (path 8) (path 9));
  assert (Access.may_overlap (path 9) (path 8))

let%expect_test
    "A known bound can prove disjointness even if the other bound is unknown" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
}
model {
  print(v[1]);
  print(v[2:k]);
  print(v[10]);
  print(v[k:9]);
  print(v[3:]);
  print(v[k:2]);
  print(v[3:j]);
  print(v[5:k]);
  print(v[j:4]);
  print(v[{3, 4}]);
  print(v[{1, 2}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
    }
    model {
      print(v[1]); // label: 3
      print(v[2:k]); // label: 4
      print(v[10]); // label: 5
      print(v[k:9]); // label: 6
      print(v[3:]); // label: 7
      print(v[k:2]); // label: 8
      print(v[3:j]); // label: 9
      print(v[5:k]); // label: 10
      print(v[j:4]); // label: 11
      print(v[{3, 4}]); // label: 12
      print(v[{1, 2}]); // label: 13
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (not (Access.may_overlap (path 5) (path 6)));
  assert (not (Access.may_overlap (path 6) (path 5)));
  assert (not (Access.may_overlap (path 7) (path 8)));
  assert (not (Access.may_overlap (path 8) (path 7)));
  assert (not (Access.may_overlap (path 8) (path 9)));
  assert (not (Access.may_overlap (path 9) (path 8)));
  assert (not (Access.may_overlap (path 10) (path 11)));
  assert (not (Access.may_overlap (path 11) (path 10)));
  assert (not (Access.may_overlap (path 8) (path 12)));
  assert (not (Access.may_overlap (path 12) (path 8)));
  assert (not (Access.may_overlap (path 9) (path 13)));
  assert (not (Access.may_overlap (path 13) (path 9)))

let%expect_test "A reversed range is empty" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[:]);
  print(v[3:2]);
  print(v[10:1]);
  print(v[3]);
  print(v[4:3]);
  print(v[3:]);
  print(v[1:4]);
  print(v[{2, 3}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[:]); // label: 3
      print(v[3:2]); // label: 4
      print(v[10:1]); // label: 5
      print(v[3]); // label: 6
      print(v[4:3]); // label: 7
      print(v[3:]); // label: 8
      print(v[1:4]); // label: 9
      print(v[{2, 3}]); // label: 10
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (not (Access.may_overlap (path 3) (path 5)));
  assert (not (Access.may_overlap (path 5) (path 3)));
  assert (not (Access.may_overlap (path 6) (path 7)));
  assert (not (Access.may_overlap (path 7) (path 6)));
  assert (not (Access.may_overlap (path 8) (path 7)));
  assert (not (Access.may_overlap (path 7) (path 8)));
  assert (not (Access.may_overlap (path 4) (path 9)));
  assert (not (Access.may_overlap (path 9) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 7)));
  assert (not (Access.may_overlap (path 7) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 10)));
  assert (not (Access.may_overlap (path 10) (path 4)))

let%expect_test
    "A bounded range overlaps an index array if it contains any element" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[2:2]);
  print(v[{1, 3}]);
  print(v[2:3]);
  print(v[2:4]);
  print(v[{2, 4}]);
  print(v[{3}]);
  print(v[{1, 5}]);
  print(v[{4, 2, 4}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[2:2]); // label: 3
      print(v[{1, 3}]); // label: 4
      print(v[2:3]); // label: 5
      print(v[2:4]); // label: 6
      print(v[{2, 4}]); // label: 7
      print(v[{3}]); // label: 8
      print(v[{1, 5}]); // label: 9
      print(v[{4, 2, 4}]); // label: 10
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (Access.may_overlap (path 5) (path 4));
  assert (Access.may_overlap (path 4) (path 5));
  assert (Access.may_overlap (path 6) (path 7));
  assert (Access.may_overlap (path 7) (path 6));
  assert (Access.may_overlap (path 6) (path 8));
  assert (Access.may_overlap (path 8) (path 6));
  assert (not (Access.may_overlap (path 6) (path 9)));
  assert (not (Access.may_overlap (path 9) (path 6)));
  assert (Access.may_overlap (path 6) (path 10));
  assert (Access.may_overlap (path 10) (path 6))

let%expect_test
    "An unknown index array or array element can intersect a bounded range" =
  let source =
    {|data {
  vector[10] v;
  int k;
  array[3] int idx;
}
model {
  print(v[1:2]);
  print(v[idx]);
  print(v[2:4]);
  print(v[{k}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      array[3] int idx;
    }
    model {
      print(v[1:2]); // label: 3
      print(v[idx]); // label: 4
      print(v[2:4]); // label: 5
      print(v[{k}]); // label: 6
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5))

let%expect_test "Two index arrays overlap when they share an element" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[{1, 3}]);
  print(v[{2, 4}]);
  print(v[{3, 4}]);
  print(v[{1, 3}]);
  print(v[{1}]);
  print(v[{2}]);
  print(v[{1}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[{1, 3}]); // label: 3
      print(v[{2, 4}]); // label: 4
      print(v[{3, 4}]); // label: 5
      print(v[{1, 3}]); // label: 6
      print(v[{1}]); // label: 7
      print(v[{2}]); // label: 8
      print(v[{1}]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (Access.may_overlap (path 3) (path 5));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 3) (path 6));
  assert (Access.may_overlap (path 6) (path 3));
  assert (not (Access.may_overlap (path 7) (path 8)));
  assert (not (Access.may_overlap (path 8) (path 7)));
  assert (Access.may_overlap (path 7) (path 9));
  assert (Access.may_overlap (path 9) (path 7))

let%expect_test "Array order and repeated indices do not change overlap" =
  let source =
    {|data {
  vector[10] v;
}
model {
  print(v[{1, 1}]);
  print(v[{2, 2}]);
  print(v[{3, 1}]);
  print(v[{1, 3}]);
  print(v[{1, 1}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
    }
    model {
      print(v[{1, 1}]); // label: 3
      print(v[{2, 2}]); // label: 4
      print(v[{3, 1}]); // label: 5
      print(v[{1, 3}]); // label: 6
      print(v[{1, 1}]); // label: 7
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)));
  assert (Access.may_overlap (path 5) (path 6));
  assert (Access.may_overlap (path 6) (path 5));
  assert (Access.may_overlap (path 3) (path 7));
  assert (Access.may_overlap (path 7) (path 3))

let%expect_test "An unknown element can belong to both index arrays" =
  let source =
    {|data {
  vector[10] v;
  int k;
  int j;
  array[3] int idx;
}
model {
  print(v[idx]);
  print(v[{1, 3}]);
  print(v[idx]);
  print(v[{k}]);
  print(v[{j}]);
  print(v[{1, k}]);
  print(v[{2, 3}]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      int k;
      int j;
      array[3] int idx;
    }
    model {
      print(v[idx]); // label: 3
      print(v[{1, 3}]); // label: 4
      print(v[idx]); // label: 5
      print(v[{k}]); // label: 6
      print(v[{j}]); // label: 7
      print(v[{1, k}]); // label: 8
      print(v[{2, 3}]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3));
  assert (Access.may_overlap (path 3) (path 5));
  assert (Access.may_overlap (path 5) (path 3));
  assert (Access.may_overlap (path 6) (path 7));
  assert (Access.may_overlap (path 7) (path 6));
  assert (Access.may_overlap (path 8) (path 9));
  assert (Access.may_overlap (path 9) (path 8))

let%expect_test "Different columns remain disjoint after All" =
  let source =
    {|data {
  matrix[10, 10] v;
}
model {
  print(v[:, 1]);
  print(v[:, 2]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      matrix[10, 10] v;
    }
    model {
      print(v[:, 1]); // label: 3
      print(v[:, 2]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)))

let%expect_test "Overlapping row ranges share a column" =
  let source =
    {|data {
  matrix[10, 10] v;
}
model {
  print(v[1:2, 1]);
  print(v[2:3, 1]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      matrix[10, 10] v;
    }
    model {
      print(v[1:2, 1]); // label: 3
      print(v[2:3, 1]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3))

let%expect_test "Different columns separate unknown row selections" =
  let source =
    {|data {
  matrix[10, 10] v;
  int k;
  array[3] int idx;
}
model {
  print(v[idx, 1]);
  print(v[k:4, 2]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      matrix[10, 10] v;
      int k;
      array[3] int idx;
    }
    model {
      print(v[idx, 1]); // label: 3
      print(v[k:4, 2]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)))

let%expect_test "Disjoint column ranges separate matching row arrays" =
  let source =
    {|data {
  matrix[10, 10] v;
}
model {
  print(v[{1, 3}, 1:2]);
  print(v[{1, 3}, 3:4]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      matrix[10, 10] v;
    }
    model {
      print(v[{1, 3}, 1:2]); // label: 3
      print(v[{1, 3}, 3:4]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)))

let%expect_test "A whole column overlaps a whole row at their intersection" =
  let source =
    {|data {
  matrix[10, 10] v;
}
model {
  print(v[:, 1]);
  print(v[1, :]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      matrix[10, 10] v;
    }
    model {
      print(v[:, 1]); // label: 3
      print(v[1, :]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3))

let%expect_test "A whole row is disjoint from an element in another row" =
  let source =
    {|data {
  matrix[10, 10] v;
}
model {
  print(v[1]);
  print(v[2, 1]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      matrix[10, 10] v;
    }
    model {
      print(v[1]); // label: 3
      print(v[2, 1]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 3) (path 4)));
  assert (not (Access.may_overlap (path 4) (path 3)))

let%expect_test "A whole row overlaps an element in that row" =
  let source =
    {|data {
  matrix[10, 10] v;
}
model {
  print(v[1]);
  print(v[1, 2]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      matrix[10, 10] v;
    }
    model {
      print(v[1]); // label: 3
      print(v[1, 2]); // label: 4
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 3) (path 4));
  assert (Access.may_overlap (path 4) (path 3))

let%expect_test "An omitted lower bound starts at one" =
  let source = {|model {
  vector[10] v;
  print(v[3:]);
  print(v[:2]);
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[10] v; // label: 3
      print(v[3:]); // label: 4
      print(v[:2]); // label: 5
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 4) (path 5)));
  assert (not (Access.may_overlap (path 5) (path 4)))

let%expect_test "Nested slice: position one overlaps original element two" =
  let source = {|model {
  vector[4] v;
  print(v[2:4][1]);
  print(v[2]);
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      print(v[2:4][1]); // label: 4
      print(v[2]); // label: 5
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 4) (path 5));
  assert (Access.may_overlap (path 5) (path 4))

let%expect_test "Nested slice: an element outside the base slice is disjoint" =
  let source = {|model {
  vector[4] v;
  print(v[2:4][1]);
  print(v[1]);
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      print(v[2:4][1]); // label: 4
      print(v[1]); // label: 5
    }
    |}];
  let path = read_path_of_v statement_map in
  assert (not (Access.may_overlap (path 4) (path 5)));
  assert (not (Access.may_overlap (path 5) (path 4)))

let%expect_test "Nested slice: the retained base slice can overestimate overlap"
    =
  let source = {|model {
  vector[4] v;
  print(v[2:4][1]);
  print(v[3]);
}|} in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    model {
      vector[4] v; // label: 3
      print(v[2:4][1]); // label: 4
      print(v[3]); // label: 5
    }
    |}];
  (* The analysis keeps the whole slice v[2:4] when reading v[2:4][1]. *)
  let path = read_path_of_v statement_map in
  assert (Access.may_overlap (path 4) (path 5));
  assert (Access.may_overlap (path 5) (path 4))

let%expect_test "Empty selections never overlap any index form" =
  let source =
    {|data {
  vector[10] v;
  array[3] int idx;
}
model {
  print(v[:]);
  print(v[2]);
  print(v[2:]);
  print(v[1:3]);
  print(v[{2}]);
  print(v[idx]);
  print(v[3:2]);
}|}
  in
  let statement_map, statements = get_statements source in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels statements);
  [%expect
    {|
    data {
      vector[10] v;
      array[3] int idx;
    }
    model {
      print(v[:]); // label: 3
      print(v[2]); // label: 4
      print(v[2:]); // label: 5
      print(v[1:3]); // label: 6
      print(v[{2}]); // label: 7
      print(v[idx]); // label: 8
      print(v[3:2]); // label: 9
    }
    |}];
  let path = read_path_of_v statement_map in
  (* Stan requires at least one element in an array literal. *)
  let empty_array =
    Expr.Helpers.internal_funapp FnMakeArray []
      {Expr.Typed.Meta.empty with type_= UArray UInt} in
  let empty = [Access.Subscript (Index.MultiIndex empty_array)] in
  let reversed = path 9 in
  let selections =
    [path 3; path 4; path 5; path 6; path 7; path 8; empty; reversed] in
  List.iter selections ~f:(fun selection ->
      assert (not (Access.may_overlap empty selection));
      assert (not (Access.may_overlap selection empty));
      assert (not (Access.may_overlap reversed selection));
      assert (not (Access.may_overlap selection reversed)))
