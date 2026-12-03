open Std
open Std.Sexp_conv
open Analysis_and_optimization.Dependence_analysis
open Middle
open Analysis_and_optimization.Dataflow_types

let loop_with_break_and_continue =
  {|model {
  int i;
  i = 0;
  if (i < 0)
  {
    print(i);
  } else {
    for (j in 1:10)
    {
      if (j > 9)
      {
        break;
      }
      if (j > 8 && i < -1)
      {
        continue;
      }
      if (j > 5)
      {
        continue;
      } else {
        print("Badger", i + j);
      }
      print("Fin");
    }
  }
}|}

let%expect_test "Transitive dependencies through a loop with break and continue"
    =
  let source = loop_with_break_and_continue in
  let mir = Test_utils.mir_of_string source in
  let graph = log_prob_dependency_graph mir in
  let statements =
    Analysis_and_optimization.Dataflow_utils.build_statement_map
      (fun Stmt.{pattern; _} -> pattern)
      (fun Stmt.{meta; _} -> meta.Location_span.begin_loc.line_num)
      Stmt.{meta= Location_span.empty; pattern= SList mir.log_prob} in
  let root, model =
    match LabelMap.min_binding statements with
    | root, (Stmt.Pattern.SList [model], _) -> (root, model)
    | _ -> failwith "Expected a single model block" in
  (* The outer statement list has no source line. The model block starts on line
     1 in this fixture, but MIR gives it the location of its first child. *)
  let source_line id : int option =
    if id = root then None
    else if id = model then Some 1
    else Some (snd (LabelMap.find id statements)) in
  let lines = String.split_lines source |> Array.of_list in
  let line_number : int option -> string = function
    | None -> "-"
    | Some line -> Int.to_string line in
  Fmt.pr "%4s  %-32s  %s@." "Line" "Stan source" "Depends on lines";
  LabelMap.iter graph ~f:(fun ~key:id ~data:dependencies ->
      let line = source_line id in
      let code =
        match line with
        | None -> "<outer statement list>"
        | Some n -> lines.(n - 1) in
      let refs =
        match Set.Poly.to_list dependencies with
        | [] -> "none"
        | ids ->
            List.map ids ~f:(fun id -> line_number (source_line id))
            |> String.concat ~sep:", " in
      Fmt.pr "%4s  %-32s  %s@." (line_number line) code refs);
  [%expect
    {|
    Line  Stan source                       Depends on lines
       -  <outer statement list>            none
       1  model {                           none
       2    int i;                          none
       3    i = 0;                          none
       4    if (i < 0)                      3
       5    {                               3, 4
       6      print(i);                     3, 4
       7    } else {                        3, 4
       8      for (j in 1:10)               3, 4, 10, 12
       9      {                             3, 4, 8, 10, 12
      10        if (j > 9)                  3, 4, 8, 12
      11        {                           3, 4, 8, 10, 12
      12          break;                    3, 4, 8, 10
      14        if (j > 8 && i < -1)        3, 4, 8, 10, 12
      15        {                           3, 4, 8, 10, 12, 14
      16          continue;                 3, 4, 8, 10, 12, 14
      18        if (j > 5)                  3, 4, 8, 10, 12, 14, 16
      19        {                           3, 4, 8, 10, 12, 14, 16, 18
      20          continue;                 3, 4, 8, 10, 12, 14, 16, 18
      21        } else {                    3, 4, 8, 10, 12, 14, 16, 18
      22          print("Badger", i + j);   3, 4, 8, 10, 12, 14, 16, 18
      24        print("Fin");               3, 4, 8, 10, 12, 14, 16, 18, 20
    |}]

let example1_program = Test_utils.mir_of_string loop_with_break_and_continue

let%expect_test "Variable dependency example" =
  let deps =
    node_vars_dependencies
      (log_prob_build_dep_info_map example1_program)
      (Set.Poly.singleton (VVar "j"))
      17 in
  print_s [%sexp (deps : label Set.Poly.t)];
  [%expect {|
      (4 5 9 11 13 14 16)
    |}]

let uninitialized_var_example =
  Test_utils.mir_of_string
    {|
        functions {
          int f(int y) {
            int x;
            if (y > 2)
              return y + 24;
            return y + 2;
          }
        }
        data {
          real w;
        }
        transformed data {
          real wu;
          print(wu);
          print(w);
          wu = w;
        }
        parameters {
          real x;
        }
        model
        {
          int i;
          int z = 0;
          print(i);
          print(z);
          print(x);
          if (z == 1) {
            i = 1;
          } else {}
          print(i);
          if (z == 2) {
            i = 1;
          } else {
            i = 2;
          }
          print(i);
        }
        generated quantities {
          int k;
          print(k);
        }
      |}

let%expect_test "Uninitialized variables example" =
  let deps = mir_uninitialized_variables uninitialized_var_example in
  print_s [%sexp (deps : (Location_span.t * string) Set.Poly.t)];
  [%expect
    {|
      ((((begin_loc
          ((filename string) (line_num 15) (col_num 16) (byte_num 270)
           (included_from ())))
         (end_loc
          ((filename string) (line_num 15) (col_num 18) (byte_num 272)
           (included_from ()))))
        wu)
       (((begin_loc
          ((filename string) (line_num 26) (col_num 16) (byte_num 450)
           (included_from ())))
         (end_loc
          ((filename string) (line_num 26) (col_num 17) (byte_num 451)
           (included_from ()))))
        i)
       (((begin_loc
          ((filename string) (line_num 32) (col_num 16) (byte_num 573)
           (included_from ())))
         (end_loc
          ((filename string) (line_num 32) (col_num 17) (byte_num 574)
           (included_from ()))))
        i)
       (((begin_loc
          ((filename string) (line_num 42) (col_num 16) (byte_num 764)
           (included_from ())))
         (end_loc
          ((filename string) (line_num 42) (col_num 17) (byte_num 765)
           (included_from ()))))
        k))
    |}]

module Access = Analysis_and_optimization.Dependence

(** Checks that the statement reads the whole [variable] and that exactly the
    statements in [writer_labels] can supply its value. *)
let assert_reaching_writer statements ~read_label ~variable
    ~(writer_labels : int list) : unit =
  let _, node = LabelMap.find read_label statements in
  let var = Access.{variable; path= []} in
  assert (node.accesses.reads = [var]);
  let writers = reaching_defn_lookup node.reaching_defn_entry var in
  assert (Set.Poly.to_list writers = writer_labels)

let print_dep_labels source statements : unit =
  let lines =
    LabelMap.map statements ~f:(fun (stmt, info) ->
        (stmt, info.meta.Location_span.begin_loc.line_num)) in
  List.iteri
    (String.split_lines source)
    ~f:(Dataflow_utils.print_labels (LabelMap.bindings lines))

let%expect_test "Whole and indexed reads of input data depend on model entry" =
  let source =
    {|data {
  vector[2] v;
}
model {
  print(v);
  print(v[1]);
}|} in
  let mir = Test_utils.mir_of_string source in
  let statements = log_prob_build_dep_info_map mir in
  print_dep_labels source statements;
  [%expect
    {|
    data {
      vector[2] v;
    }
    model {
      print(v); // label: 3
      print(v[1]); // label: 4
    }
    |}];
  (* Label 1 is the outer statement list where inputs are available. *)
  assert (Set.Poly.to_list (node_immediate_dependencies statements 3) = [1]);
  assert (Set.Poly.to_list (node_immediate_dependencies statements 4) = [1])

let%expect_test "Reading v[1] + v[2] depends on both writes and excludes v[3]" =
  let source =
    {|model {
  vector[3] v;
  v[1] = 1;
  v[2] = 2;
  v[3] = 3;
  print(v[1] + v[2]);
}|}
  in
  let mir = Test_utils.mir_of_string source in
  let statements = log_prob_build_dep_info_map mir in
  print_dep_labels source statements;
  [%expect
    {|
    model {
      vector[3] v; // label: 3
      v[1] = 1; // label: 4
      v[2] = 2; // label: 5
      v[3] = 3; // label: 6
      print(v[1] + v[2]); // label: 7
    }
    |}];
  let deps =
    node_vars_dependencies statements (Set.Poly.singleton (VVar "v")) 7 in
  assert (Set.Poly.to_list deps = [3; 4; 5])

let%expect_test "The for header supplies j to print(j)" =
  let source = {|model {
  for (j in 1:10) {
    print(j);
  }
}|} in
  let mir = Test_utils.mir_of_string source in
  let statements = log_prob_build_dep_info_map mir in
  print_dep_labels source statements;
  [%expect
    {|
    model {
      for (j in 1:10) { // label: 3
        print(j); // label: 5
      }
    }
    |}];
  assert_reaching_writer statements ~read_label:5 ~variable:"j"
    ~writer_labels:[3]

let%expect_test "A continue can carry x = 1 past the later write of x = 2" =
  let source =
    {|model {
  int x = 0;
  for (j in 1:3) {
    print(x);
    x = 1;
    if (j == 1) {
      continue;
    }
    x = 2;
  }
}|}
  in
  let mir = Test_utils.mir_of_string source in
  let statements = log_prob_build_dep_info_map mir in
  print_dep_labels source statements;
  [%expect
    {|
    model {
      int x = 0; // label: 3, 4
      for (j in 1:3) { // label: 5
        print(x); // label: 7
        x = 1; // label: 8
        if (j == 1) { // label: 9
          continue; // label: 11
        }
        x = 2; // label: 12
      }
    }
    |}];
  let _, print_x = LabelMap.find 7 statements in
  let x = Access.{variable= "x"; path= []} in
  assert (print_x.accesses.reads = [x]);
  let writers = reaching_defn_lookup print_x.reaching_defn_entry x in
  assert (Set.Poly.to_list writers = [4; 8; 12])

let%expect_test
    "Random subscripts: the return can read the initial vector or either \
     element write" =
  let source =
    {|functions {
  real pick_rng(vector theta) {
    vector[num_elements(theta) + 1] v;
    v = rep_vector(0, num_elements(theta) + 1);
    v[categorical_rng(theta)] = 1;
    v[categorical_rng(theta)] = 2;
    return v[categorical_rng(theta) + 1];
  }
}
model {}|}
  in
  let mir = Test_utils.mir_of_string source in
  let body = Test_utils.function_body_exn mir "pick_rng" in
  let statements = build_dep_info_map mir body in
  print_dep_labels source statements;
  [%expect
    {|
    functions {
      real pick_rng(vector theta) {
        vector[num_elements(theta) + 1] v; // label: 2, 3, 4
        v = rep_vector(0, num_elements(theta) + 1); // label: 5
        v[categorical_rng(theta)] = 1; // label: 6
        v[categorical_rng(theta)] = 2; // label: 7
        return v[categorical_rng(theta) + 1]; // label: 8
      }
    }
    model {}
    |}];
  let _, return_stmt = LabelMap.find 8 statements in
  match
    List.filter return_stmt.accesses.reads ~f:(fun read ->
        String.equal read.Access.variable "v")
  with
  | [({path= [Subscript (Single _)]; _} as read)] ->
      let writers = reaching_defn_lookup return_stmt.reaching_defn_entry read in
      assert (Set.Poly.to_list writers = [5; 6; 7])
  | _ -> failwith "Expected the return to read a single element of v"

let%expect_test "A second write to v[k] replaces the first when k stays fixed" =
  let source =
    {|data {
  int<lower=1, upper=2> k;
}
model {
  array[2] int v = {0, 0};
  v[k] = 1;
  v[k] = 2;
  print(v);
}|}
  in
  let mir = Test_utils.mir_of_string source in
  let statements = log_prob_build_dep_info_map mir in
  print_dep_labels source statements;
  [%expect
    {|
    data {
      int<lower=1, upper=2> k;
    }
    model {
      array[2] int v = {0, 0}; // label: 3, 4
      v[k] = 1; // label: 5
      v[k] = 2; // label: 6
      print(v); // label: 7
    }
    |}];
  assert_reaching_writer statements ~read_label:7 ~variable:"v"
    ~writer_labels:[4; 6]

let%expect_test
    "Reassigning the index keeps both element writes as possible writers" =
  let source =
    {|model {
  int k = 1;
  array[2] int v = {0, 0};
  v[k] = 1;
  k = 2;
  v[k] = 2;
  print(v);
}|}
  in
  let mir = Test_utils.mir_of_string source in
  let statements = log_prob_build_dep_info_map mir in
  print_dep_labels source statements;
  [%expect
    {|
    model {
      int k = 1; // label: 3, 4
      array[2] int v = {0, 0}; // label: 5, 6
      v[k] = 1; // label: 7
      k = 2; // label: 8
      v[k] = 2; // label: 9
      print(v); // label: 10
    }
    |}];
  assert_reaching_writer statements ~read_label:10 ~variable:"v"
    ~writer_labels:[6; 7; 9]

let%expect_test
    "Reassigning i replaces its writer and preserves the writer of j" =
  let source = {|model {
  int i;
  int j;
  i = 0;
  j = 1;
  i = j;
}|} in
  let mir = Test_utils.mir_of_string source in
  let statements = log_prob_build_dep_info_map mir in
  print_dep_labels source statements;
  [%expect
    {|
    model {
      int i; // label: 3
      int j; // label: 4
      i = 0; // label: 5
      j = 1; // label: 6
      i = j; // label: 7
    }
    |}];
  assert_reaching_writer statements ~read_label:7 ~variable:"j"
    ~writer_labels:[6];
  let _, assignment = LabelMap.find 7 statements in
  let i = Access.{variable= "i"; path= []} in
  let j = Access.{variable= "j"; path= []} in
  let before = Set.Poly.to_list assignment.reaching_defn_entry in
  let after = Set.Poly.to_list assignment.reaching_defn_exit in
  assert (before = [(i, 5); (j, 6)]);
  assert (after = [(i, 7); (j, 6)])
