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
  let source_line id =
    if id = root then None
    else if id = model then Some 1
    else Some (snd (LabelMap.find id statements)) in
  let lines = String.split_lines source |> Array.of_list in
  let line_number = function None -> "-" | Some line -> Int.to_string line in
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

let line_of info = info.meta.Location_span.begin_loc.line_num

let check_read_writers ~block ~variable ~read_line ~expected_writer_lines source
    =
  let source = String.trim source in
  let mir = Test_utils.mir_of_string source in
  let statements =
    match block with
    | `Model -> log_prob_build_dep_info_map mir
    | `Function name ->
        build_dep_info_map mir (Test_utils.function_body_exn mir name) in
  let _, info = Test_utils.statement_on_line statements ~line_of read_line in
  match
    List.filter info.accesses.reads ~f:(fun read ->
        String.equal read.Analysis_and_optimization.Dependence.variable variable)
  with
  | [read] ->
      let writers =
        reaching_defn_lookup info.reaching_defn_entry read
        |> Set.Poly.to_list
        |> List.map ~f:(fun id -> line_of (snd (LabelMap.find id statements)))
        |> List.sort ~cmp:Int.compare in
      if writers <> expected_writer_lines then
        let pp = Fmt.list ~sep:(Fmt.any ", ") Fmt.int in
        Fmt.failwith
          "Read of %s on line %d (%s): expected writer lines [%a], got [%a]"
          variable read_line
          (String.trim (List.nth (String.split_lines source) (read_line - 1)))
          pp expected_writer_lines pp writers
  | reads ->
      Fmt.failwith "Expected one read of %s on line %d, found %d" variable
        read_line (List.length reads)

let%test_unit "The for header supplies j to print(j)" =
  check_read_writers ~block:`Model ~variable:"j" ~read_line:3
    ~expected_writer_lines:[2]
    {|
      model {
        for (j in 1:10) {
          print(j);
        }
      }
    |}

let%test_unit "A continue can carry x = 1 past the later write of x = 2" =
  check_read_writers ~block:`Model ~variable:"x" ~read_line:4
    ~expected_writer_lines:[2; 5; 7]
    {|
      model {
        int x = 0;
        for (j in 1:3) {
          print(x);
          x = 1;
          if (j == 1) continue;
          x = 2;
        }
      }
    |}

let%test_unit
    "Random subscripts: the return can read the initial vector or either \
     element write" =
  check_read_writers ~block:(`Function "pick_rng") ~variable:"v" ~read_line:7
    ~expected_writer_lines:[4; 5; 6]
    {|
      functions {
        real pick_rng(vector theta) {
          vector[num_elements(theta) + 1] v;
          v = rep_vector(0, num_elements(theta) + 1);
          v[categorical_rng(theta)] = 1;
          v[categorical_rng(theta)] = 2;
          return v[categorical_rng(theta) + 1];
        }
      }
      model {}
    |}

let%test_unit "Reassigning i replaces its writer and preserves the writer of j"
    =
  let source =
    {|model {
        int i;
        int j;
        i = 0;
        j = 1;
        i = j;
      }|}
  in
  let statements =
    log_prob_build_dep_info_map (Test_utils.mir_of_string source) in
  let _, assignment = Test_utils.statement_on_line statements ~line_of 6 in
  let writers definitions =
    Set.Poly.filter_map definitions ~f:(fun (location, writer) ->
        Option.map writer ~f:(fun id ->
            ( location.Analysis_and_optimization.Dependence.variable
            , line_of (snd (LabelMap.find id statements)) )))
    |> Set.Poly.to_list in
  assert (writers assignment.reaching_defn_entry = [("i", 4); ("j", 5)]);
  assert (writers assignment.reaching_defn_exit = [("i", 6); ("j", 5)])
