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

let inner_model_block (mir : Program.Typed.t) =
  let blocks =
    match mir.log_prob with
    | [{pattern= Block statements; _}] ->
        List.filter statements ~f:(function
          | Stmt.{pattern= Block _; _} -> true
          | _ -> false)
    | _ -> [] in
  match blocks with
  | [block] -> block
  | _ -> failwith "Expected one nested block in the model"

let print_read_writers ?(block = `Model) ~variable ~read_line source =
  let source = String.trim source in
  let mir = Test_utils.mir_of_string source in
  let statements =
    match block with
    | `Model -> log_prob_build_dep_info_map mir
    | `Inner_model_block -> build_dep_info_map mir (inner_model_block mir)
    | `Function name ->
        build_dep_info_map mir (Test_utils.function_body_exn mir name) in
  let _, (_, info) =
    Test_utils.statement_on_line statements ~line_of read_line in
  let describe = Test_utils.describe_line source in
  let reads =
    List.filter info.accesses.reads ~f:(fun read ->
        String.equal read.Analysis_and_optimization.Dependence.variable variable)
  in
  match reads with
  | [read] ->
      Fmt.pr "%s@." (describe read_line);
      reaching_defn_lookup info.reaching_defn_entry read
      |> Set.Poly.to_list
      |> List.map ~f:(fun id -> line_of (snd (LabelMap.find id statements)))
      |> List.sort ~cmp:Int.compare |> List.map ~f:describe
      |> Test_utils.print_related ("possible writers of " ^ variable)
  | _ ->
      Fmt.failwith "Expected one read of %s on %s, found %d" variable
        (describe read_line) (List.length reads)

let%expect_test "The for header supplies j to print(j)" =
  print_read_writers ~variable:"j" ~read_line:3
    {|
      model {
        for (j in 1:10) {
          print(j);
        }
      }
    |};
  [%expect
    {|
    line 3: print(j);
      possible writers of j:
        line 2: for (j in 1:10) {
    |}]

let%expect_test "A continue can carry x = 1 past the later write of x = 2" =
  print_read_writers ~variable:"x" ~read_line:4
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
    |};
  [%expect
    {|
    line 4: print(x);
      possible writers of x:
        line 2: int x = 0;
        line 5: x = 1;
        line 7: x = 2;
    |}]

let%expect_test
    "Random subscripts: the return can read the initial vector or either \
     element write" =
  print_read_writers ~block:(`Function "pick_rng") ~variable:"v" ~read_line:7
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
    |};
  [%expect
    {|
    line 7: return v[categorical_rng(theta) + 1];
      possible writers of v:
        line 4: v = rep_vector(0, num_elements(theta) + 1);
        line 5: v[categorical_rng(theta)] = 1;
        line 6: v[categorical_rng(theta)] = 2;
    |}]

(* Declaring k counts as a write, so both tests declare it outside the block
   passed to the analysis. *)
let%expect_test "A second write to v[k] replaces the first when k stays fixed" =
  print_read_writers ~block:`Inner_model_block ~variable:"v" ~read_line:7
    {|
      model {
        int k = 1;
        {
          array[2] int v = {0, 0};
          v[k] = 1;
          v[k] = 2;
          print(v);
        }
      }
    |};
  [%expect
    {|
    line 7: print(v);
      possible writers of v:
        line 4: array[2] int v = {0, 0};
        line 6: v[k] = 2;
    |}]

let%expect_test
    "Reassigning the index keeps both element writes as possible writers" =
  print_read_writers ~block:`Inner_model_block ~variable:"v" ~read_line:8
    {|
      model {
        int k = 1;
        {
          array[2] int v = {0, 0};
          v[k] = 1;
          k = 2;
          v[k] = 2;
          print(v);
        }
      }
    |};
  [%expect
    {|
    line 8: print(v);
      possible writers of v:
        line 4: array[2] int v = {0, 0};
        line 5: v[k] = 1;
        line 7: v[k] = 2;
    |}]

let print_writers_at_assignment ~line source =
  let source = String.trim source in
  let statements =
    log_prob_build_dep_info_map (Test_utils.mir_of_string source) in
  let _, (_, assignment) =
    Test_utils.statement_on_line statements ~line_of line in
  let describe = Test_utils.describe_line source in
  let print_writers heading definitions =
    Set.Poly.to_list definitions
    |> List.filter_map ~f:(fun (location, writer) ->
        Option.map writer ~f:(fun id ->
            Fmt.str "%s from %s"
              location.Analysis_and_optimization.Dependence.variable
              (describe (line_of (snd (LabelMap.find id statements))))))
    |> Test_utils.print_related heading in
  Fmt.pr "%s@." (describe line);
  print_writers "writers at entry" assignment.reaching_defn_entry;
  print_writers "writers at exit" assignment.reaching_defn_exit

let%expect_test
    "Reassigning i replaces its writer and preserves the writer of j" =
  print_writers_at_assignment ~line:6
    {|
      model {
        int i;
        int j;
        i = 0;
        j = 1;
        i = j;
      }
    |};
  [%expect
    {|
    line 6: i = j;
      writers at entry:
        i from line 4: i = 0;
        j from line 5: j = 1;
      writers at exit:
        i from line 6: i = j;
        j from line 5: j = 1;
    |}]
