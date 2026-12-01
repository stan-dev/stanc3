open Middle
open Analysis_and_optimization.Dataflow_utils
open Std
open Std.Sexp_conv
open Analysis_and_optimization.Dataflow_types

(***********************************)
(* Tests                           *)
(***********************************)

let%expect_test "Loop test" =
  let mir =
    Test_utils.mir_of_string
      {|
      model {
        for (i in 1:2)
          print(3 + 4);
      }
      |}
  in
  let block = Stmt.Pattern.Block mir.log_prob in
  let statement_map =
    Stmt.(
      build_statement_map
        (fun {pattern; _} -> pattern)
        (fun {meta; _} -> meta)
        {meta= Location_span.empty; pattern= block}) in
  let exits, preds = build_predecessor_graph statement_map in
  print_s
    [%sexp
      (statement_map
        : ((Expr.Typed.t, label) Stmt.Pattern.t * Location_span.t) LabelMap.t)];
  print_s [%sexp (exits : label Set.Poly.t)];
  print_s [%sexp (preds : label Set.Poly.t LabelMap.t)];
  [%expect
    {|
      ((1
        ((Block (2))
         ((begin_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ())))
          (end_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ()))))))
       (2
        ((Block (3))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 4) (col_num 23) (byte_num 61)
            (included_from ()))))))
       (3
        ((For (loopvar i)
          (lower
           ((pattern (Lit Int 1))
            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          (upper
           ((pattern (Lit Int 2))
            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          (body 4))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 4) (col_num 23) (byte_num 61)
            (included_from ()))))))
       (4
        ((Block (5))
         ((begin_loc
           ((filename string) (line_num 4) (col_num 10) (byte_num 48)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 4) (col_num 23) (byte_num 61)
            (included_from ()))))))
       (5
        ((NRFunApp (CompilerInternal FnPrint)
          (((pattern
             (FunApp (Operator Plus)
              (((pattern (Lit Int 3))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern (Lit Int 4))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
         ((begin_loc
           ((filename string) (line_num 4) (col_num 10) (byte_num 48)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 4) (col_num 23) (byte_num 61)
            (included_from ())))))))
      (1)
      ((1 (2)) (2 (3)) (3 (4)) (4 (5)) (5 (3)))
    |}]

let%expect_test "Loop passthrough" =
  let mir =
    Test_utils.mir_of_string
      {|
        model {
          if (1) {
            if (1) {
              for (j in 1:2) {
                print("Badger", j);
              }
            } else {
              for (j in 2:1) {
                print("Badger", j);
              }
            }
          } else {
            if (1) {
              while (1) {
                print("Badger");
              }
            } else {
              while (0) {
                print("Badger");
              }
            }
          }
        }
      |}
  in
  let block = Stmt.Pattern.Block mir.log_prob in
  let statement_map =
    Stmt.(
      build_statement_map
        (fun {pattern; _} -> pattern)
        (fun {meta; _} -> meta)
        {meta= Location_span.empty; pattern= block}) in
  let exits, _ = build_predecessor_graph statement_map in
  print_s [%sexp (exits : label Set.Poly.t)];
  [%expect {|
      (1)
    |}]

let example1_program =
  let mir =
    Test_utils.mir_of_string
      {|
        model
        {                                // 1
          int i                          // 2: 3
              = 0;                       //    4
          if (i < 0)                     // 5
          {                              // 6
            print(i);                    // 7
          } else
          {                              // 8
            for (j in 1:10)              // 9
            {                            // 10
              if (j > 9)                 // 11
              {                          // 12
                break;                   // 13
              }
              if (j > 8 && i < -1)       // 14
              {                          // 15
                continue;                // 16
              }
              if (j > 5)                 // 17
              {                          // 18
                continue;                // 19
              } else
              {                          // 20
                print("Badger", i + j);  // 21
              }
              print("Fin");              // 22
            }
          }
        }
      |}
  in
  let block = Stmt.Pattern.Block mir.log_prob in
  Stmt.{meta= Location_span.empty; pattern= block}

let example1_statement_map =
  Stmt.(
    build_statement_map
      (fun {pattern; _} -> pattern)
      (fun {meta; _} -> meta)
      example1_program)

let%expect_test "Statement label map example" =
  print_s
    [%sexp
      (LabelMap.map example1_statement_map ~f:fst
        : (Expr.Typed.t, label) Stmt.Pattern.t LabelMap.t)];
  [%expect
    {|
      ((1 (Block (2))) (2 (Block (3 4 5)))
       (3
        (Decl (decl_adtype AutoDiffable) (decl_id i) (decl_type (Sized SInt))
         (initialize Default)))
       (4
        (Assignment ((LVariable i) ()) UInt
         ((pattern (Lit Int 0))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (5
        (IfElse
         ((pattern
           (FunApp (Operator Less)
            (((pattern (Var i))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         6 (8)))
       (6 (Block (7)))
       (7
        (NRFunApp (CompilerInternal FnPrint)
         (((pattern (Var i))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
       (8 (Block (9)))
       (9
        (For (loopvar j)
         (lower
          ((pattern (Lit Int 1))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         (upper
          ((pattern (Lit Int 10))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         (body 10)))
       (10 (Block (11 14 17 22)))
       (11
        (IfElse
         ((pattern
           (FunApp (Operator Greater)
            (((pattern (Var j))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 9))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         12 ()))
       (12 (Block (13))) (13 Break)
       (14
        (IfElse
         ((pattern
           (EAnd
            ((pattern
              (FunApp (Operator Greater)
               (((pattern (Var j))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 8))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (FunApp (Operator Less)
               (((pattern (Var i))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (FunApp (Operator PMinus)
                   (((pattern (Lit Int 1))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         15 ()))
       (15 (Block (16))) (16 Continue)
       (17
        (IfElse
         ((pattern
           (FunApp (Operator Greater)
            (((pattern (Var j))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 5))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         18 (20)))
       (18 (Block (19))) (19 Continue) (20 (Block (21)))
       (21
        (NRFunApp (CompilerInternal FnPrint)
         (((pattern (Lit Str Badger))
           (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
          ((pattern
            (FunApp (Operator Plus)
             (((pattern (Var i))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern (Var j))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
       (22
        (NRFunApp (CompilerInternal FnPrint)
         (((pattern (Lit Str Fin))
           (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))))
    |}]

let%expect_test "Predecessor graph example" =
  let exits, preds = build_predecessor_graph example1_statement_map in
  print_s
    [%sexp ((exits, preds) : label Set.Poly.t * label Set.Poly.t LabelMap.t)];
  [%expect
    {|
      ((1)
       ((1 (2)) (2 (6 8)) (3 ()) (4 (3)) (5 (4)) (6 (7)) (7 (5)) (8 (9 13))
        (9 (5 10 16 19)) (10 (22)) (11 (9)) (12 (13)) (13 (11)) (14 (11 12))
        (15 (16)) (16 (14)) (17 (14 15)) (18 (19)) (19 (17)) (20 (21)) (21 (17))
        (22 (18 20))))
    |}]

let%expect_test "Controlflow graph example" =
  let cf = build_cf_graph example1_statement_map in
  print_s [%sexp (cf : label Set.Poly.t LabelMap.t)];
  [%expect
    {|
    ((1 ()) (2 ()) (3 ()) (4 ()) (5 ()) (6 (5)) (7 (5)) (8 (5)) (9 (5 9 11))
     (10 (5 9 11)) (11 (5 9 11)) (12 (5 9 11)) (13 (5 9 11)) (14 (5 9 11))
     (15 (5 9 11 14)) (16 (5 9 11 14)) (17 (5 9 11 14)) (18 (5 9 11 14 17))
     (19 (5 9 11 14 17)) (20 (5 9 11 14 17)) (21 (5 9 11 14 17))
     (22 (5 9 11 14 17)))
    |}]

let%test "Reconstructed recursive statement" =
  let stmt =
    build_recursive_statement
      (fun pattern meta -> Stmt.{pattern; meta})
      example1_statement_map 1 in
  stmt = example1_program

let example3_program =
  let mir =
    Test_utils.mir_of_string
      {|
      model {
        while (42);
        print("exit");
      }
      |}
  in
  let blocks =
    Stmt.(
      Pattern.SList [{pattern= Block mir.log_prob; meta= Location_span.empty}])
  in
  Stmt.{meta= Location_span.empty; pattern= blocks}

let example3_statement_map =
  Stmt.(
    build_statement_map
      (fun {pattern; _} -> pattern)
      (fun {meta; _} -> meta)
      example3_program)

let%expect_test "Statement label map example 3" =
  print_s
    [%sexp
      (example3_statement_map
        : ((Expr.Typed.t, label) Stmt.Pattern.t * Location_span.t) LabelMap.t)];
  [%expect
    {|
      ((1
        ((SList (2))
         ((begin_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ())))
          (end_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ()))))))
       (2
        ((Block (3))
         ((begin_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ())))
          (end_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ()))))))
       (3
        ((Block (4 6))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 3) (col_num 19) (byte_num 34)
            (included_from ()))))))
       (4
        ((While
          ((pattern (Lit Int 42))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          5)
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 3) (col_num 19) (byte_num 34)
            (included_from ()))))))
       (5
        (Skip
         ((begin_loc
           ((filename string) (line_num 3) (col_num 18) (byte_num 33)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 3) (col_num 19) (byte_num 34)
            (included_from ()))))))
       (6
        ((NRFunApp (CompilerInternal FnPrint)
          (((pattern (Lit Str exit))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
         ((begin_loc
           ((filename string) (line_num 4) (col_num 8) (byte_num 43)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 4) (col_num 22) (byte_num 57)
            (included_from ())))))))
    |}]

let%expect_test "Controlflow graph example 3" =
  let cf = build_cf_graph example3_statement_map in
  print_s [%sexp (cf : label Set.Poly.t LabelMap.t)];
  [%expect {| ((1 ()) (2 ()) (3 ()) (4 (4)) (5 (4)) (6 ())) |}]

let%expect_test "Predecessor graph example 3" =
  (* TODO: this is still wrong. The correct answer is
   *     ((6) ((1 ()) (2 (1)) (3 (2)) (4 (3 5)) (5 (4)) (6 (5))))
   * Similarly for for-loops.
   *)
  let exits, preds = build_predecessor_graph example3_statement_map in
  print_s
    [%sexp ((exits, preds) : label Set.Poly.t * label Set.Poly.t LabelMap.t)];
  [%expect
    {|
      ((2) ((1 ()) (2 (3)) (3 (6)) (4 (1 5)) (5 (4)) (6 (4))))
    |}]

let example4_program =
  let mir =
    Test_utils.mir_of_string
      {|
      model {
        for (i in 1:6) {
          continue;
          ;
        }
      }
      |}
  in
  let blocks =
    Stmt.(
      Pattern.SList [{pattern= Block mir.log_prob; meta= Location_span.empty}])
  in
  Stmt.{meta= Location_span.empty; pattern= blocks}

let example4_statement_map =
  Stmt.(
    build_statement_map
      (fun {pattern; _} -> pattern)
      (fun {meta; _} -> meta)
      example4_program)

let%expect_test "Statement label map example 4" =
  print_s
    [%sexp
      (example4_statement_map
        : ((Expr.Typed.t, label) Stmt.Pattern.t * Location_span.t) LabelMap.t)];
  [%expect
    {|
      ((1
        ((SList (2))
         ((begin_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ())))
          (end_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ()))))))
       (2
        ((Block (3))
         ((begin_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ())))
          (end_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ()))))))
       (3
        ((Block (4))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 6) (col_num 9) (byte_num 81)
            (included_from ()))))))
       (4
        ((For (loopvar i)
          (lower
           ((pattern (Lit Int 1))
            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          (upper
           ((pattern (Lit Int 6))
            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          (body 5))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 6) (col_num 9) (byte_num 81)
            (included_from ()))))))
       (5
        ((Block (6 7))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 23) (byte_num 38)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 6) (col_num 9) (byte_num 81)
            (included_from ()))))))
       (6
        (Continue
         ((begin_loc
           ((filename string) (line_num 4) (col_num 10) (byte_num 50)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 4) (col_num 19) (byte_num 59)
            (included_from ()))))))
       (7
        (Skip
         ((begin_loc
           ((filename string) (line_num 5) (col_num 10) (byte_num 70)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 5) (col_num 11) (byte_num 71)
            (included_from ())))))))
    |}]

let%expect_test "Controlflow graph example 4" =
  let cf = build_cf_graph example4_statement_map in
  print_s [%sexp (cf : label Set.Poly.t LabelMap.t)];
  [%expect {| ((1 ()) (2 ()) (3 ()) (4 (4)) (5 (4)) (6 (4)) (7 ())) |}]

let%expect_test "Predecessor graph example 4" =
  let exits, preds = build_predecessor_graph example4_statement_map in
  (* TODO: this is still wrong. The correct answer is
   * ( (7) ( (1 ()) (2 (1)) (3 (2)) (4 (3 6)) (5 (4)) (6 (5)) (7 ()) ) )
   * or a very conservative approximation
   * ( (7) ( (1 ()) (2 (1)) (3 (2)) (4 (3 6 7)) (5 (4)) (6 (5)) (7 (6)) ) )
   *)
  print_s
    [%sexp ((exits, preds) : label Set.Poly.t * label Set.Poly.t LabelMap.t)];
  [%expect
    {|
      ((2) ((1 ()) (2 (3)) (3 (4)) (4 (1 5 6)) (5 (7)) (6 (4)) (7 (6))))
    |}]

let example5_program =
  let mir =
    Test_utils.mir_of_string
      {|
      model {
        for (i in 1:6) {
          break;
          ;
        }
        ;
      }
      |}
  in
  let blocks =
    Stmt.(
      Pattern.SList [{pattern= Block mir.log_prob; meta= Location_span.empty}])
  in
  Stmt.{meta= Location_span.empty; pattern= blocks}

let example5_statement_map =
  Stmt.(
    build_statement_map
      (fun {pattern; _} -> pattern)
      (fun {meta; _} -> meta)
      example5_program)

let%expect_test "Statement label map example 5" =
  print_s
    [%sexp
      (example5_statement_map
        : ((Expr.Typed.t, label) Stmt.Pattern.t * Location_span.t) LabelMap.t)];
  [%expect
    {|
      ((1
        ((SList (2))
         ((begin_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ())))
          (end_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ()))))))
       (2
        ((Block (3))
         ((begin_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ())))
          (end_loc
           ((filename "") (line_num -1) (col_num -1) (byte_num -1)
            (included_from ()))))))
       (3
        ((Block (4 8))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 6) (col_num 9) (byte_num 78)
            (included_from ()))))))
       (4
        ((For (loopvar i)
          (lower
           ((pattern (Lit Int 1))
            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          (upper
           ((pattern (Lit Int 6))
            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          (body 5))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 8) (byte_num 23)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 6) (col_num 9) (byte_num 78)
            (included_from ()))))))
       (5
        ((Block (6 7))
         ((begin_loc
           ((filename string) (line_num 3) (col_num 23) (byte_num 38)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 6) (col_num 9) (byte_num 78)
            (included_from ()))))))
       (6
        (Break
         ((begin_loc
           ((filename string) (line_num 4) (col_num 10) (byte_num 50)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 4) (col_num 16) (byte_num 56)
            (included_from ()))))))
       (7
        (Skip
         ((begin_loc
           ((filename string) (line_num 5) (col_num 10) (byte_num 67)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 5) (col_num 11) (byte_num 68)
            (included_from ()))))))
       (8
        (Skip
         ((begin_loc
           ((filename string) (line_num 7) (col_num 8) (byte_num 87)
            (included_from ())))
          (end_loc
           ((filename string) (line_num 7) (col_num 9) (byte_num 88)
            (included_from ())))))))
    |}]

let%expect_test "Controlflow graph example 5" =
  let cf = build_cf_graph example5_statement_map in
  print_s [%sexp (cf : label Set.Poly.t LabelMap.t)];
  [%expect {| ((1 ()) (2 ()) (3 ()) (4 ()) (5 (4)) (6 (4)) (7 ()) (8 ())) |}]

let%expect_test "Predecessor graph example 5" =
  let exits, preds = build_predecessor_graph example5_statement_map in
  (* TODO: this is still very very conservative (e.g. I'd hope for (8) ((1 ()))
     (2 (1)) (3 (2)) (4 (3)) (5 (4)) (6 (5)) (7 ()) (8 (6)) but maybe that's too
     much to ask for ) *)
  print_s
    [%sexp ((exits, preds) : label Set.Poly.t * label Set.Poly.t LabelMap.t)];
  [%expect
    {|
      ((2) ((1 ()) (2 (3)) (3 (8)) (4 (1 5)) (5 (7)) (6 (4)) (7 (6)) (8 (4 6))))
    |}]

let print_labels statements i line =
  let labels =
    List.filter_map statements ~f:(fun (label, (stmt, line_num)) ->
        match stmt with
        | Stmt.Pattern.Block _ | SList _ -> None
        | _ -> Option.some_if (line_num = i + 1) (Int.to_string label)) in
  match labels with
  | [] -> print_endline line
  | _ -> Fmt.pr "%s // label: %s@." line (String.concat ~sep:", " labels)

let label_statements statements =
  let block = Stmt.{pattern= Block statements; meta= Location_span.empty} in
  build_statement_map
    (fun s -> s.Stmt.pattern)
    (fun s -> s.Stmt.meta.Location_span.begin_loc.line_num)
    block

let get_controls_and_statements source =
  let mir = Test_utils.mir_of_string source in
  let statement_map = label_statements mir.log_prob in
  let controls = build_controls statement_map in
  let statements = LabelMap.bindings statement_map in
  (controls, statements, statement_map)

let%expect_test
    "enclosing_loop_ids includes the loop header itself and excludes \
     intervening ifs" =
  let source =
    {|model {
  for (i in 1:2) {
    int j = i;
    while (j > 0) {
      if (i == j) {
        print(j);
      }
      j -= 1;
    }
    print(i);
  }
  print("done");
}|}
  in
  let controls, statements, statement_map = get_controls_and_statements source in
  List.iteri (String.split_lines source) ~f:(print_labels statements);
  [%expect
    {|
    model {
      for (i in 1:2) { // label: 3
        int j = i; // label: 5, 6
        while (j > 0) { // label: 7
          if (i == j) { // label: 9
            print(j); // label: 11
          }
          j -= 1; // label: 12
        }
        print(i); // label: 13
      }
      print("done"); // label: 14
    }
    |}];
  let loops =
    LabelMap.mapi statement_map ~f:(fun id (stmt, _) ->
        enclosing_loop_ids id stmt (LabelMap.find id controls)) in
  assert (LabelMap.find 3 loops = [3]);
  assert (LabelMap.find 7 loops = [3; 7]);
  assert (LabelMap.find 11 loops = [3; 7]);
  assert (LabelMap.find 13 loops = [3]);
  assert (LabelMap.find 14 loops = [])

let%expect_test
    "get_control_dependencies: skip guards both loop prints and show also \
     guards print(-i)" =
  let source =
    {|data {
  int skip;
  int show;
}
model {
  for (i in 1:2) {
    if (skip) {
      continue;
    }
    print(i);
    if (show) {
      print(-i);
    }
  }
  print("done");
}|}
  in
  let controls, statements, statement_map = get_controls_and_statements source in
  List.iteri (String.split_lines source) ~f:(print_labels statements);
  [%expect
    {|
    data {
      int skip;
      int show;
    }
    model {
      for (i in 1:2) { // label: 3
        if (skip) { // label: 5
          continue; // label: 7
        }
        print(i); // label: 8
        if (show) { // label: 9
          print(-i); // label: 11
        }
      }
      print("done"); // label: 12
    }
    |}];
  let print_i_controls =
    Set.Poly.to_list (get_control_dependencies controls 8) in
  let print_neg_i_controls =
    Set.Poly.to_list (get_control_dependencies controls 11) in
  let print_done_controls =
    Set.Poly.to_list (get_control_dependencies controls 12) in
  assert (print_i_controls = [3; 5]);
  assert (print_neg_i_controls = [3; 5; 9]);
  assert (print_done_controls = [])

let%expect_test
    "get_control_dependencies: the loop and if (a > 0) control both continue \
     and seen = 1" =
  let source =
    {|parameters {
  real a;
}
model {
  int seen = 0;
  for (i in 1:2) {
    if (a > 0) {
      continue;
    }
    seen = 1;
  }
  if (seen) {
    target += 1;
  }
}|}
  in
  let controls, statements, statement_map = get_controls_and_statements source in
  List.iteri (String.split_lines source) ~f:(print_labels statements);
  [%expect
    {|
    parameters {
      real a; // label: 2
    }
    model {
      int seen = 0; // label: 4, 5
      for (i in 1:2) { // label: 6
        if (a > 0) { // label: 8
          continue; // label: 10
        }
        seen = 1; // label: 11
      }
      if (seen) { // label: 12
        target += 1; // label: 14
      }
    }
    |}];
  let continue_controls =
    Set.Poly.to_list (get_control_dependencies controls 10) in
  let assignment_controls =
    Set.Poly.to_list (get_control_dependencies controls 11) in
  assert (continue_controls = [6; 8]);
  assert (assignment_controls = [6; 8])

let%expect_test
    "get_control_dependencies: the second print depends on both return \
     conditions" =
  let source =
    {|functions {
  int f(int x) {
    if (x < 0) {
      return -1;
    }
    print("nonnegative");
    if (x > 0) {
      return 1;
    }
    print(x);
    return 0;
  }
}
model {}|}
  in
  let mir = Test_utils.mir_of_string source in
  let body = Test_utils.function_body_exn mir "f" in
  let statement_map = label_statements [body] in
  let controls = build_controls statement_map in
  let statements = LabelMap.bindings statement_map in
  List.iteri (String.split_lines source) ~f:(print_labels statements);
  [%expect
    {|
    functions {
      int f(int x) {
        if (x < 0) { // label: 3
          return -1; // label: 5
        }
        print("nonnegative"); // label: 6
        if (x > 0) { // label: 7
          return 1; // label: 9
        }
        print(x); // label: 10
        return 0; // label: 11
      }
    }
    model {}
    |}];
  let print_nonnegative_controls =
    Set.Poly.to_list (get_control_dependencies controls 6) in
  let print_x_controls =
    Set.Poly.to_list (get_control_dependencies controls 10) in
  assert (print_nonnegative_controls = [3]);
  assert (print_x_controls = [3; 7])

let%expect_test "build_controls records a continue before either arm of an if" =
  let source =
    {|data {
  int skip;
}
model {
  for (i in 1:2) {
    if (skip) {
      continue;
    }
    if (i == 1) {
      print("first");
    } else {
      print("second");
    }
  }
  print("after loop");
}|}
  in
  let controls, statements, statement_map = get_controls_and_statements source in
  List.iteri (String.split_lines source) ~f:(print_labels statements);
  [%expect
    {|
    data {
      int skip;
    }
    model {
      for (i in 1:2) { // label: 3
        if (skip) { // label: 5
          continue; // label: 7
        }
        if (i == 1) { // label: 8
          print("first"); // label: 10
        } else {
          print("second"); // label: 12
        }
      }
      print("after loop"); // label: 13
    }
    |}];
  let first = LabelMap.find 10 controls in
  let second = LabelMap.find 12 controls in
  let after_loop = LabelMap.find 13 controls in
  assert (first.enclosing = [{id= 3; side= None}; {id= 8; side= Some Then}]);
  assert (Set.Poly.to_list first.jump_ids = [7]);
  assert (second.enclosing = [{id= 3; side= None}; {id= 8; side= Some Else}]);
  assert (Set.Poly.to_list second.jump_ids = [7]);
  assert (after_loop.enclosing = []);
  assert (Set.Poly.is_empty after_loop.jump_ids)

let%expect_test
    "get_control_dependencies: breaking skips the print and the next iteration"
    =
  let source =
    {|data {
  int stop;
}
model {
  for (i in 1:3) {
    if (stop) {
      break;
    }
    print(i);
  }
  print("done");
}|}
  in
  let controls, statements, statement_map = get_controls_and_statements source in
  List.iteri (String.split_lines source) ~f:(print_labels statements);
  [%expect
    {|
    data {
      int stop;
    }
    model {
      for (i in 1:3) { // label: 3
        if (stop) { // label: 5
          break; // label: 7
        }
        print(i); // label: 8
      }
      print("done"); // label: 9
    }
    |}];
  let loop_header_controls =
    Set.Poly.to_list (get_control_dependencies controls 3) in
  let print_i_controls =
    Set.Poly.to_list (get_control_dependencies controls 8) in
  let print_done_controls =
    Set.Poly.to_list (get_control_dependencies controls 9) in
  assert (loop_header_controls = [3; 5]);
  assert (print_i_controls = [3; 5]);
  assert (print_done_controls = [])

let%expect_test
    "build_controls: an outer continue remains visible inside nested controls" =
  let source =
    {|data {
  int skip;
  int choose_then;
}
model {
  for (n in 1:3) {
    if (skip) {
      continue;
    }
    int remaining = 2;
    while (remaining > 0) {
      if (choose_then) {
        print("then");
      } else {
        print("else");
      }
      remaining -= 1;
    }
    print("after while");
  }
}|}
  in
  let controls, statements, statement_map = get_controls_and_statements source in
  List.iteri (String.split_lines source) ~f:(print_labels statements);
  [%expect
    {|
    data {
      int skip;
      int choose_then;
    }
    model {
      for (n in 1:3) { // label: 3
        if (skip) { // label: 5
          continue; // label: 7
        }
        int remaining = 2; // label: 8, 9
        while (remaining > 0) { // label: 10
          if (choose_then) { // label: 12
            print("then"); // label: 14
          } else {
            print("else"); // label: 16
          }
          remaining -= 1; // label: 17
        }
        print("after while"); // label: 18
      }
    }
    |}];
  let for_header = LabelMap.find 3 controls in
  let while_header = LabelMap.find 10 controls in
  let then_print = LabelMap.find 14 controls in
  let else_print = LabelMap.find 16 controls in
  let after_while = LabelMap.find 18 controls in
  let outer_loop = {id= 3; side= None} and inner_loop = {id= 10; side= None} in
  assert (for_header.enclosing = []);
  assert (Set.Poly.is_empty for_header.jump_ids);
  assert (while_header.enclosing = [outer_loop]);
  assert (Set.Poly.to_list while_header.jump_ids = [7]);
  assert (
    then_print.enclosing = [outer_loop; inner_loop; {id= 12; side= Some Then}]);
  assert (Set.Poly.to_list then_print.jump_ids = [7]);
  assert (
    else_print.enclosing = [outer_loop; inner_loop; {id= 12; side= Some Else}]);
  assert (Set.Poly.to_list else_print.jump_ids = [7]);
  assert (after_while.enclosing = [outer_loop]);
  assert (Set.Poly.to_list after_while.jump_ids = [7])
