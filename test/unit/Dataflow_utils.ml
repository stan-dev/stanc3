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
      ((1 ()) (2 ()) (3 ()) (4 ()) (5 ()) (6 (5)) (7 (5)) (8 (5)) (9 (5 13))
       (10 (9)) (11 (9)) (12 (11)) (13 (11)) (14 (9)) (15 (14)) (16 (14))
       (17 (9 16)) (18 (16 17)) (19 (16 17)) (20 (16 17)) (21 (16 17))
       (22 (9 16 19)))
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
  [%expect {|
      ((1 ()) (2 ()) (3 ()) (4 ()) (5 (4)) (6 ()))
    |}]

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
  [%expect
    {|
      ((1 ()) (2 ()) (3 ()) (4 ()) (5 (4)) (6 (4)) (7 (4 6)))
    |}]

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
  [%expect
    {|
      ((1 ()) (2 ()) (3 ()) (4 (6)) (5 (4)) (6 (4)) (7 (4)) (8 ()))
    |}]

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

let control_statement_map ~block source =
  let mir = Test_utils.mir_of_string source in
  let body =
    match block with
    | `Model -> Stmt.{meta= Location_span.empty; pattern= SList mir.log_prob}
    | `Function name -> Test_utils.function_body_exn mir name in
  build_statement_map
    (fun Stmt.{pattern; _} -> pattern)
    (fun Stmt.{meta; _} -> meta)
    body

let source_line loc = loc.Location_span.begin_loc.line_num

let%expect_test
    "enclosing_loop_ids includes the loop header itself and excludes \
     intervening ifs" =
  let source =
    {|model {
        for (i in 1:2) {
          int j = i;
          while (j > 0) {
            if (i == j)
              print(j);
            j -= 1;
          }
          print(i);
        }
        print("done");
      }|}
  in
  let statements = control_statement_map ~block:`Model source in
  let controls = build_controls statements in
  let lines = String.split_lines source |> Array.of_list in
  LabelMap.iter statements ~f:(fun ~key:id ~data:(stmt, loc) ->
      match stmt with
      | Stmt.Pattern.For _ | While _ | NRFunApp (CompilerInternal FnPrint, _) ->
          let line = source_line loc in
          let loops = enclosing_loop_ids id stmt (LabelMap.find id controls) in
          let loop_lines =
            List.map loops ~f:(fun id ->
                source_line (snd (LabelMap.find id statements))) in
          Fmt.pr "line %d: %s -> loop lines [%a]@." line
            (String.trim lines.(line - 1))
            (Fmt.list ~sep:(Fmt.any ", ") Fmt.int)
            loop_lines
      | _ -> ());
  [%expect
    {|
    line 2: for (i in 1:2) { -> loop lines [2]
    line 4: while (j > 0) { -> loop lines [2, 4]
    line 6: print(j); -> loop lines [2, 4]
    line 9: print(i); -> loop lines [2]
    line 11: print("done"); -> loop lines []
    |}]

let check_control_parents ~block ~expected_parents_by_line source =
  let source = String.trim source in
  let lines = String.split_lines source |> Array.of_list in
  let statements = control_statement_map ~block source in
  let controls = build_controls statements in
  List.iter expected_parents_by_line ~f:(fun (line, expected) ->
      let id, _ =
        Test_utils.statement_on_line statements ~line_of:source_line line in
      let actual =
        control_parent_ids (LabelMap.find id controls)
        |> Set.Poly.to_list
        |> List.map ~f:(fun parent ->
            let _, loc = LabelMap.find parent statements in
            loc.begin_loc.line_num)
        |> List.sort ~cmp:Int.compare in
      if actual <> expected then
        let pp = Fmt.list ~sep:(Fmt.any ", ") Fmt.int in
        Fmt.failwith "Control parents of line %d (%s): expected [%a], got [%a]"
          line
          (String.trim lines.(line - 1))
          pp expected pp actual)

let%test_unit "control_parent_ids: a continue can skip print(i)" =
  check_control_parents ~block:`Model
    ~expected_parents_by_line:[(7, [3; 5]); (9, [5; 8]); (12, [])]
    {|data { int N; int skip; int show; }
      model {
        for (i in 1:N) {
          if (skip) {
            continue;
          }
          print(i);
          if (show) {
            print(-i);
          }
        }
        print("after loop");
      }|}

let%test_unit "control_parent_ids: a parameter can cause seen = 1 to be skipped"
    =
  check_control_parents ~block:`Model
    ~expected_parents_by_line:[(6, [5]); (8, [4; 6])]
    {|parameters { real a; }
      model {
        int seen = 0;
        for (i in 1:2) {
          if (a > 0) {
            continue;
          }
          seen = 1;
        }
        if (seen) target += 1;
      }|}

let%test_unit "control_parent_ids: either earlier return can skip the print" =
  check_control_parents ~block:(`Function "f")
    ~expected_parents_by_line:[(6, [4]); (10, [4; 8])]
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

let enclosing_and_jump_lines source =
  let statements = control_statement_map ~block:`Model source in
  let controls = build_controls statements in
  let line_of id = source_line (snd (LabelMap.find id statements)) in
  fun line ->
    let id, _ =
      Test_utils.statement_on_line statements ~line_of:source_line line in
    let actual = LabelMap.find id controls in
    let parents =
      List.map actual.enclosing ~f:(fun {id; side} -> (line_of id, side)) in
    let jump_lines =
      Set.Poly.to_list actual.jump_ids
      |> List.map ~f:line_of |> List.sort ~cmp:Int.compare in
    (parents, jump_lines)

let%test_unit "build_controls records a continue before either arm of an if" =
  let controls_at =
    enclosing_and_jump_lines
      {|data { int skip; }
      model {
        for (i in 1:2) {
          if (skip)
            continue;
          if (i == 1)
            print("first");
          else
            print("second");
        }
        print("after loop");
      }|}
  in
  assert (controls_at 7 = ([(3, None); (6, Some Then)], [5]));
  assert (controls_at 9 = ([(3, None); (6, Some Else)], [5]));
  assert (controls_at 11 = ([], []))

let%test_unit "Controls: break can prevent the loop header from running again" =
  check_control_parents ~block:`Model
    ~expected_parents_by_line:[(3, [4]); (5, [3]); (7, [])]
    {|data { int stop; }
      model {
        for (n in 1:3) {
          if (stop) break;
          print("after break");
        }
        print("after loop");
      }|}

let%test_unit
    "Controls: an outer continue remains visible inside nested controls" =
  let controls_at =
    enclosing_and_jump_lines
      {|data { int skip; int choose_then; }
      model {
        for (n in 1:3) {
          if (skip) continue;
          int remaining = 2;
          while (remaining > 0) {
            if (choose_then)
              print("then");
            else
              print("else");
            remaining -= 1;
          }
          print("after while");
        }
      }|}
  in
  assert (controls_at 3 = ([], []));
  assert (controls_at 6 = ([(3, None)], [4]));
  assert (controls_at 8 = ([(3, None); (6, None); (7, Some Then)], [4]));
  assert (controls_at 10 = ([(3, None); (6, None); (7, Some Else)], [4]));
  assert (controls_at 13 = ([(3, None)], [4]))
