open Std
open Std.Sexp_conv
open Analysis_and_optimization.Optimize
open Middle
open Common
open Analysis_and_optimization.Mir_utils
open Analysis_and_optimization.Dataflow_types

let reset_and_mir_of_string s =
  Gensym.reset_danger_use_cautiously ();
  Test_utils.mir_of_string s

(** Compile through the stanc driver with [overrides] applied to O0, the same as
    running [stanc -f<pass> -fno-<pass> ...] on the program. *)
let reset_and_mir_with_overrides optimization_overrides s =
  Gensym.reset_danger_use_cautiously ();
  let debug_settings =
    {Driver.Flags.default.debug_settings with optimization_overrides} in
  Test_utils.compile_mir s {Driver.Flags.default with debug_settings}

(** Compile through the stanc driver with only [passes] enabled, the same as
    running [stanc -f<pass> ...] on the program. *)
let reset_and_mir_with_passes passes =
  reset_and_mir_with_overrides
    (List.filter_map
       ~f:(fun pass -> List.assoc_opt pass optimization_flags)
       passes)

let print_log_prob (mir : Program.Typed.t) =
  Fmt.str "@[<v>%a@]" Fmt.(list ~sep:cut Stmt.Located.pp) mir.log_prob
  |> print_endline

let%expect_test "only the requested passes run" =
  reset_and_mir_with_passes ["inlining"]
    {|
      functions {
        real add_one(real x) { return x + 1; }
      }
      model {
        real unused = 5;
        target += add_one(2.0);
      }
      |}
  |> print_log_prob;
  [%expect
    {|
    {
      real unused;
      unused = promote(5, real, var);
      data real inline_add_one_return3__;
      {
        inline_add_one_return3__ = (2.0 + promote(1, real, data));
      }
      target += inline_add_one_return3__;
    }
    |}]

let%expect_test "an empty if still calls a guard that can reject" =
  reset_and_mir_with_passes
    ["vectorize-loops"; "partial-evaluation"]
    {|
      functions {
        int check_flag(int flag) {
          if (flag) reject("invalid flag");
          return flag;
        }
      }
      model {
        array[2] int flags = {0, 1};
        for (i in 1:3) {
          flags[1] = 1;
          if (check_flag(flags[2])) {}
        }
        target += flags[1];
      }
    |}
  |> print_log_prob;
  [%expect
    {|
    {
      data array[int, 2] flags;
      flags = FnMakeArray__(0, 1);
      for(i in 1:3) {
        flags[1] = 1;
        if(check_flag(flags[2])) {

        }
      }
      target += flags[1];
    }
    |}]

let%expect_test "an empty if still checks the index in its guard" =
  reset_and_mir_with_passes ["vectorize-loops"]
    {|
      data {
        array[2] int flags;
        int k;
      }
      model {
        int ran = 0;
        for (i in 1:3) {
          ran = 1;
          if (flags[k]) {}
        }
        target += ran;
      }
    |}
  |> print_log_prob;
  [%expect
    {|
    {
      data int ran;
      ran = 0;
      for(i in 1:3) {
        ran = 1;
        if(flags[k]) {

        }
      }
      target += ran;
    }
    |}]

let%expect_test "a guard that prints runs once per iteration" =
  reset_and_mir_with_passes ["vectorize-loops"]
    {|
      functions {
        int show(int value) {
          print(value);
          return value;
        }
      }
      data {
        vector[3] x;
      }
      model {
        for (i in 1:3) {
          if (show(1)) {
            target += x[i];
          }
        }
      }
    |}
  |> print_log_prob;
  [%expect
    {|
    {
      for(i in 1:3) {
        if(show(1)) {
          target += x[i];
        }
      }
    }
    |}]

let%expect_test "only the assignment without a print moves before the loop" =
  reset_and_mir_with_passes ["vectorize-loops"]
    {|
      functions {
        int show(int value) {
          print(value);
          return value;
        }
      }
      model {
        array[2] int flags;
        for (i in 1:3) {
          flags[1] = show(5);
          flags[2] = 1;
        }
        target += sum(flags);
      }
    |}
  |> print_log_prob;
  [%expect
    {|
    {
      data array[int, 2] flags;
      for(i in 1:3) {
        flags[1] = show(5);
        flags[2] = 1;
      }
      target += sum(flags);
    }
    |}]

let%expect_test "a loop bound that prints stays in the loop header" =
  reset_and_mir_with_passes ["vectorize-loops"]
    {|
      functions {
        int show(int value) {
          print(value);
          return value;
        }
      }
      model {
        for (i in 1:show(3)) {
          target += 2.0;
        }
      }
    |}
  |> print_log_prob;
  [%expect
    {|
    {
      for(i in 1:show(3)) {
        target += 2.0;
      }
    }
    |}]

let%expect_test "only the invariant assignment before the break is hoisted" =
  reset_and_mir_with_passes ["vectorize-loops"]
    {|
      data {
        int N;
        vector[N] x;
      }
      model {
        int ran = 0;
        int finished = 0;
        vector[N] y;
        for (i in 1:N) {
          ran = 1;
          y[i] = x[i];
          target += 2.0;
          if (i == 2) {
            break;
          }
          finished = 1;
        }
      }
    |}
  |> print_log_prob;
  [%expect
    {|
    {
      data int ran;
      ran = 0;
      data int finished;
      finished = 0;
      FnValidateSize__("y", "N", N);
      vector[N] y;
      for(i in 1:N) {
        ran = 1;
        y[i] = promote(x[i], real, var);
        target += 2.0;
        if((i == 2)) {
          break;
        }
        finished = 1;
      }
    }
    |}]

let%expect_test "map_rec_stmt_loc" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print(24);
        if (13) {
          print(244);
          if (24) {
            print(24);
          }
        }
      }
      |}
  in
  let f = function
    | Stmt.Pattern.NRFunApp (CompilerInternal FnPrint, [s]) ->
        Stmt.Pattern.NRFunApp (CompilerInternal FnPrint, [s; s])
    | x -> x in
  let mir = Program.map Fun.id (map_rec_stmt_loc f) Fun.id mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          FnPrint__(24, 24);
          if(13) {
            FnPrint__(244, 244);
            if(24) {
              FnPrint__(24, 24);
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "map_rec_state_stmt_loc" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print(24);
        if (13) {
          print(244);
          if (24) {
            print(24);
          }
        }
      }
      |}
  in
  let f i = function
    | Stmt.Pattern.NRFunApp (CompilerInternal FnPrint, [s]) ->
        Stmt.Pattern.(NRFunApp (CompilerInternal FnPrint, [s; s]), i + 1)
    | x -> (x, i) in
  let mir_stmt, num =
    (map_rec_state_stmt_loc f 0)
      Stmt.{pattern= SList mir.log_prob; meta= Location_span.empty} in
  let mir = {mir with log_prob= [mir_stmt]} in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  print_endline (Int.to_string num);
  [%expect
    {|
      log_prob {
        {
          FnPrint__(24, 24);
          if(13) {
            FnPrint__(244, 244);
            if(24) {
              FnPrint__(24, 24);
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      }



      3 |}]

let%expect_test "inline functions" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f(int x, matrix y) {
          print(x);
          print(y);
        }
        real g(int z) {
          return z^2;
        }
      }
      model {
        f(3, [[3,2],[4,6]]);
        reject(g(53));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      void f(int x, matrix y) {
        {
          FnPrint__(x);
          FnPrint__(y);
        }
      }
      real g(int z) {
        {
          return promote((z ^ 2), real, var);
        }
      }
    }



    log_prob {
      {
        data matrix[0, 0]
          inline_f_y_arg1__ = FnMakeRowVec__(FnMakeRowVec__(promote(3, real, data),
                                                            promote(2, real, data)),
                                             FnMakeRowVec__(promote(4, real, data),
                                                            promote(6, real, data)));
        {
          FnPrint__(3);
          FnPrint__(inline_f_y_arg1__);
        }
        data real inline_g_return3__;
        {
          inline_g_return3__ = (53 ^ 2);
        }
        FnReject__(inline_g_return3__);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline functions 2" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f() {
        }
        void g() {
          f();
        }
      }
      generated quantities {
        g();
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      functions {
        void f() {
          {

          }
        }
        void g() {
          {
            f();
          }
        }
      }





      generate_quantities {
        if(emit_transformed_parameters__) ; else {

        }
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
        {
          {

          }
        }
      } |}]

let%expect_test "list collapsing" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f(int x, matrix y) {
          print(x);
          print(y);
        }
        real g(int z) {
          return z^2;
        }
      }
      model {
        f(3, [[3,2],[4,6]]);
        reject(g(53));
      }
      |}
  in
  let mir = function_inlining mir in
  let mir = list_collapsing mir in
  print_s [%sexp (mir : Middle.Program.Typed.t)];
  [%expect
    {|
    ((functions_block
      (((fdrt Void) (fdname f) (fdsuffix FnPlain)
        (fdargs ((AutoDiffable x UInt) (AutoDiffable y UMatrix)))
        (fdannotations ())
        (fdbody
         (((pattern
            (Block
             (((pattern
                (NRFunApp (CompilerInternal FnPrint)
                 (((pattern (Var x))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta <opaque>))
              ((pattern
                (NRFunApp (CompilerInternal FnPrint)
                 (((pattern (Var y))
                   (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
               (meta <opaque>)))))
           (meta <opaque>))))
        (fdloc <opaque>))
       ((fdrt (ReturnType UReal)) (fdname g) (fdsuffix FnPlain)
        (fdargs ((AutoDiffable z UInt))) (fdannotations ())
        (fdbody
         (((pattern
            (Block
             (((pattern
                (Return
                 (((pattern
                    (Promotion
                     ((pattern
                       (FunApp (Operator Pow)
                        (((pattern (Var z))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                     UReal AutoDiffable))
                   (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
               (meta <opaque>)))))
           (meta <opaque>))))
        (fdloc <opaque>))))
     (input_vars ()) (prepare_data ())
     (log_prob
      (((pattern
         (Block
          (((pattern
             (Decl (decl_adtype DataOnly) (decl_id inline_f_y_arg1__)
              (decl_type
               (Sized
                (SMatrix AoS
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (initialize
               (Assign
                ((pattern
                  (FunApp (CompilerInternal FnMakeRowVec)
                   (((pattern
                      (FunApp (CompilerInternal FnMakeRowVec)
                       (((pattern
                          (Promotion
                           ((pattern (Lit Int 3))
                            (meta
                             ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 2))
                            (meta
                             ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta
                      ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern
                      (FunApp (CompilerInternal FnMakeRowVec)
                       (((pattern
                          (Promotion
                           ((pattern (Lit Int 4))
                            (meta
                             ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 6))
                            (meta
                             ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta
                      ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
              (decl_annotations ())))
            (meta <opaque>))
           ((pattern
             (Block
              (((pattern
                 (NRFunApp (CompilerInternal FnPrint)
                  (((pattern (Lit Int 3))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                (meta <opaque>))
               ((pattern
                 (NRFunApp (CompilerInternal FnPrint)
                  (((pattern (Var inline_f_y_arg1__))
                    (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
                (meta <opaque>)))))
            (meta <opaque>))
           ((pattern
             (Decl (decl_adtype DataOnly) (decl_id inline_g_return3__)
              (decl_type (Sized SReal)) (initialize Uninit)
              (decl_annotations ())))
            (meta <opaque>))
           ((pattern
             (Block
              (((pattern
                 (Assignment ((LVariable inline_g_return3__) ()) UReal
                  ((pattern
                    (FunApp (Operator Pow)
                     (((pattern (Lit Int 53))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Lit Int 2))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                (meta <opaque>)))))
            (meta <opaque>))
           ((pattern
             (NRFunApp (CompilerInternal FnReject)
              (((pattern (Var inline_g_return3__))
                (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
            (meta <opaque>)))))
        (meta <opaque>))))
     (reverse_mode_log_prob ())
     (generate_quantities
      (((pattern
         (IfElse
          ((pattern (Var emit_transformed_parameters__))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern Skip) (meta <opaque>))
          (((pattern (Block ())) (meta <opaque>)))))
        (meta <opaque>))
       ((pattern
         (IfElse
          ((pattern
            (FunApp (Operator PNot)
             (((pattern
                (EOr
                 ((pattern (Var emit_transformed_parameters__))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var emit_generated_quantities__))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Return ())) (meta <opaque>)) ()))
        (meta <opaque>))
       ((pattern
         (IfElse
          ((pattern
            (FunApp (Operator PNot)
             (((pattern (Var emit_generated_quantities__))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Return ())) (meta <opaque>)) ()))
        (meta <opaque>))))
     (transform_inits ()) (unconstrain_array ()) (output_vars ()) (prog_name "")
     (prog_path ""))
    |}]

let%expect_test "recursive functions" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int fib(int n) {
          if (n == 0 || n == 1) {
            return n;
          }
          return fib(n - 1) + fib(n - 2);
        }
      }
      model {
        reject(fib(5));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int fib(int n) {
        {
          if((n == 0) || (n == 1)) {
            return n;
          }
          return (fib((n - 1)) + fib((n - 2)));
        }
      }
    }



    log_prob {
      {
        data int inline_fib_return1__;
        data int inline_fib_early_ret_check3__;
        inline_fib_early_ret_check3__ = 0;
        for(inline_fib_iterator4__ in 1:1) {
          data int inline_eor_test2__;
          inline_eor_test2__ = (5 == 0);
          if(inline_eor_test2__) ; else {

          }
          if(inline_eor_test2__ || (5 == 1)) {
            inline_fib_early_ret_check3__ = 1;
            inline_fib_return1__ = 5;
            break;
          }
          inline_fib_early_ret_check3__ = 1;
          inline_fib_return1__ = (fib((5 - 1)) + fib((5 - 2)));
          break;
        }
        FnReject__(inline_fib_return1__);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "do not try to inline extern functions" =
  let mir =
    reset_and_mir_of_string
      {|
            functions {
              int fib(int n);
            }
            model {
              reject(fib(5));
            }
            |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
            functions {
              extern int fib(int n);
            }



            log_prob {
              {
                FnReject__(fib(5));
              }
            }


            generate_quantities {
              if(emit_transformed_parameters__) ; else {

              }
              if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
              if(!(emit_generated_quantities__)) return;
            } |}]

let%expect_test "inline function in for loop" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
      }
      model {
        for (i in f(2) : g(3)) print("body");
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
    }



    log_prob {
      {
        data int inline_f_return1__;
        data int inline_g_return3__;
        {
          FnPrint__("f");
          inline_f_return1__ = 42;
        }
        {
          FnPrint__("g");
          inline_g_return3__ = (3 + 24);
        }
        for(i in inline_f_return1__:inline_g_return3__) {
          {
            FnPrint__("body");
          }
          {
            FnPrint__("g");
            inline_g_return3__ = (3 + 24);
          }
        }
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

(* TODO: check test results from here *)

let%expect_test "inline function in for loop 2" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return f(z) + 24;
        }
      }
      model {
        for (i in f(2) : g(3)) print("body");
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (f(z) + 24);
        }
      }
    }



    log_prob {
      {
        data int inline_f_return1__;
        data int inline_g_return3__;
        {
          FnPrint__("f");
          inline_f_return1__ = 42;
        }
        {
          FnPrint__("g");
          data int inline_f_return4__;
          {
            FnPrint__("f");
            inline_f_return4__ = 42;
          }
          inline_g_return3__ = (inline_f_return4__ + 24);
        }
        for(i in inline_f_return1__:inline_g_return3__) {
          {
            FnPrint__("body");
          }
          {
            FnPrint__("g");
            data int inline_f_return4__;
            {
              FnPrint__("f");
              inline_f_return4__ = 42;
            }
            inline_g_return3__ = (inline_f_return4__ + 24);
          }
        }
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in while loop" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
      }
      model {
        int i = 0, n = 0;
        while (g(i) < 30 && n < 100) {print("body"); i += 1; n+=1; }
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
    }



    log_prob {
      {
        data int i;
        i = 0;
        data int n;
        n = 0;
        data int inline_g_return1__;
        data int inline_eand_test3__;
        {
          FnPrint__("g");
          inline_g_return1__ = (i + 24);
        }
        inline_eand_test3__ = (inline_g_return1__ < 30);
        if(inline_eand_test3__) {

        }
        while(inline_eand_test3__ && (n < 100)) {
          {
            FnPrint__("body");
            i = (i + 1);
            n = (n + 1);
          }
          {
            FnPrint__("g");
            inline_g_return1__ = (i + 24);
          }
          inline_eand_test3__ = (inline_g_return1__ < 30);
          if(inline_eand_test3__) {

          }
        }
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in while condition, body continues" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int g(int z) {
          return z * 1;
        }
      }
      model {
        int i = 0;
        while (g(i) < 3) {
          i += 1;
          if (i < 10) continue;
        }
        print(i);
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int g(int z) {
        {
          return (z * 1);
        }
      }
    }



    log_prob {
      {
        data int i;
        i = 0;
        data int inline_g_return1__;
        {
          inline_g_return1__ = (i * 1);
        }
        while((inline_g_return1__ < 3)) {
          {
            i = (i + 1);
            if((i < 10)) {
                           inline_g_return1__ = (i * 1);
                         }
                         continue;
          }
          {
            inline_g_return1__ = (i * 1);
          }
        }
        FnPrint__(i);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in if then else" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
      }
      model {
        if (g(3)) print("body");
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
    }



    log_prob {
      {
        data int inline_g_return1__;
        {
          FnPrint__("g");
          inline_g_return1__ = (3 + 24);
        }
        if(inline_g_return1__) FnPrint__("body");
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function in ternary if " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print("f");
          return 42;
        }
        int g(int z) {
          print("g");
          return z + 24;
        }
        int h(int z) {
          print("h");
          return z + 4;
        }
      }
      model {
        print(f(2) ? g(3) : h(4));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__("f");
          return 42;
        }
      }
      int g(int z) {
        {
          FnPrint__("g");
          return (z + 24);
        }
      }
      int h(int z) {
        {
          FnPrint__("h");
          return (z + 4);
        }
      }
    }



    log_prob {
      {
        data int inline_f_return1__;
        data int inline_g_return3__;
        data int inline_h_return5__;
        {
          FnPrint__("f");
          inline_f_return1__ = 42;
        }
        if(inline_f_return1__) {
          {
            FnPrint__("g");
            inline_g_return3__ = (3 + 24);
          }
        } else {
          {
            FnPrint__("h");
            inline_h_return5__ = (4 + 4);
          }
        }
        FnPrint__((inline_f_return1__ ? inline_g_return3__ : inline_h_return5__));
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function multiple returns " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          if (2) {
            print("f");
            return 42;
          }
          return 6;
        }
      }
      model {
        print(f(2));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          if(2) {
            FnPrint__("f");
            return 42;
          }
          return 6;
        }
      }
    }



    log_prob {
      {
        data int inline_f_return1__;
        data int inline_f_early_ret_check2__;
        inline_f_early_ret_check2__ = 0;
        for(inline_f_iterator3__ in 1:1) {
          if(2) {
            FnPrint__("f");
            inline_f_early_ret_check2__ = 1;
            inline_f_return1__ = 42;
            break;
          }
          inline_f_early_ret_check2__ = 1;
          inline_f_return1__ = 6;
          break;
        }
        FnPrint__(inline_f_return1__);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function return inside while" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real f(real x) {
          while (x < -1) {
            return -4 * x;
          }
          return x + 7;
        }
      }
      model {
        print(f(-1.6));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      real f(real x) {
        {
          while((x < -(1))) {
            return (promote(-(4), real, data) * x);
          }
          return (x + promote(7, real, data));
        }
      }
    }



    log_prob {
      {
        data real inline_f_return1__;
        data real inline_f_x_arg2__ = -(1.6);
        data int inline_f_early_ret_check3__;
        inline_f_early_ret_check3__ = 0;
        for(inline_f_iterator4__ in 1:1) {
          while((inline_f_x_arg2__ < -(1))) {
            inline_f_early_ret_check3__ = 1;
            inline_f_return1__ = (promote(-(4), real, data) * inline_f_x_arg2__);
            break;
          }
          if(inline_f_early_ret_check3__) break;
          inline_f_early_ret_check3__ = 1;
          inline_f_return1__ = (inline_f_x_arg2__ + promote(7, real, data));
          break;
        }
        FnPrint__(inline_f_return1__);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function void return" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        void f(real x) {
          if (x < 0) {
            return;
          }
          reject("positive x");
        }
      }
      model {
        f(-1.6);
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      void f(real x) {
        {
          if((x < 0)) {
            return;
          }
          FnReject__("positive x");
        }
      }
    }



    log_prob {
      {
        data real inline_f_x_arg1__ = -(1.6);
        data int inline_f_early_ret_check2__;
        inline_f_early_ret_check2__ = 0;
        for(inline_f_iterator3__ in 1:1) {
          if((inline_f_x_arg1__ < 0)) {
            inline_f_early_ret_check2__ = 1;
            break;
          }
          FnReject__("positive x");
        }
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function indices " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print(z);
          return 42;
        }
      }
      model {
        array[2, 2] int a;
        print(a[f(1), f(2)]);
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__(z);
          return 42;
        }
      }
    }



    log_prob {
      {
        data array[array[int, 2], 2] a;
        data int inline_f_return3__;
        data int inline_f_return1__;
        {
          FnPrint__(2);
          inline_f_return3__ = 42;
        }
        {
          FnPrint__(1);
          inline_f_return1__ = 42;
        }
        FnPrint__(a[inline_f_return1__, inline_f_return3__]);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function and " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print(z);
          return 42;
        }
      }
      model {
        print(f(1) && f(2));
      }
      |}
  in
  (* TODO: these declarations are still in the wrong place *)
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__(z);
          return 42;
        }
      }
    }



    log_prob {
      {
        data int inline_f_return1__;
        data int inline_f_return3__;
        {
          FnPrint__(1);
          inline_f_return1__ = 42;
        }
        if(inline_f_return1__) {
          {
            FnPrint__(2);
            inline_f_return3__ = 42;
          }
        }
        FnPrint__(inline_f_return1__ && inline_f_return3__);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inline function or " =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int f(int z) {
          print(z);
          return 42;
        }
      }
      model {
        print(f(1) || f(2));
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int f(int z) {
        {
          FnPrint__(z);
          return 42;
        }
      }
    }



    log_prob {
      {
        data int inline_f_return1__;
        data int inline_f_return3__;
        {
          FnPrint__(1);
          inline_f_return1__ = 42;
        }
        if(inline_f_return1__) ; else {
          {
            FnPrint__(2);
            inline_f_return3__ = 42;
          }
        }
        FnPrint__(inline_f_return1__ || inline_f_return3__);
      }
    }


    generate_quantities {
      if(emit_transformed_parameters__) ; else {

      }
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "inlining evaluates a condition with a draw once" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        real f_rng() {
          return normal_rng(0, 1);
        }
        void g(real x) {
        }
      }
      generated quantities {
        if (0.5 > normal_rng(0, 1) || 1) {
          print("a");
        }
        real b = 0.5 > normal_rng(0, 1) && f_rng() > 0;
        g(normal_rng(0, 1) > 1 ? 1.0 : 2.0);
        real c = normal_rng(0, 1) > 1 ? f_rng() : 2.0;
      }
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.generate_quantities
  |> print_endline;
  [%expect
    {|
    if(emit_transformed_parameters__) ; else {

    }
    if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
    if(!(emit_generated_quantities__)) return;
    data int inline_eor_test1__;
    inline_eor_test1__ = (0.5 > normal_rng(0, 1));
    if(inline_eor_test1__) ; else {

    }
    if(inline_eor_test1__ || 1) {
      FnPrint__("a");
    }
    data real b;
    data int inline_eand_test2__;
    data real inline_f_rng_return3__;
    inline_eand_test2__ = (0.5 > normal_rng(0, 1));
    if(inline_eand_test2__) {
      {
        inline_f_rng_return3__ = normal_rng(0, 1);
      }
    }
    b = promote(inline_eand_test2__ && (inline_f_rng_return3__ > 0), real, data);
    data int inline_ternary_test5__;
    inline_ternary_test5__ = (normal_rng(0, 1) > 1);
    if(inline_ternary_test5__) {

    } else {

    }
    data real inline_g_x_arg6__ = (inline_ternary_test5__ ? 1.0 : 2.0);
    {

    }
    data real c;
    data int inline_ternary_test8__;
    data real inline_f_rng_return9__;
    inline_ternary_test8__ = (normal_rng(0, 1) > 1);
    if(inline_ternary_test8__) {
      {
        inline_f_rng_return9__ = normal_rng(0, 1);
      }
    } else {

    }
    c = (inline_ternary_test8__ ? inline_f_rng_return9__ : 2.0);
    |}]

let%expect_test "inline bind dependency ordering" =
  let mir =
    reset_and_mir_of_string
      {|
functions {
  int g(int z) {
    return z * 1;
  }
}
model {
  print((g(1) > g(2)) ? 0 : 1);
}
      |}
  in
  let mir = function_inlining mir in
  Fmt.str "@[<v>%a@]" (Fmt.list Stmt.Located.pp) mir.log_prob |> print_endline;
  [%expect
    {|
    {
      data int inline_g_return3__;
      data int inline_g_return1__;
      data int inline_ternary_test5__;
      {
        inline_g_return3__ = (2 * 1);
      }
      {
        inline_g_return1__ = (1 * 1);
      }
      inline_ternary_test5__ = (inline_g_return1__ > inline_g_return3__);
      if(inline_ternary_test5__) {

      } else {

      }
      FnPrint__((inline_ternary_test5__ ? 0 : 1));
    }
    |}]

let%expect_test "unroll nested loop" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in 3:4)
                    print(i, j);
                   }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            {
              FnPrint__(1, 3);
            }
            {
              FnPrint__(1, 4);
            }
          }
          {
            {
              FnPrint__(2, 3);
            }
            {
              FnPrint__(2, 4);
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "unroll nested loop 2" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in i:4)
                    for (k in j:9)
                       print(i, j, k);
                   }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            {
              {
                FnPrint__(1, 1, 1);
              }
              {
                FnPrint__(1, 1, 2);
              }
              {
                FnPrint__(1, 1, 3);
              }
              {
                FnPrint__(1, 1, 4);
              }
              {
                FnPrint__(1, 1, 5);
              }
              {
                FnPrint__(1, 1, 6);
              }
              {
                FnPrint__(1, 1, 7);
              }
              {
                FnPrint__(1, 1, 8);
              }
              {
                FnPrint__(1, 1, 9);
              }
            }
            {
              {
                FnPrint__(1, 2, 2);
              }
              {
                FnPrint__(1, 2, 3);
              }
              {
                FnPrint__(1, 2, 4);
              }
              {
                FnPrint__(1, 2, 5);
              }
              {
                FnPrint__(1, 2, 6);
              }
              {
                FnPrint__(1, 2, 7);
              }
              {
                FnPrint__(1, 2, 8);
              }
              {
                FnPrint__(1, 2, 9);
              }
            }
            {
              {
                FnPrint__(1, 3, 3);
              }
              {
                FnPrint__(1, 3, 4);
              }
              {
                FnPrint__(1, 3, 5);
              }
              {
                FnPrint__(1, 3, 6);
              }
              {
                FnPrint__(1, 3, 7);
              }
              {
                FnPrint__(1, 3, 8);
              }
              {
                FnPrint__(1, 3, 9);
              }
            }
            {
              {
                FnPrint__(1, 4, 4);
              }
              {
                FnPrint__(1, 4, 5);
              }
              {
                FnPrint__(1, 4, 6);
              }
              {
                FnPrint__(1, 4, 7);
              }
              {
                FnPrint__(1, 4, 8);
              }
              {
                FnPrint__(1, 4, 9);
              }
            }
          }
          {
            {
              {
                FnPrint__(2, 2, 2);
              }
              {
                FnPrint__(2, 2, 3);
              }
              {
                FnPrint__(2, 2, 4);
              }
              {
                FnPrint__(2, 2, 5);
              }
              {
                FnPrint__(2, 2, 6);
              }
              {
                FnPrint__(2, 2, 7);
              }
              {
                FnPrint__(2, 2, 8);
              }
              {
                FnPrint__(2, 2, 9);
              }
            }
            {
              {
                FnPrint__(2, 3, 3);
              }
              {
                FnPrint__(2, 3, 4);
              }
              {
                FnPrint__(2, 3, 5);
              }
              {
                FnPrint__(2, 3, 6);
              }
              {
                FnPrint__(2, 3, 7);
              }
              {
                FnPrint__(2, 3, 8);
              }
              {
                FnPrint__(2, 3, 9);
              }
            }
            {
              {
                FnPrint__(2, 4, 4);
              }
              {
                FnPrint__(2, 4, 5);
              }
              {
                FnPrint__(2, 4, 6);
              }
              {
                FnPrint__(2, 4, 7);
              }
              {
                FnPrint__(2, 4, 8);
              }
              {
                FnPrint__(2, 4, 9);
              }
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "unroll nested loop 3" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in i:4)
                    for (k in j:i+j)
                       print(i, j, k);
                   }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            {
              {
                FnPrint__(1, 1, 1);
              }
              {
                FnPrint__(1, 1, 2);
              }
            }
            {
              {
                FnPrint__(1, 2, 2);
              }
              {
                FnPrint__(1, 2, 3);
              }
            }
            {
              {
                FnPrint__(1, 3, 3);
              }
              {
                FnPrint__(1, 3, 4);
              }
            }
            {
              {
                FnPrint__(1, 4, 4);
              }
              {
                FnPrint__(1, 4, 5);
              }
            }
          }
          {
            {
              {
                FnPrint__(2, 2, 2);
              }
              {
                FnPrint__(2, 2, 3);
              }
              {
                FnPrint__(2, 2, 4);
              }
            }
            {
              {
                FnPrint__(2, 3, 3);
              }
              {
                FnPrint__(2, 3, 4);
              }
              {
                FnPrint__(2, 3, 5);
              }
            }
            {
              {
                FnPrint__(2, 4, 4);
              }
              {
                FnPrint__(2, 4, 5);
              }
              {
                FnPrint__(2, 4, 6);
              }
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "unroll nested loop with break" =
  let mir =
    reset_and_mir_of_string
      {|      model {
                for (i in 1:2)
                  for (j in 3:4) {
                    print(i);
                    break;
                  }
              }
      |}
  in
  let mir = static_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          {
            for(j in 3:4) {
              FnPrint__(1);
              break;
            }
          }
          {
            for(j in 3:4) {
              FnPrint__(2);
              break;
            }
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "constant propagation" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int i;
        i = 42;
        int j;
        j = 2 + i;
      }
      model {
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = constant_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    prepare_data {
      data int i;
      i = 42;
      data int j;
      j = (2 + 42);
    }

    log_prob {
      {
        for(x in 1:42) {
          FnPrint__((42 + 44));
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    } |}]

let%expect_test "constant propagation, local scope" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int i;
        i = 42;
        {
          int j;
          j = 2;
        }
      }
      model {
        int j;
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = constant_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    prepare_data {
      data int i;
      i = 42;
      {
        data int j;
        j = 2;
      }
    }

    log_prob {
      {
        data int j;
        for(x in 1:42) {
          FnPrint__((42 + j));
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "constant propagation, model block local scope" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        i = 42;
        int j;
        j = 2;
      }
      generated quantities {
        int i;
        int j;
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = constant_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        data int i;
        i = 42;
        data int j;
        j = 2;
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
      data int i;
      data int j;
      for(x in 1:i) {
        FnPrint__((i + j));
      }
    }


    output_vars {
      generated_quantities int i; //int
      generated_quantities int j; //int
    }
    |}]

let%expect_test "expression propagation" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int i;
        int j;
        j = 2 + i;
      }
      model {
        for (x in 1:i) {
          print(i + j);
        }
      }
      |}
  in
  let mir = expression_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      prepare_data {
        data int i;
        data int j;
        j = (2 + i);
      }

      log_prob {
        {
          for(x in 1:i) {
            FnPrint__((i + (2 + i)));
          }
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "copy propagation" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        int j;
        j = i;
        int k;
        k = 2 * j;
        for (x in 1:i) {
          print(i + j + k);
        }
      }
      |}
  in
  let mir = copy_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        data int i;
        data int j;
        j = i;
        data int k;
        k = (2 * i);
        for(x in 1:i) {
          FnPrint__(((i + i) + k));
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "copy propagation after assigning a global" =
  let mir =
    reset_and_mir_of_string
      {|
      data {
        real x;
        real y;
      }
      generated quantities {
        real a = x;
        real b;
        {
          real c = a;
          a = y;
          b = c;
        }
      }
      |}
  in
  let mir = copy_propagation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    input_vars {
      real x;
      real y;
    }

    prepare_data {
      data real x;
      data real y;
    }



    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
      data real a;
      a = x;
      data real b;
      {
        data real c;
        c = a;
        a = y;
        b = c;
      }
    }


    output_vars {
      generated_quantities real a; //real
      generated_quantities real b; //real
    }
    |}]

let%expect_test "dead code elimination" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        array[2] int i;
        i[1] = 2;
        i = {3, 2};
        array[2] int j;
        j = {3, 2};
        j[1] = 2;
      }
      model {
        print(i);
        print(j);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      prepare_data {
        data array[int, 2] i;
        i[1] = 2;
        i = FnMakeArray__(3, 2);
        data array[int, 2] j;
        j = FnMakeArray__(3, 2);
        j[1] = 2;
      }

      log_prob {
        {
          FnPrint__(i);
          FnPrint__(j);
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination decl" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        i = 4;
      }
      generated quantities {
        {
          int i;
          print(i);
        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
      {
        data int i;
        FnPrint__(i);
      }
    }
    |}]

let%expect_test "dead code elimination, for loop" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        for (j in 3:5);
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        data int i;
        FnPrint__(i);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "dead code elimination, while loop" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        while (0) {
          print(13);
        };
        while (1) {
        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        data int i;
        FnPrint__(i);
        while(1) ;
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "dead code elimination, if then" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        if (1) {
          print("hello");
        } else {
          print("goodbye");
        }
        if (0) {
          print("hello");
        } else {
          print("goodbye");
        }
        if (i) {

        } else {

        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        data int i;
        FnPrint__(i);
        {
          FnPrint__("hello");
        }
        {
          FnPrint__("goodbye");
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test
    "dead code elimination keeps a rejecting guard before vectorization" =
  reset_and_mir_with_passes
    ["dead-code-elimination"; "vectorize-loops"]
    {|
      functions {
        int check_flag(int flag) {
          if (flag) reject("invalid flag");
          return flag;
        }
      }
      model {
        for (i in 1:3) {
          if (check_flag(1)) {}
        }
      }
    |}
  |> print_log_prob;
  [%expect {| |}]

let%expect_test "dead code elimination keeps an index check in an empty if" =
  reset_and_mir_with_passes
    ["dead-code-elimination"; "vectorize-loops"]
    {|
      data {
        array[2] int flags;
        int k;
      }
      model {
        for (i in 1:3) {
          if (flags[k] > 0) {}
        }
      }
    |}
  |> print_log_prob;
  [%expect {| |}]

let%expect_test "an index check still runs when the guard uses a temporary" =
  reset_and_mir_with_passes ["dead-code-elimination"]
    {|
      data {
        array[2] int flags;
        int k;
      }
      model {
        int enabled = flags[k];
        if (enabled) {}
      }
    |}
  |> print_log_prob;
  [%expect {| |}]

let%expect_test "dead code elimination, nested" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int i;
        print(i);
        for (j in 3:5) {
          for (k in 34:2);
        }
      }
      |}
  in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        data int i;
        FnPrint__(i);
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "dead code elimination, real zero if (direct MIR)" =
  (* Construct MIR directly because Stan's type checker rejects real in
     if-conditions, but optimization passes can produce Lit(Real, "0.") there.
     Expr.Helpers.float 0.0 produces Lit(Real, "0.") via Float.to_string. *)
  let mir = reset_and_mir_of_string {|
      model {}
      |} in
  let real_zero = Expr.Helpers.float 0.0 in
  let print_hello =
    Stmt.
      { pattern= NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "hello"])
      ; meta= Location_span.empty } in
  let print_goodbye =
    Stmt.
      { pattern=
          NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "goodbye"])
      ; meta= Location_span.empty } in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            { pattern= IfElse (real_zero, print_hello, Some print_goodbye)
            ; meta= Location_span.empty } ] } in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        FnPrint__("goodbye");
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, real zero while (direct MIR)" =
  let mir = reset_and_mir_of_string {|
      model {}
      |} in
  let real_zero = Expr.Helpers.float 0.0 in
  let print_hello =
    Stmt.
      { pattern= NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "hello"])
      ; meta= Location_span.empty } in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            {pattern= While (real_zero, print_hello); meta= Location_span.empty}
        ] } in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "dead code elimination, real zero if no else (direct MIR)" =
  (* Test Lit(Real, "0.") in if with no else branch *)
  let mir = reset_and_mir_of_string {|
      model {}
      |} in
  let real_zero = Expr.Helpers.float 0.0 in
  let print_hello =
    Stmt.
      { pattern= NRFunApp (CompilerInternal FnPrint, [Expr.Helpers.str "hello"])
      ; meta= Location_span.empty } in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            { pattern= IfElse (real_zero, print_hello, None)
            ; meta= Location_span.empty } ] } in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partial evaluation" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        if (1 > 2) {
          int i;
          print(1+2);
          print(i + (1+2));
          print(log(1-i));
        }
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        if(0) {
          data int i;
          FnPrint__(3);
          FnPrint__((i + 3));
          FnPrint__(log1m(i));
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "partial evaluate reject" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x = 5 %/% 0;
      }
      |} in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      {
        data int x;
        FnReject__("Integer division by zero");
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "try partially evaluate" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        real x;
        real y;
        vector[2] a;
        vector[2] b;
        print(log(exp(x)-exp(y)));
        print(log(exp(a)-exp(b)));
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          real x;
          real y;
          vector[2] a;
          vector[2] b;
          FnPrint__(log_diff_exp(x, y));
          FnPrint__(log_diff_exp(a, b));
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partially evaluate with equality check" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        vector[2] x;
        vector[2] y;
        print(dot_product(x, x));
        print(dot_product(x, y));
      }
      |}
  in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        {
          vector[2] x;
          vector[2] y;
          FnPrint__(dot_self(x));
          FnPrint__(dot_product(x, y));
        }
      }


      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "partially evaluate functions" =
  let mir =
    reset_and_mir_of_string
      {|
parameters {
    matrix[3, 2] x_matrix;
    matrix[2, 4] y_matrix;
    matrix[4, 2] z_matrix;
    vector[2] x_vector;
    vector[3] y_vector;
    cov_matrix[2] x_cov;
    real theta_u;
    real phi_u;
}
model {
    real theta = 34.;
    real phi = 5.;
    real x;
    int i = 23;
    int j = 32;
    array[3] int y_arr = {32, 2, 35};
    target += +i;
    target += -i;
    target += !i;
    target += +theta;
    target += -theta;
    target += i+j;
    target += i-j;
    target += i*j;
    target += i%/%j;
    target += i==j;
    target += i!=j;
    target += i<j;
    target += i<=j;
    target += i>j;
    target += i>=j;
    target += i && j;
    target += i || j;
    target += theta + phi;
    target += theta - phi;
    target += theta * phi;
    target += theta / phi;
    target += theta == phi;
    target += theta != phi;
    target += theta <= phi;
    target += theta < phi;
    target += theta > phi;
    target += theta >= phi;
    target += theta != 0 && phi != 0;
    target += theta != 0 || phi != 0 ;
    target += bernoulli_lpmf(y_arr| inv_logit(theta + x_matrix * x_vector));
    target += bernoulli_lpmf(y_arr| inv_logit(x_matrix * x_vector + theta));
    target += bernoulli_lpmf(y_arr| inv_logit(x_matrix * x_vector));
    target += bernoulli_lupmf(y_arr| inv_logit(theta + x_matrix * x_vector));
    target += bernoulli_lupmf(y_arr| inv_logit(x_matrix * x_vector + theta));
    target += bernoulli_lupmf(y_arr| inv_logit(x_matrix * x_vector));
    target += bernoulli_logit_lpmf(y_arr| (theta + x_matrix * x_vector));
    target += bernoulli_logit_lpmf(y_arr| (x_matrix * x_vector + theta));
    target += bernoulli_logit_lpmf(y_arr| (x_matrix * x_vector));
    target += bernoulli_logit_lupmf(y_arr| (theta + x_matrix * x_vector));
    target += bernoulli_logit_lupmf(y_arr| (x_matrix * x_vector + theta));
    target += bernoulli_logit_lupmf(y_arr| (x_matrix * x_vector));
    target += bernoulli_lpmf(y_arr| inv_logit(x_vector));
    target += bernoulli_lupmf(y_arr| inv_logit(x_vector));
    target += binomial_lpmf(y_arr| j, inv_logit(x_vector));
    target += binomial_lupmf(y_arr| j, inv_logit(x_vector));
    target += categorical_lpmf(y_arr| softmax(x_vector));
    target += categorical_lupmf(y_arr| softmax(x_vector));
    target += columns_dot_product(x_matrix, x_matrix);
    target += dot_product(x_vector, x_vector);
    target += inv(sqrt(x_vector));
    target += inv(square(x_vector));
    target += log(1 - exp(x_vector));
    target += log(1 - inv_logit(x_vector));
    target += log(1 - x_matrix);
    target += log(1. - exp(x_vector));
    target += log(1. - inv_logit(x_vector));
    target += log(1. - x_matrix);
    target += log(1 + exp(x_vector));
    target += log(1 + x_matrix);
    target += log(abs(determinant(x_matrix)));
    target += log(exp(theta) - exp(theta));
    target += log(falling_factorial(phi, i));
    target += log(rising_factorial(phi, i));
    target += log(inv_logit(theta));
    target += log(softmax(x_vector));
    target += log(sum(exp(x_vector)));
    target += log(exp(theta_u) + exp(phi_u));
    target += multi_normal_lpdf(x_vector| x_vector, inverse(x_cov));
    target += multi_normal_lupdf(x_vector| x_vector, inverse(x_cov));
    target += neg_binomial_2_lpmf(y_arr| exp(theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_lpmf(y_arr| exp(x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_lpmf(y_arr| exp(x_matrix * x_vector), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lpmf(y_arr| (theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lpmf(y_arr| (x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_log_lpmf(y_arr| (x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lupmf(y_arr| (theta + x_matrix * x_vector), phi);
    target += neg_binomial_2_log_lupmf(y_arr| (x_matrix * x_vector + theta), phi);
    target += neg_binomial_2_log_lupmf(y_arr| (x_matrix * x_vector), phi);
    target += neg_binomial_2_lpmf(y_arr| exp(theta), phi);
    target += neg_binomial_2_lupmf(y_arr| exp(theta), phi);
    target += normal_lpdf(y_vector| theta + x_matrix * x_vector, phi);
    target += normal_lpdf(y_vector| x_matrix * x_vector + theta, phi);
    target += normal_lpdf(y_vector| x_matrix * x_vector, phi);
    target += normal_lupdf(y_vector| theta + x_matrix * x_vector, phi);
    target += normal_lupdf(y_vector| x_matrix * x_vector + theta, phi);
    target += normal_lupdf(y_vector| x_matrix * x_vector, phi);
    target += poisson_lpmf(y_arr| exp(theta + x_matrix * x_vector));
    target += poisson_lpmf(y_arr| exp(x_matrix * x_vector + theta));
    target += poisson_lpmf(y_arr| exp(x_matrix * x_vector));
    target += poisson_lupmf(y_arr| exp(theta + x_matrix * x_vector));
    target += poisson_lupmf(y_arr| exp(x_matrix * x_vector + theta));
    target += poisson_lupmf(y_arr| exp(x_matrix * x_vector));
    target += poisson_log_lpmf(y_arr| (theta + x_matrix * x_vector));
    target += poisson_log_lpmf(y_arr| (x_matrix * x_vector + theta));
    target += poisson_log_lpmf(y_arr| (x_matrix * x_vector));
    target += poisson_log_lupmf(y_arr| (theta + x_matrix * x_vector));
    target += poisson_log_lupmf(y_arr| (x_matrix * x_vector + theta));
    target += poisson_log_lupmf(y_arr| (x_matrix * x_vector));
    target += poisson_lpmf(y_arr| exp(x_vector));
    target += poisson_lupmf(y_arr| exp(x_vector));
    target += pow(2, theta);
    target += pow(theta, 2);
    target += pow(theta, 0.5);
    target += pow(theta, 1./2.);
    target += pow(theta, 1/2.);
    target += pow(theta, 1./2);
    target += pow(theta, 1/2);
    target += square(sd(x_vector));
    target += sqrt(2);
    target += sum(square(x_vector - y_vector));
    target += sum(diagonal(x_matrix));
    target += trace(x_matrix * transpose(y_matrix) * z_matrix * y_matrix);
    target += trace(quad_form(y_matrix, z_matrix));
    target += 1 - erf(x_vector);
    target += 1. - erf(x_vector);
    target += 1 - erfc(x_vector);
    target += 1. - erfc(x_vector);
    target += exp(x_vector) - 1;
    target += exp(x_vector) - 1.;
    target += 1 - gamma_p(theta, phi);
    target += 1. - gamma_p(theta, phi);
    target += 1 - gamma_q(theta, phi);
    target += 1. - gamma_q(theta, phi);
    target += matrix_exp(theta * x_matrix) * y_matrix;
    target += matrix_exp(x_matrix * theta) * y_matrix;
    target += matrix_exp(x_matrix) * y_matrix;
    target += phi * log(theta);
    target += log(theta) * phi;
    target += diag_matrix(x_vector) * x_cov * diag_matrix(x_vector);
    target += diag_matrix(x_vector) * (x_cov * diag_matrix(x_vector));
    target += transpose(x_vector) * x_cov * x_vector;
    target += transpose(x_vector) * (x_cov * x_vector);
    target += diag_matrix(x_vector) * x_cov;
    target += x_cov * diag_matrix(x_vector);
    target += 0 ? x_vector : y_vector;
    target += 7 ? x_vector : y_vector;
    }
      |}
  in
  let mir = constant_propagation mir in
  let mir = partial_evaluation mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      matrix[3, 2] x_matrix;
      matrix[2, 4] y_matrix;
      matrix[4, 2] z_matrix;
      vector[2] x_vector;
      vector[3] y_vector;
      matrix[2, 2] x_cov;
      real theta_u;
      real phi_u;
      {
        real theta;
        theta = promote(34., real, var);
        real phi;
        phi = promote(5., real, var);
        real x;
        data int i;
        i = 23;
        data int j;
        j = 32;
        data array[int, 3] y_arr;
        y_arr = FnMakeArray__(32, 2, 35);
        target += 23;
        target += -23;
        target += 0;
        target += +(promote(34., real, var));
        target += -(promote(34., real, var));
        target += 55;
        target += -9;
        target += 736;
        target += 0;
        target += 0;
        target += 1;
        target += 1;
        target += 1;
        target += 0;
        target += 0;
        target += 1;
        target += 1;
        target += (promote(34., real, var) + promote(5., real, var));
        target += (promote(34., real, var) - promote(5., real, var));
        target += (promote(34., real, var) * promote(5., real, var));
        target += (promote(34., real, var) / promote(5., real, var));
        target += (promote(34., real, var) == promote(5., real, var));
        target += (promote(34., real, var) != promote(5., real, var));
        target += (promote(34., real, var) <= promote(5., real, var));
        target += (promote(34., real, var) < promote(5., real, var));
        target += (promote(34., real, var) > promote(5., real, var));
        target += (promote(34., real, var) >= promote(5., real, var));
        target += (promote(34., real, var) != 0) && (promote(5., real, var) != 0);
        target += (promote(34., real, var) != 0) || (promote(5., real, var) != 0);
        target += bernoulli_logit_glm_lpmf(y_arr, x_matrix,
                                           promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lpmf(y_arr, x_matrix,
                                           promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 0, x_vector);
        target += bernoulli_logit_glm_lupmf(y_arr, x_matrix,
                                            promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lupmf(y_arr, x_matrix,
                                            promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 0, x_vector);
        target += bernoulli_logit_glm_lpmf(y_arr, x_matrix,
                                           promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lpmf(y_arr, x_matrix,
                                           promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lpmf(y_arr, x_matrix, 0, x_vector);
        target += bernoulli_logit_glm_lupmf(y_arr, x_matrix,
                                            promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lupmf(y_arr, x_matrix,
                                            promote(34., real, var), x_vector);
        target += bernoulli_logit_glm_lupmf(y_arr, x_matrix, 0, x_vector);
        target += bernoulli_logit_lpmf(y_arr, x_vector);
        target += bernoulli_logit_lupmf(y_arr, x_vector);
        target += binomial_logit_lpmf(y_arr, 32, x_vector);
        target += binomial_logit_lupmf(y_arr, 32, x_vector);
        target += categorical_logit_lpmf(y_arr, x_vector);
        target += categorical_logit_lupmf(y_arr, x_vector);
        target += columns_dot_self(x_matrix);
        target += dot_self(x_vector);
        target += inv_sqrt(x_vector);
        target += inv_square(x_vector);
        target += log1m_exp(x_vector);
        target += log1m_inv_logit(x_vector);
        target += log1m(x_matrix);
        target += log1m_exp(x_vector);
        target += log1m_inv_logit(x_vector);
        target += log1m(x_matrix);
        target += log1p_exp(x_vector);
        target += log1p(x_matrix);
        target += log_determinant(x_matrix);
        target += log_diff_exp(promote(34., real, var), promote(34., real, var));
        target += log_falling_factorial(promote(5., real, var), 23);
        target += log_rising_factorial(promote(5., real, var), 23);
        target += log_inv_logit(promote(34., real, var));
        target += log_softmax(x_vector);
        target += log_sum_exp(x_vector);
        target += log_sum_exp(theta_u, phi_u);
        target += multi_normal_prec_lpdf(x_vector, x_vector, x_cov);
        target += multi_normal_prec_lupdf(x_vector, x_vector, x_cov);
        target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix,
                                              promote(34., real, var), x_vector,
                                              promote(5., real, var));
        target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix,
                                              promote(34., real, var), x_vector,
                                              promote(5., real, var));
        target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 0, x_vector,
                                              promote(5., real, var));
        target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix,
                                               promote(34., real, var), x_vector,
                                               promote(5., real, var));
        target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix,
                                               promote(34., real, var), x_vector,
                                               promote(5., real, var));
        target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 0, x_vector,
                                               promote(5., real, var));
        target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix,
                                              promote(34., real, var), x_vector,
                                              promote(5., real, var));
        target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix,
                                              promote(34., real, var), x_vector,
                                              promote(5., real, var));
        target += neg_binomial_2_log_glm_lpmf(y_arr, x_matrix, 0, x_vector,
                                              promote(5., real, var));
        target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix,
                                               promote(34., real, var), x_vector,
                                               promote(5., real, var));
        target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix,
                                               promote(34., real, var), x_vector,
                                               promote(5., real, var));
        target += neg_binomial_2_log_glm_lupmf(y_arr, x_matrix, 0, x_vector,
                                               promote(5., real, var));
        target += neg_binomial_2_log_lpmf(y_arr, promote(34., real, var),
                                          promote(5., real, var));
        target += neg_binomial_2_log_lupmf(y_arr, promote(34., real, var),
                                           promote(5., real, var));
        target += normal_id_glm_lpdf(y_vector, x_matrix, promote(34., real, var),
                                     x_vector, promote(5., real, var));
        target += normal_id_glm_lpdf(y_vector, x_matrix, promote(34., real, var),
                                     x_vector, promote(5., real, var));
        target += normal_id_glm_lpdf(y_vector, x_matrix, 0, x_vector,
                                     promote(5., real, var));
        target += normal_id_glm_lupdf(y_vector, x_matrix,
                                      promote(34., real, var), x_vector,
                                      promote(5., real, var));
        target += normal_id_glm_lupdf(y_vector, x_matrix,
                                      promote(34., real, var), x_vector,
                                      promote(5., real, var));
        target += normal_id_glm_lupdf(y_vector, x_matrix, 0, x_vector,
                                      promote(5., real, var));
        target += poisson_log_glm_lpmf(y_arr, x_matrix, promote(34., real, var),
                                       x_vector);
        target += poisson_log_glm_lpmf(y_arr, x_matrix, promote(34., real, var),
                                       x_vector);
        target += poisson_log_glm_lpmf(y_arr, x_matrix, 0, x_vector);
        target += poisson_log_glm_lupmf(y_arr, x_matrix, promote(34., real, var),
                                        x_vector);
        target += poisson_log_glm_lupmf(y_arr, x_matrix, promote(34., real, var),
                                        x_vector);
        target += poisson_log_glm_lupmf(y_arr, x_matrix, 0, x_vector);
        target += poisson_log_glm_lpmf(y_arr, x_matrix, promote(34., real, var),
                                       x_vector);
        target += poisson_log_glm_lpmf(y_arr, x_matrix, promote(34., real, var),
                                       x_vector);
        target += poisson_log_glm_lpmf(y_arr, x_matrix, 0, x_vector);
        target += poisson_log_glm_lupmf(y_arr, x_matrix, promote(34., real, var),
                                        x_vector);
        target += poisson_log_glm_lupmf(y_arr, x_matrix, promote(34., real, var),
                                        x_vector);
        target += poisson_log_glm_lupmf(y_arr, x_matrix, 0, x_vector);
        target += poisson_log_lpmf(y_arr, x_vector);
        target += poisson_log_lupmf(y_arr, x_vector);
        target += exp2(promote(34., real, var));
        target += square(promote(34., real, var));
        target += sqrt(promote(34., real, var));
        target += sqrt(promote(34., real, var));
        target += sqrt(promote(34., real, var));
        target += sqrt(promote(34., real, var));
        target += pow(promote(34., real, var), 0);
        target += variance(x_vector);
        target += sqrt2();
        target += squared_distance(x_vector, y_vector);
        target += trace(x_matrix);
        target += trace_gen_quad_form(x_matrix, z_matrix, y_matrix);
        target += trace_quad_form(y_matrix, z_matrix);
        target += erfc(x_vector);
        target += erfc(x_vector);
        target += erf(x_vector);
        target += erf(x_vector);
        target += expm1(x_vector);
        target += expm1(x_vector);
        target += gamma_q(promote(34., real, var), promote(5., real, var));
        target += gamma_q(promote(34., real, var), promote(5., real, var));
        target += gamma_p(promote(34., real, var), promote(5., real, var));
        target += gamma_p(promote(34., real, var), promote(5., real, var));
        target += scale_matrix_exp_multiply(promote(34., real, var), x_matrix,
                                            y_matrix);
        target += scale_matrix_exp_multiply(promote(34., real, var), x_matrix,
                                            y_matrix);
        target += matrix_exp_multiply(x_matrix, y_matrix);
        target += lmultiply(promote(5., real, var), promote(34., real, var));
        target += lmultiply(promote(5., real, var), promote(34., real, var));
        target += quad_form_diag(x_cov, x_vector);
        target += quad_form_diag(x_cov, x_vector);
        target += quad_form(x_cov, x_vector);
        target += quad_form(x_cov, x_vector);
        target += diag_pre_multiply(x_vector, x_cov);
        target += diag_post_multiply(x_cov, x_vector);
        target += y_vector;
        target += x_vector;
      }
    }


    generate_quantities {
      data matrix[3, 2] x_matrix;
      data matrix[2, 4] y_matrix;
      data matrix[4, 2] z_matrix;
      data vector[2] x_vector;
      data vector[3] y_vector;
      data matrix[2, 2] x_cov;
      data real theta_u;
      data real phi_u;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }


    output_vars {
      parameters matrix[3, 2] x_matrix; //matrix[3, 2]
      parameters matrix[2, 4] y_matrix; //matrix[2, 4]
      parameters matrix[4, 2] z_matrix; //matrix[4, 2]
      parameters vector[2] x_vector; //vector[2]
      parameters vector[3] y_vector; //vector[3]
      parameters matrix[2, 2] x_cov; //vector[3]
      parameters real theta_u; //real
      parameters real phi_u; //real
    }
    |}]

let%expect_test
    "partial evaluation: reassigned size keeps the required rhs slice" =
  (* [M] is assigned after [y] is declared with size [M], so [y[1:M]] may be
     shorter than [y]. [z] is declared with the current [M], so [z[1:M]] is all
     of [z]. *)
  let mir =
    reset_and_mir_of_string
      {|
      data {
        int<lower=1> N;
        vector[N] x;
      }
      model {
        int M = N;
        vector[M] y = x;
        M = N - 1;
        vector[M] z;
        z[1:M] = y[1:M];
        print(z);
      }
      |}
  in
  print_log_prob (partial_evaluation mir);
  [%expect
    {|
    {
      data int M;
      M = N;
      FnValidateSize__("y", "M", M);
      vector[M] y;
      y = promote(x, real, var);
      M = (N - 1);
      FnValidateSize__("z", "M", M);
      vector[M] z;
      z[:] = y[1:M];
      FnPrint__(z);
    }
    |}]

let%expect_test "lazy code motion" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print({3.0});
        print({3.0});
        print({3.0});
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data array[] real lcm3__;
      {
        lcm3__ = FnMakeArray__(3.0);
        FnPrint__(lcm3__);
        FnPrint__(lcm3__);
        FnPrint__(lcm3__);
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 2" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        for (i in 1:2)
          print(3 + 4);
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        for(i in 1:2) {
          FnPrint__((3 + 4));
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 3" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        print(3);
        print(3 + 5);
        print((3 + 5) + 7);
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm4__;
      data int lcm3__;
      {
        FnPrint__(3);
        lcm3__ = (3 + 5);
        FnPrint__(lcm3__);
        FnPrint__((lcm3__ + 7));
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 4" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int b;
        int c;
        int x;
        int y;
        b = 1;
        if (1) {
          ;
          ;
          ;
        } else {
          x = b + c;
          ;
        }
        y = b + c;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  (* TODO: make sure that these temporaries do not get assigned level DataOnly
     unless appropriate *)
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        data int b;
        data int c;
        data int x;
        data int y;
        b = 1;
        if(1) {
          {
            ;
            ;
            ;
          }
          lcm3__ = (b + c);
          ;
        } else {
          {
            lcm3__ = (b + c);
            x = lcm3__;
            ;
          }
          ;
        }
        y = lcm3__;
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 5" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int b;
        int c;
        int x;
        int y;
        b = 1;
        if (1) {
          ;
          ;
          ;
        } else {
          if (2) x = b + c;
          ;
        }
        y = b + c;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        data int b;
        data int c;
        data int x;
        data int y;
        b = 1;
        if(1) {
          {
            ;
            ;
            ;
          }
          lcm3__ = (b + c);
          ;
        } else {
          {
            if(2) {
              lcm3__ = (b + c);
              x = lcm3__;
              ;
            } else lcm3__ = (b + c);
                   ;
            ;
          }
          ;
        }
        y = lcm3__;
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 6" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        int y;
        if (2)
          x = 1 + 2;
        y = 4 + 3;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm4__;
      data int lcm3__;
      {
        data int x;
        data int y;
        if(2) x = (1 + 2);
        y = (4 + 3);
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 7" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int a;
        int b;
        int c;
        int x;
        int y;
        int z;
        if (1) {
          a = c;
          x = a + b;
        } else ;
        if (2) {
          if (3) {
            ;
            while (4) y = a + b;
            ;
          } else {
              ;
              while (5) ;
              y = a + b;
            }
            z = a + b;
          } else ;
          ;
        }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        data int a;
        data int b;
        data int c;
        data int x;
        data int y;
        data int z;
        if(1) {
          a = c;
          x = (a + b);
        } else ;
        if(2) {
          if(3) {
            lcm3__ = (a + b);
            ;
            while(4) y = lcm3__;
            ;
          } else {
            ;
            while(5) ;
            lcm3__ = (a + b);
            y = lcm3__;
          }
          z = lcm3__;
        } else ;
        ;
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 8, _lp functions not optimized" =
  let mir =
    reset_and_mir_of_string
      {|
      functions {
        int foo_lp(int x) { target += 1; return 24; }
        int foo(int x) { return 24; }
      }
      model {
        print(foo(foo_lp(1)));
        print(foo(foo_lp(1)));
        print(foo(foo(1)));
        print(foo(foo(1)));
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    functions {
      int foo_lp(int x) {
        {
          target += 1;
          return 24;
        }
      }
      int foo(int x) {
        {
          return 24;
        }
      }
    }



    log_prob {
      data int lcm3__;
      {
        FnPrint__(foo(foo_lp(1)));
        FnPrint__(foo(foo_lp(1)));
        lcm3__ = foo(foo(1));
        FnPrint__(lcm3__);
        FnPrint__(lcm3__);
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 9" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        while (x * 2) print("hello") ;
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        data int x;
        while((x * 2)) FnPrint__("hello");
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 10" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        x = 3;
        print(x * 2);
        x = 2;
        print(x * 2);
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        data int x;
        x = 3;
        FnPrint__((x * 2));
        x = 2;
        FnPrint__((x * 2));
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 11" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        {
          int x;
          print(x * 2);
        }
        {
          int x;
          print(x * 2);
        }
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        {
          data int x;
          FnPrint__((x * 2));
        }
        {
          data int x;
          FnPrint__((x * 2));
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 12" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        int x;
        for (i in 1:6) {
          print(x + 42);
          x = 3;
        }
      }
      |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm3__;
      {
        data int x;
        for(i in 1:6) {
          FnPrint__((x + 42));
          x = 3;
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion, 13" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        real temp;
        if (2 > 3)
          temp = 2 * 2;
        else
          print("hello");
        temp =  2 * 2;
        real temp2;
        for (i in 2 : 3) {
            temp2 = 2 * 3;
            target += temp;
            target += temp2;
        }
      }
      |}
  in
  let mir = one_step_loop_unrolling mir in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      real lcm7__;
      real lcm6__;
      data int lcm5__;
      data int lcm4__;
      data int lcm3__;
      {
        real temp;
        if((2 > 3)) {
          lcm6__ = promote((2 * 2), real, var);
          temp = lcm6__;
          ;
        } else {
          FnPrint__("hello");
          lcm6__ = promote((2 * 2), real, var);
          ;
        }
        temp = lcm6__;
        real temp2;
        if((3 >= 2)) {
          lcm7__ = promote((2 * 3), real, var);
          temp2 = lcm7__;
          target += temp;
          lcm3__ = (2 + 1);
          target += temp2;
          for(i in lcm3__:3) {
            temp2 = lcm7__;
            target += temp;
            target += temp2;
          }
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "lazy code motion name reuse" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        {
          array[2, 3] int vs;
          for (v in vs) {
          }
        }

        {
          matrix[2, 3] vs;
          for (v in vs) {
          }
        }
      } |}
  in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  let mir = block_fixing mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data array[] int lcm7__;
      real lcm6__;
      int lcm5__;
      data int lcm4__;
      int lcm3__;
      {
        {
          data array[array[int, 3], 2] vs;
          for(idx1__ in 1:FnLength__(vs)) {
            {
              data array[] int v;
              v = vs[idx1__];
            }
          }
        }
        {
          matrix[2, 3] vs;
          for(idx1__ in 1:rows(vs)) {
            lcm5__ = FnLength__(vs[idx1__]);
            {
              for(idx2__ in 1:lcm5__) {
                {
                  real v;
                  v = vs[idx1__, idx2__];
                }
              }
            }
          }
        }
      }
    }


    generate_quantities {
      data int lcm2__;
      data int lcm1__;
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test
    "cool example: expression propagation + partial evaluation + lazy code \
     motion + dead code elimination" =
  let mir =
    reset_and_mir_of_string
      {|
      model {
        real x;
        int y;
        real theta;
        for (i in 1:100000) {
          theta = inv_logit(x);
          target += bernoulli_lpmf(y| theta);
        }
      }
      |}
  in
  let mir = expression_propagation mir in
  let mir = partial_evaluation mir in
  let mir = one_step_loop_unrolling mir in
  let mir = lazy_code_motion mir in
  let mir = list_collapsing mir in
  let mir = dead_code_elimination mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
    log_prob {
      data int lcm5__;
      real lcm3__;
      {
        real x;
        data int y;
        if((100000 >= 1)) {
          lcm3__ = bernoulli_logit_lpmf(y, x);
          lcm5__ = (1 + 1);
          target += lcm3__;
          for(i in lcm5__:100000) {
            target += lcm3__;
          }
        }
      }
    }


    generate_quantities {
      if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
      if(!(emit_generated_quantities__)) return;
    }
    |}]

let%expect_test "block fixing" =
  let mir = reset_and_mir_of_string {|
      model {
      }
      |} in
  let mir =
    { mir with
      Middle.Program.log_prob=
        [ Stmt.
            { pattern=
                IfElse
                  ( Expr.Helpers.zero
                  , { pattern=
                        While
                          ( Expr.Helpers.zero
                          , {pattern= SList []; meta= Location_span.empty} )
                    ; meta= Location_span.empty }
                  , None )
            ; meta= Location_span.empty } ] } in
  let mir = block_fixing mir in
  print_s [%sexp (mir : Program.Typed.t)];
  [%expect
    {|
      ((functions_block ()) (input_vars ()) (prepare_data ())
       (log_prob
        (((pattern
           (IfElse
            ((pattern (Lit Int 0))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (While
               ((pattern (Lit Int 0))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern (Block ())) (meta <opaque>))))
             (meta <opaque>))
            ()))
          (meta <opaque>))))
       (reverse_mode_log_prob ())
       (generate_quantities
        (((pattern
           (IfElse
            ((pattern
              (FunApp (Operator PNot)
               (((pattern
                  (EOr
                   ((pattern (Var emit_transformed_parameters__))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   ((pattern (Var emit_generated_quantities__))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Return ())) (meta <opaque>)) ()))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator PNot)
               (((pattern (Var emit_generated_quantities__))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Return ())) (meta <opaque>)) ()))
          (meta <opaque>))))
       (transform_inits ()) (unconstrain_array ()) (output_vars ()) (prog_name "")
       (prog_path "")) |}]

let%expect_test "one-step loop unrolling" =
  let mir =
    reset_and_mir_of_string
      {|
      transformed data {
        int x;
        for (i in x:6) print("hello");
        while (1<2) print("goodbye");
        for (i in 1:1) for (j in 2:2) print("nested");
      }
      |}
  in
  let mir = one_step_loop_unrolling mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      prepare_data {
        data int x;
        if((6 >= x)) {
          FnPrint__("hello");
          for(i in (x + 1):6) {
            FnPrint__("hello");
          }
        }
        if((1 < 2)) {
          FnPrint__("goodbye");
          while((1 < 2)) FnPrint__("goodbye");
        }
        if((1 >= 1)) {
          if((2 >= 2)) {
            FnPrint__("nested");
            for(j in (2 + 1):2) {
              FnPrint__("nested");
            }
          }
          for(i in (1 + 1):1) {
            if((2 >= 2)) {
              FnPrint__("nested");
              for(j in (2 + 1):2) {
                FnPrint__("nested");
              }
            }
          }
        }
      }



      generate_quantities {
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        if(!(emit_generated_quantities__)) return;
      } |}]

let%expect_test "adlevel_optimization" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters {
        real w;
      }
      transformed parameters {
        {
          int x;
          real y;
          real z;
          real z_data;
          if (1 > 2)
            y = y + x;
          else
            y = y + w;
          if (2 > 1)
            z = y;
          if (3 > 1)
            z_data = x;
          print(z);
          print(z_data);
        }
      }
      |}
  in
  let mir = optimize_ad_levels mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        real w;
        {
          data int x;
          real y;
          real z;
          data real z_data;
          if((1 > 2)) y = (y + promote(x, real, data)); else y = (y + w);
          if((2 > 1)) z = y;
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
      }


      generate_quantities {
        data real w;
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        {
          data int x;
          data real y;
          data real z;
          data real z_data;
          if((1 > 2)) y = (y + promote(x, real, data)); else y = (y + w);
          if((2 > 1)) z = y;
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
        if(!(emit_generated_quantities__)) return;
      }


      output_vars {
        parameters real w; //real
      } |}]

let%expect_test "adlevel_optimization expressions" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters {
        real w;
      }
      transformed parameters {
        {
          int x;
          real y;
          real z;
          real z_data;
          if (1 > 2)
            y = y + x;
          else
            y = y + w;
          if (2 > 1)
            z = y;
          if (3 > 1)
            z_data = x;
          print(z);
          print(z_data);
        }
      }
      |}
  in
  let mir = optimize_ad_levels mir in
  print_s [%sexp (mir.log_prob : Stmt.Located.t list)];
  [%expect
    {|
    (((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id w) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Block
        (((pattern
           (Decl (decl_adtype DataOnly) (decl_id x) (decl_type (Sized SInt))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id y) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id z) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype DataOnly) (decl_id z_data)
            (decl_type (Sized SReal)) (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator Greater)
               (((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 2))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Assignment ((LVariable y) ()) UReal
               ((pattern
                 (FunApp (Operator Plus)
                  (((pattern (Var y))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (Promotion
                      ((pattern (Var x))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      UReal DataOnly))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            (((pattern
               (Assignment ((LVariable y) ()) UReal
                ((pattern
                  (FunApp (Operator Plus)
                   (((pattern (Var y))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern (Var w))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator Greater)
               (((pattern (Lit Int 2))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Assignment ((LVariable z) ()) UReal
               ((pattern (Var y))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ()))
          (meta <opaque>))
         ((pattern
           (IfElse
            ((pattern
              (FunApp (Operator Greater)
               (((pattern (Lit Int 3))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Assignment ((LVariable z_data) ()) UReal
               ((pattern
                 (Promotion
                  ((pattern (Var x))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  UReal DataOnly))
                (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
             (meta <opaque>))
            ()))
          (meta <opaque>))
         ((pattern
           (NRFunApp (CompilerInternal FnPrint)
            (((pattern (Var z))
              (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
          (meta <opaque>))
         ((pattern
           (NRFunApp (CompilerInternal FnPrint)
            (((pattern (Var z_data))
              (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
          (meta <opaque>)))))
      (meta <opaque>)))
    |}]

let%expect_test "adlevel_optimization 2" =
  let mir =
    reset_and_mir_of_string
      {|
      parameters {
        real w;
      }
      transformed parameters {
        real w_trans = 1;
        {
          int x;
          array[2] real y;
          real z;
          real z_data;
          if (1 > 2)
            y[1] = y[1] + x;
          else
            y[2] = y[2] + w;
          if (2 > 1)
            z = y[1];
          if (3 > 1)
            z_data = x;
          print(z);
          print(z_data);
        }
      }
      |}
  in
  let mir = optimize_ad_levels mir in
  Fmt.str "@[<v>%a@]" Program.Typed.pp mir |> print_endline;
  [%expect
    {|
      log_prob {
        real w;
        data real w_trans;
        w_trans = promote(1, real, data);
        {
          data int x;
          array[real, 2] y;
          real z;
          data real z_data;
          if((1 > 2)) y[1] = (y[1] + promote(x, real, data)); else y[2] = (y[2] + w);
          if((2 > 1)) z = y[1];
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
      }


      generate_quantities {
        data real w;
        data real w_trans;
        if(!(emit_transformed_parameters__ || emit_generated_quantities__)) return;
        w_trans = promote(1, real, data);
        {
          data int x;
          data array[real, 2] y;
          data real z;
          data real z_data;
          if((1 > 2)) y[1] = (y[1] + promote(x, real, data)); else y[2] = (y[2] + w);
          if((2 > 1)) z = y[1];
          if((3 > 1)) z_data = promote(x, real, data);
          FnPrint__(z);
          FnPrint__(z_data);
        }
        if(!(emit_generated_quantities__)) return;
      }


      output_vars {
        parameters real w; //real
        transformed_parameters real w_trans; //real
      } |}]

let%expect_test "Mapping acts recursively" =
  let from = Expr.Helpers.variable "x" in
  let into = Expr.Helpers.variable "y" in
  let unpattern p = {Stmt.pattern= p; meta= Location_span.empty} in
  let s =
    Stmt.Pattern.NRFunApp
      ( CompilerInternal (FnWriteParam {var= from; unconstrain_opt= None})
      , [from] ) in
  let m = ExprMap.of_list [(from, into)] in
  let s' = expr_subst_stmt_base m s in
  Fmt.str "@[<v>%a@]" Stmt.Located.pp (unpattern s') |> print_endline;
  [%expect {| (FnWriteParam(unconstrain_opt())(var y))__(y); |}]
