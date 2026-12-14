  $ stanc --debug-transformed-mir mother.stan
  warning: Unreachable statement found, is this intended?
      ┌─ mother.stan:88:5
   84 │      // nested while
   85 │      while (1) while (0) break;
      │             - endless loop
   86 │  
   87 │      // nested for
   88 │      while (1) {
      │      ^ Never reached
   89 │        for (i in 1 : 10)
  ((functions_block
    (((fdrt (ReturnType UInt)) (fdname foo) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable n UInt))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (IfElse
               ((pattern
                 (FunApp (Operator Equals)
                  (((pattern (Var n))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (Return
                      (((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                    (meta <opaque>)))))
                (meta <opaque>))
               ()))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern
                  (FunApp (Operator Times)
                   (((pattern (Var n))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern
                      (FunApp (UserDefined foo FnPlain)
                       (((pattern
                          (FunApp (Operator Minus)
                           (((pattern (Var n))
                             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                            ((pattern (Lit Int 1))
                             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray UReal))) (fdname sho) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable t UReal) (AutoDiffable y (UArray UReal))
        (AutoDiffable theta (UArray UReal)) (DataOnly x (UArray UReal))
        (DataOnly x_int (UArray UInt))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id dydt)
               (decl_type
                (Sized
                 (SArray SReal
                  ((pattern (Lit Int 2))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable dydt)
                ((Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (UArray UReal)
               ((pattern
                 (Indexed
                  ((pattern (Var y))
                   (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                  ((Single
                    ((pattern (Lit Int 2))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable dydt)
                ((Single
                  ((pattern (Lit Int 2))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (UArray UReal)
               ((pattern
                 (FunApp (Operator Minus)
                  (((pattern
                     (FunApp (Operator PMinus)
                      (((pattern
                         (Indexed
                          ((pattern (Var y))
                           (meta
                            ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                          ((Single
                            ((pattern (Lit Int 1))
                             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (FunApp (Operator Times)
                      (((pattern
                         (Indexed
                          ((pattern (Var theta))
                           (meta
                            ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                          ((Single
                            ((pattern (Lit Int 1))
                             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern
                         (Indexed
                          ((pattern (Var y))
                           (meta
                            ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                          ((Single
                            ((pattern (Lit Int 2))
                             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern (Var dydt))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_bar0) (fdsuffix FnPlain) (fdargs ())
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern (Lit Real 0.0))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_bar1) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable x UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern (Lit Real 1.0))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_bar2) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable x UReal) (AutoDiffable y UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern (Lit Real 2.0))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_lpmf) (fdsuffix (FnDist Mass Normalized))
      (fdargs ((AutoDiffable y UInt) (AutoDiffable lambda UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern (Lit Real 1.0))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_lcdf) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable y UInt) (AutoDiffable lambda UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern (Lit Real 1.0))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_lccdf) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable y UInt) (AutoDiffable lambda UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern (Lit Real 1.0))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_rng) (fdsuffix FnRng)
      (fdargs ((AutoDiffable mu UReal) (AutoDiffable sigma UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (FunApp (StanLib normal_rng FnRng)
                   (((pattern (Var mu))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern (Var sigma))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt Void) (fdname unit_normal_lp) (fdsuffix FnTarget)
      (fdargs ((AutoDiffable u UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (TargetPE
               ((pattern
                 (FunApp (StanLib normal_lpdf (FnDist Density Normalized))
                  (((pattern (Var u))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (Promotion
                      ((pattern (Lit Int 0))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      UReal DataOnly))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   ((pattern
                     (Promotion
                      ((pattern (Lit Int 1))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      UReal DataOnly))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (TargetPE
               ((pattern
                 (FunApp (StanLib uniform_lpdf (FnDist Density Unnormalized))
                  (((pattern (Var u))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (Promotion
                      ((pattern
                        (FunApp (Operator PMinus)
                         (((pattern (Lit Int 100))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      UReal DataOnly))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                   ((pattern
                     (Promotion
                      ((pattern (Lit Int 100))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      UReal DataOnly))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UInt)) (fdname foo_1) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable a UInt))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern (Block (((pattern Break) (meta <opaque>))))) (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 0))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern (Block (((pattern Continue) (meta <opaque>))))) (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (For (loopvar i)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Lit Int 10))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern (Block (((pattern Break) (meta <opaque>))))) (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (For (loopvar i)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Lit Int 10))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern (Block (((pattern Continue) (meta <opaque>))))) (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id b) (decl_type (Sized SInt))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (Assignment ((LVariable b) ()) UInt
                      ((pattern (Lit Int 5))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                    (meta <opaque>))
                   ((pattern Break) (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (IfElse
                      ((pattern (Lit Int 0))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Block (((pattern Break) (meta <opaque>)))))
                       (meta <opaque>))
                      (((pattern
                         (Block
                          (((pattern
                             (IfElse
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              ((pattern (Block (((pattern Break) (meta <opaque>)))))
                               (meta <opaque>))
                              (((pattern (Block (((pattern Break) (meta <opaque>)))))
                                (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (While
                      ((pattern (Lit Int 0))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Block (((pattern Break) (meta <opaque>)))))
                       (meta <opaque>))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (For (loopvar i)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern (Lit Int 10))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (body
                       ((pattern (Block (((pattern Break) (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id vs)
                      (decl_type
                       (Sized
                        (SArray
                         (SArray SInt
                          ((pattern (Lit Int 3))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id z) (decl_type (Sized SInt))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (CompilerInternal FnLength)
                          (((pattern (Var vs))
                            (meta
                             ((type_ (UArray (UArray UInt))) (loc <opaque>)
                              (adlevel DataOnly)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (Block
                              (((pattern
                                 (Decl (decl_adtype DataOnly) (decl_id v)
                                  (decl_type (Unsized (UArray UInt))) (initialize Default)
                                  (decl_annotations ())))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable v) ()) (UArray UInt)
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var vs))
                                      (meta
                                       ((type_ (UArray (UArray UInt))) 
                                        (loc <opaque>) (adlevel DataOnly))))
                                     ((Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta
                                    ((type_ (UArray UInt)) (loc <opaque>)
                                     (adlevel DataOnly))))))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable z) ()) UInt
                                  ((pattern (Lit Int 0))
                                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                                (meta <opaque>))
                               ((pattern Break) (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (CompilerInternal FnLength)
                          (((pattern (Var vs))
                            (meta
                             ((type_ (UArray (UArray UInt))) (loc <opaque>)
                              (adlevel DataOnly)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (Block
                              (((pattern
                                 (Decl (decl_adtype DataOnly) (decl_id v)
                                  (decl_type (Unsized (UArray UInt))) (initialize Default)
                                  (decl_annotations ())))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable v) ()) (UArray UInt)
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var vs))
                                      (meta
                                       ((type_ (UArray (UArray UInt))) 
                                        (loc <opaque>) (adlevel DataOnly))))
                                     ((Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta
                                    ((type_ (UArray UInt)) (loc <opaque>)
                                     (adlevel DataOnly))))))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable z) ()) UInt
                                  ((pattern (Lit Int 0))
                                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                                (meta <opaque>))
                               ((pattern Continue) (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (CompilerInternal FnLength)
                          (((pattern (Var vs))
                            (meta
                             ((type_ (UArray (UArray UInt))) (loc <opaque>)
                              (adlevel DataOnly)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (Block
                              (((pattern
                                 (Decl (decl_adtype DataOnly) (decl_id v)
                                  (decl_type (Unsized (UArray UInt))) (initialize Default)
                                  (decl_annotations ())))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable v) ()) (UArray UInt)
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var vs))
                                      (meta
                                       ((type_ (UArray (UArray UInt))) 
                                        (loc <opaque>) (adlevel DataOnly))))
                                     ((Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta
                                    ((type_ (UArray UInt)) (loc <opaque>)
                                     (adlevel DataOnly))))))
                                (meta <opaque>))
                               ((pattern
                                 (For (loopvar idx1__)
                                  (lower
                                   ((pattern (Lit Int 1))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (upper
                                   ((pattern
                                     (FunApp (CompilerInternal FnLength)
                                      (((pattern (Var v))
                                        (meta
                                         ((type_ (UArray UInt)) (loc <opaque>)
                                          (adlevel DataOnly)))))))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (body
                                   ((pattern
                                     (Block
                                      (((pattern
                                         (Block
                                          (((pattern
                                             (Decl (decl_adtype DataOnly) 
                                              (decl_id vv) (decl_type (Unsized UInt))
                                              (initialize Default) (decl_annotations ())))
                                            (meta <opaque>))
                                           ((pattern
                                             (Assignment ((LVariable vv) ()) UInt
                                              ((pattern
                                                (Indexed
                                                 ((pattern (Var v))
                                                  (meta
                                                   ((type_ (UArray UInt)) 
                                                    (loc <opaque>) (adlevel DataOnly))))
                                                 ((Single
                                                   ((pattern (Var idx1__))
                                                    (meta
                                                     ((type_ UInt) (loc <opaque>)
                                                      (adlevel DataOnly))))))))
                                               (meta
                                                ((type_ UInt) (loc <opaque>)
                                                 (adlevel DataOnly))))))
                                            (meta <opaque>))
                                           ((pattern
                                             (Assignment ((LVariable z) ()) UInt
                                              ((pattern (Lit Int 0))
                                               (meta
                                                ((type_ UInt) (loc <opaque>)
                                                 (adlevel DataOnly))))))
                                            (meta <opaque>))
                                           ((pattern Break) (meta <opaque>)))))
                                        (meta <opaque>)))))
                                    (meta <opaque>)))))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable z) ()) UInt
                                  ((pattern (Lit Int 1))
                                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                                (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id z) (decl_type (Sized SReal))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id vs)
                      (decl_type
                       (Sized
                        (SMatrix AoS
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (StanLib rows FnPlain)
                          (((pattern (Var vs))
                            (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (For (loopvar idx2__)
                              (lower
                               ((pattern (Lit Int 1))
                                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                              (upper
                               ((pattern
                                 (FunApp (CompilerInternal FnLength)
                                  (((pattern
                                     (Indexed
                                      ((pattern (Var vs))
                                       (meta
                                        ((type_ UMatrix) (loc <opaque>)
                                         (adlevel AutoDiffable))))
                                      ((Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ URowVector) (loc <opaque>)
                                      (adlevel AutoDiffable)))))))
                                (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                              (body
                               ((pattern
                                 (Block
                                  (((pattern
                                     (Block
                                      (((pattern
                                         (Decl (decl_adtype AutoDiffable) 
                                          (decl_id v) (decl_type (Unsized UReal))
                                          (initialize Default) (decl_annotations ())))
                                        (meta <opaque>))
                                       ((pattern
                                         (Assignment ((LVariable v) ()) UReal
                                          ((pattern
                                            (Indexed
                                             ((pattern (Var vs))
                                              (meta
                                               ((type_ UMatrix) (loc <opaque>)
                                                (adlevel AutoDiffable))))
                                             ((Single
                                               ((pattern (Var idx1__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly)))))
                                              (Single
                                               ((pattern (Var idx2__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly))))))))
                                           (meta
                                            ((type_ UReal) (loc <opaque>)
                                             (adlevel AutoDiffable))))))
                                        (meta <opaque>))
                                       ((pattern
                                         (Assignment ((LVariable z) ()) UReal
                                          ((pattern
                                            (Promotion
                                             ((pattern (Lit Int 0))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))
                                             UReal AutoDiffable))
                                           (meta
                                            ((type_ UReal) (loc <opaque>)
                                             (adlevel AutoDiffable))))))
                                        (meta <opaque>))
                                       ((pattern Break) (meta <opaque>)))))
                                    (meta <opaque>)))))
                                (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (StanLib rows FnPlain)
                          (((pattern (Var vs))
                            (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (For (loopvar idx2__)
                              (lower
                               ((pattern (Lit Int 1))
                                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                              (upper
                               ((pattern
                                 (FunApp (CompilerInternal FnLength)
                                  (((pattern
                                     (Indexed
                                      ((pattern (Var vs))
                                       (meta
                                        ((type_ UMatrix) (loc <opaque>)
                                         (adlevel AutoDiffable))))
                                      ((Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ URowVector) (loc <opaque>)
                                      (adlevel AutoDiffable)))))))
                                (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                              (body
                               ((pattern
                                 (Block
                                  (((pattern
                                     (Block
                                      (((pattern
                                         (Decl (decl_adtype AutoDiffable) 
                                          (decl_id v) (decl_type (Unsized UReal))
                                          (initialize Default) (decl_annotations ())))
                                        (meta <opaque>))
                                       ((pattern
                                         (Assignment ((LVariable v) ()) UReal
                                          ((pattern
                                            (Indexed
                                             ((pattern (Var vs))
                                              (meta
                                               ((type_ UMatrix) (loc <opaque>)
                                                (adlevel AutoDiffable))))
                                             ((Single
                                               ((pattern (Var idx1__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly)))))
                                              (Single
                                               ((pattern (Var idx2__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly))))))))
                                           (meta
                                            ((type_ UReal) (loc <opaque>)
                                             (adlevel AutoDiffable))))))
                                        (meta <opaque>))
                                       ((pattern
                                         (Assignment ((LVariable z) ()) UReal
                                          ((pattern
                                            (Promotion
                                             ((pattern (Lit Real 3.1))
                                              (meta
                                               ((type_ UReal) (loc <opaque>)
                                                (adlevel DataOnly))))
                                             UReal AutoDiffable))
                                           (meta
                                            ((type_ UReal) (loc <opaque>)
                                             (adlevel AutoDiffable))))))
                                        (meta <opaque>))
                                       ((pattern Continue) (meta <opaque>)))))
                                    (meta <opaque>)))))
                                (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id z) (decl_type (Sized SReal))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id vs)
                      (decl_type
                       (Sized
                        (SVector AoS
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (CompilerInternal FnLength)
                          (((pattern (Var vs))
                            (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (Block
                              (((pattern
                                 (Decl (decl_adtype AutoDiffable) (decl_id v)
                                  (decl_type (Unsized UReal)) (initialize Default)
                                  (decl_annotations ())))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable v) ()) UReal
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var vs))
                                      (meta
                                       ((type_ UVector) (loc <opaque>)
                                        (adlevel AutoDiffable))))
                                     ((Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable z) ()) UReal
                                  ((pattern
                                    (Promotion
                                     ((pattern (Lit Int 0))
                                      (meta
                                       ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                                     UReal AutoDiffable))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern Break) (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (CompilerInternal FnLength)
                          (((pattern (Var vs))
                            (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (Block
                              (((pattern
                                 (Decl (decl_adtype AutoDiffable) (decl_id v)
                                  (decl_type (Unsized UReal)) (initialize Default)
                                  (decl_annotations ())))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable v) ()) UReal
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var vs))
                                      (meta
                                       ((type_ UVector) (loc <opaque>)
                                        (adlevel AutoDiffable))))
                                     ((Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable z) ()) UReal
                                  ((pattern
                                    (Promotion
                                     ((pattern (Lit Real 3.2))
                                      (meta
                                       ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                                     UReal AutoDiffable))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern Continue) (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id z) (decl_type (Sized SReal))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id vs)
                      (decl_type
                       (Sized
                        (SRowVector AoS
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (CompilerInternal FnLength)
                          (((pattern (Var vs))
                            (meta
                             ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (Block
                              (((pattern
                                 (Decl (decl_adtype AutoDiffable) (decl_id v)
                                  (decl_type (Unsized UReal)) (initialize Default)
                                  (decl_annotations ())))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable v) ()) UReal
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var vs))
                                      (meta
                                       ((type_ URowVector) (loc <opaque>)
                                        (adlevel AutoDiffable))))
                                     ((Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable z) ()) UReal
                                  ((pattern
                                    (Promotion
                                     ((pattern (Lit Int 0))
                                      (meta
                                       ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                                     UReal AutoDiffable))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern Break) (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>))
                   ((pattern
                     (For (loopvar idx1__)
                      (lower
                       ((pattern (Lit Int 1))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                      (upper
                       ((pattern
                         (FunApp (CompilerInternal FnLength)
                          (((pattern (Var vs))
                            (meta
                             ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable)))))
                      (body
                       ((pattern
                         (Block
                          (((pattern
                             (Block
                              (((pattern
                                 (Decl (decl_adtype AutoDiffable) (decl_id v)
                                  (decl_type (Unsized UReal)) (initialize Default)
                                  (decl_annotations ())))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable v) ()) UReal
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var vs))
                                      (meta
                                       ((type_ URowVector) (loc <opaque>)
                                        (adlevel AutoDiffable))))
                                     ((Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern
                                 (Assignment ((LVariable z) ()) UReal
                                  ((pattern
                                    (Promotion
                                     ((pattern (Lit Real 3.3))
                                      (meta
                                       ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                                     UReal AutoDiffable))
                                   (meta
                                    ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                (meta <opaque>))
                               ((pattern Continue) (meta <opaque>)))))
                            (meta <opaque>)))))
                        (meta <opaque>)))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (While
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               ((pattern
                 (Block
                  (((pattern
                     (Decl (decl_adtype AutoDiffable) (decl_id b) (decl_type (Sized SInt))
                      (initialize Default) (decl_annotations ())))
                    (meta <opaque>))
                   ((pattern
                     (Assignment ((LVariable b) ()) UInt
                      ((pattern (Lit Int 5))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                    (meta <opaque>))
                   ((pattern
                     (Block
                      (((pattern
                         (Decl (decl_adtype AutoDiffable) (decl_id c)
                          (decl_type (Sized SInt)) (initialize Default)
                          (decl_annotations ())))
                        (meta <opaque>))
                       ((pattern
                         (Assignment ((LVariable c) ()) UInt
                          ((pattern (Lit Int 6))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                        (meta <opaque>))
                       ((pattern Break) (meta <opaque>)))))
                    (meta <opaque>)))))
                (meta <opaque>))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern (Lit Int 0))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UInt)) (fdname foo_2) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable a UInt))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id vs)
               (decl_type
                (Sized
                 (SArray SInt
                  ((pattern (Lit Int 2))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id y) (decl_type (Sized SInt))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern
                  (FunApp (CompilerInternal FnLength)
                   (((pattern (Var vs))
                     (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (Block
                       (((pattern
                          (Decl (decl_adtype DataOnly) (decl_id v)
                           (decl_type (Unsized UInt)) (initialize Default)
                           (decl_annotations ())))
                         (meta <opaque>))
                        ((pattern
                          (Assignment ((LVariable v) ()) UInt
                           ((pattern
                             (Indexed
                              ((pattern (Var vs))
                               (meta
                                ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                         (meta <opaque>))
                        ((pattern
                          (Assignment ((LVariable y) ()) UInt
                           ((pattern (Var v))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern (Lit Int 0))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray UReal))) (fdname foo_3) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable t UReal) (AutoDiffable n UInt))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (FunApp (StanLib rep_array FnPlain)
                   (((pattern (Var t))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern (Var n))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_lp) (fdsuffix FnTarget)
      (fdargs ((AutoDiffable x UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (FunApp (Operator Plus)
                   (((pattern (Var x))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern (FunApp (StanLib target FnTarget) ()))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt Void) (fdname foo_4) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable x (UArray UReal)))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (NRFunApp (CompilerInternal FnReject)
               (((pattern (Lit Str "user-specified rejection"))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Indexed
                   ((pattern (Var x))
                    (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                   ((Single
                     ((pattern (Lit Int 1))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Lit Str "; "))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Var x))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname relative_diff) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable x UReal) (AutoDiffable y UReal) (AutoDiffable max_ UReal)
        (AutoDiffable min_ UReal)))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id abs_diff) (decl_type (Sized SReal))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id avg_scale)
               (decl_type (Sized SReal)) (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment ((LVariable abs_diff) ()) UReal
               ((pattern
                 (FunApp (StanLib abs FnPlain)
                  (((pattern
                     (FunApp (Operator Minus)
                      (((pattern (Var x))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern (Var y))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Assignment ((LVariable avg_scale) ()) UReal
               ((pattern
                 (FunApp (Operator Divide)
                  (((pattern
                     (FunApp (Operator Plus)
                      (((pattern
                         (FunApp (StanLib abs FnPlain)
                          (((pattern (Var x))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern
                         (FunApp (StanLib abs FnPlain)
                          (((pattern (Var y))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (Promotion
                      ((pattern (Lit Int 2))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      UReal DataOnly))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (IfElse
               ((pattern
                 (FunApp (Operator Greater)
                  (((pattern
                     (FunApp (Operator Divide)
                      (((pattern (Var abs_diff))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern (Var avg_scale))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern (Var max_))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable))))
               ((pattern
                 (Block
                  (((pattern
                     (NRFunApp (CompilerInternal FnReject)
                      (((pattern (Lit Str "user-specified rejection, difference above "))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                       ((pattern (Var max_))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern (Lit Str " x:"))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                       ((pattern (Var x))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern (Lit Str " y:"))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                       ((pattern (Var y))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta <opaque>)))))
                (meta <opaque>))
               ()))
             (meta <opaque>))
            ((pattern
              (IfElse
               ((pattern
                 (FunApp (Operator Less)
                  (((pattern
                     (FunApp (Operator Divide)
                      (((pattern (Var abs_diff))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern (Var avg_scale))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern (Var min_))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                (meta ((type_ UInt) (loc <opaque>) (adlevel AutoDiffable))))
               ((pattern
                 (Block
                  (((pattern
                     (NRFunApp (CompilerInternal FnReject)
                      (((pattern (Lit Str "user-specified rejection, difference below "))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                       ((pattern (Var min_))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern (Lit Str " x:"))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                       ((pattern (Var x))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                       ((pattern (Lit Str " y:"))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                       ((pattern (Var y))
                        (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                    (meta <opaque>)))))
                (meta <opaque>))
               ()))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern
                  (FunApp (Operator Divide)
                   (((pattern (Var abs_diff))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern (Var avg_scale))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UVector)) (fdname foo_5) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable shared_params UVector) (AutoDiffable job_params UVector)
        (DataOnly data_r (UArray UReal)) (DataOnly data_i (UArray UInt))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern
                     (FunApp (Operator Transpose)
                      (((pattern
                         (FunApp (CompilerInternal FnMakeRowVec)
                          (((pattern
                             (Promotion
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 2))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
                    (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_five_args) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable x1 UReal) (AutoDiffable x2 UReal) (AutoDiffable x3 UReal)
        (AutoDiffable x4 UReal) (AutoDiffable x5 UReal)))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var x1))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname foo_five_args_lp) (fdsuffix FnTarget)
      (fdargs
       ((AutoDiffable x1 UReal) (AutoDiffable x2 UReal) (AutoDiffable x3 UReal)
        (AutoDiffable x4 UReal) (AutoDiffable x5 UReal) (AutoDiffable x6 UReal)))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var x1))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UMatrix)) (fdname covsqrt2corsqrt) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable mat UMatrix) (AutoDiffable invert UInt))) 
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype DataOnly) (decl_id o_1dim__) (decl_type (Sized SInt))
               (initialize
                (Assign
                 ((pattern
                   (FunApp (StanLib rows FnPlain)
                    (((pattern (Var mat))
                      (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (NRFunApp (CompilerInternal FnValidateSize)
               (((pattern (Lit Str o))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Str "rows(mat)"))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Var o_1dim__))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>))
            ((pattern
              (Decl (decl_adtype DataOnly) (decl_id o_2dim__) (decl_type (Sized SInt))
               (initialize
                (Assign
                 ((pattern
                   (FunApp (StanLib cols FnPlain)
                    (((pattern (Var mat))
                      (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (NRFunApp (CompilerInternal FnValidateSize)
               (((pattern (Lit Str o))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Str "cols(mat)"))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Var o_2dim__))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>))
            ((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id o)
               (decl_type
                (Sized
                 (SMatrix AoS
                  ((pattern (Var o_1dim__))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Var o_2dim__))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment ((LVariable o) ()) UMatrix
               ((pattern (Var mat))
                (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable o)
                ((Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               UMatrix
               ((pattern
                 (Indexed
                  ((pattern (Var o))
                   (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))
                  ((Single
                    ((pattern (Lit Int 2))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable o)
                ((Between
                  ((pattern (Lit Int 3))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Lit Int 4))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               UMatrix
               ((pattern
                 (Indexed
                  ((pattern (Var o))
                   (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))
                  ((Between
                    ((pattern (Lit Int 1))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern (Lit Int 2))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern (Var o))
                 (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt Void) (fdname f0) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (NRFunApp (CompilerInternal FnPrint)
               (((pattern (Lit Str hi))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UInt)) (fdname f1) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray UInt))) (fdname f2) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a2))
                 (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray (UArray UInt)))) (fdname f3) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a3))
                 (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UReal)) (fdname f4) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a4))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray UReal))) (fdname f5) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a5))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray (UArray UReal)))) (fdname f6) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a6))
                 (meta
                  ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UVector)) (fdname f7) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a7))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray UVector))) (fdname f8) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a8))
                 (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray (UArray UVector)))) (fdname f9) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a9))
                 (meta
                  ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UMatrix)) (fdname f10) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a10))
                 (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray UMatrix))) (fdname f11) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a11))
                 (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType (UArray (UArray UMatrix)))) (fdname f12) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable a1 UInt) (AutoDiffable a2 (UArray UInt))
        (AutoDiffable a3 (UArray (UArray UInt))) (AutoDiffable a4 UReal)
        (AutoDiffable a5 (UArray UReal)) (AutoDiffable a6 (UArray (UArray UReal)))
        (AutoDiffable a7 UVector) (AutoDiffable a8 (UArray UVector))
        (AutoDiffable a9 (UArray (UArray UVector))) (AutoDiffable a10 UMatrix)
        (AutoDiffable a11 (UArray UMatrix)) (AutoDiffable a12 (UArray (UArray UMatrix)))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern (Var a12))
                 (meta
                  ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt Void) (fdname foo_6) (fdsuffix FnPlain) (fdargs ()) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id a) (decl_type (Sized SInt))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id b) (decl_type (Sized SReal))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id c)
               (decl_type
                (Sized
                 (SArray
                  (SArray SReal
                   ((pattern (Lit Int 30))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                  ((pattern (Lit Int 20))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id ar_mat)
               (decl_type
                (Sized
                 (SArray
                  (SArray
                   (SMatrix AoS
                    ((pattern (Lit Int 40))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern (Lit Int 50))
                     (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                   ((pattern (Lit Int 70))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                  ((pattern (Lit Int 60))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable ar_mat)
                ((Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                 (Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                 (Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                 (Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (UArray (UArray UMatrix))
               ((pattern (Var b))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UMatrix)) (fdname matfoo) (fdsuffix FnPlain) (fdargs ())
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (FunApp (CompilerInternal FnMakeRowVec)
                   (((pattern
                      (FunApp (CompilerInternal FnMakeRowVec)
                       (((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 2))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 4))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 5))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 6))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 7))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 8))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 9))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 10))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                     (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern
                      (FunApp (CompilerInternal FnMakeRowVec)
                       (((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 2))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 4))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 5))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 6))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 7))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 8))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 9))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 10))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                     (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))
                    ((pattern
                      (FunApp (CompilerInternal FnMakeRowVec)
                       (((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 2))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 4))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 5))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 6))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 7))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 8))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 9))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 10))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           UReal AutoDiffable))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                     (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UVector)) (fdname vecfoo) (fdsuffix FnPlain) (fdargs ())
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Return
               (((pattern
                  (Promotion
                   ((pattern
                     (FunApp (Operator Transpose)
                      (((pattern
                         (FunApp (CompilerInternal FnMakeRowVec)
                          (((pattern
                             (Promotion
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 2))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 4))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 5))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 6))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 7))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 8))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 9))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 10))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
                    (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
                   UReal AutoDiffable))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UVector)) (fdname vecmufoo) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable mu UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id l)
               (decl_type
                (Sized
                 (SVector AoS
                  ((pattern (Lit Int 10))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment ((LVariable l) ()) UVector
               ((pattern
                 (FunApp (Operator Times)
                  (((pattern (Var mu))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern (FunApp (UserDefined vecfoo FnPlain) ()))
                    (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern (Var l))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UVector)) (fdname vecmubar) (fdsuffix FnPlain)
      (fdargs ((AutoDiffable mu UReal))) (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id l)
               (decl_type
                (Sized
                 (SVector AoS
                  ((pattern (Lit Int 10))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment ((LVariable l) ()) UVector
               ((pattern
                 (FunApp (Operator Times)
                  (((pattern (Var mu))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (FunApp (Operator Transpose)
                      (((pattern
                         (FunApp (CompilerInternal FnMakeRowVec)
                          (((pattern
                             (Promotion
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 2))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 4))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 5))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 6))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 7))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 8))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 9))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern
                             (Promotion
                              ((pattern (Lit Int 10))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              UReal DataOnly))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
                    (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern
                  (Indexed
                   ((pattern (Var l))
                    (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                   ((MultiIndex
                     ((pattern
                       (FunApp (CompilerInternal FnMakeArray)
                        (((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 2))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UVector)) (fdname algebra_system) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable x UVector) (AutoDiffable y UVector) (AutoDiffable dat (UArray UReal))
        (AutoDiffable dat_int (UArray UInt))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id f_x)
               (decl_type
                (Sized
                 (SVector AoS
                  ((pattern (Lit Int 2))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable f_x)
                ((Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               UVector
               ((pattern
                 (FunApp (Operator Minus)
                  (((pattern
                     (Indexed
                      ((pattern (Var x))
                       (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                      ((Single
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (Indexed
                      ((pattern (Var y))
                       (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                      ((Single
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable f_x)
                ((Single
                  ((pattern (Lit Int 2))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               UVector
               ((pattern
                 (FunApp (Operator Minus)
                  (((pattern
                     (Indexed
                      ((pattern (Var x))
                       (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                      ((Single
                        ((pattern (Lit Int 2))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                   ((pattern
                     (Indexed
                      ((pattern (Var y))
                       (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                      ((Single
                        ((pattern (Lit Int 2))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern (Var f_x))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))
     ((fdrt (ReturnType UVector)) (fdname binomialf) (fdsuffix FnPlain)
      (fdargs
       ((AutoDiffable phi UVector) (AutoDiffable theta UVector)
        (DataOnly x_r (UArray UReal)) (DataOnly x_i (UArray UInt))))
      (fdannotations ())
      (fdbody
       (((pattern
          (Block
           (((pattern
              (Decl (decl_adtype AutoDiffable) (decl_id lpmf)
               (decl_type
                (Sized
                 (SVector AoS
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (initialize Default) (decl_annotations ())))
             (meta <opaque>))
            ((pattern
              (Assignment
               ((LVariable lpmf)
                ((Single
                  ((pattern (Lit Int 1))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               UVector
               ((pattern
                 (Promotion
                  ((pattern (Lit Real 0.0))
                   (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                  UReal AutoDiffable))
                (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
             (meta <opaque>))
            ((pattern
              (Return
               (((pattern (Var lpmf))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta <opaque>)))))
         (meta <opaque>))))
      (fdloc <opaque>))))
   (input_vars
    ((N <opaque> SInt) (M <opaque> SInt) (K <opaque> SInt)
     (d_int_1d_ar <opaque>
      (SArray SInt
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_int_3d_ar <opaque>
      (SArray
       (SArray
        (SArray SInt
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (J <opaque> SReal)
     (d_real_1d_ar <opaque>
      (SArray SReal
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_real_3d_ar <opaque>
      (SArray
       (SArray
        (SArray SReal
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_vec <opaque>
      (SVector AoS
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_1d_vec <opaque>
      (SArray
       (SVector AoS
        ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_3d_vec <opaque>
      (SArray
       (SArray
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_row_vec <opaque>
      (SRowVector AoS
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_1d_row_vec <opaque>
      (SArray
       (SRowVector AoS
        ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_3d_row_vec <opaque>
      (SArray
       (SArray
        (SArray
         (SRowVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_ar_mat <opaque>
      (SArray
       (SArray
        (SMatrix AoS
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_simplex <opaque>
      (SVector AoS
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_1d_simplex <opaque>
      (SArray
       (SVector AoS
        ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_3d_simplex <opaque>
      (SArray
       (SArray
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_cfcov_54 <opaque>
      (SMatrix AoS
       ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
       ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_cfcov_33 <opaque>
      (SMatrix AoS
       ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
       ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_cfcov_33_ar <opaque>
      (SArray
       (SMatrix AoS
        ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
        ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_int <opaque> SInt)
     (d_int_array <opaque>
      (SArray SInt
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_int_array_2d <opaque>
      (SArray
       (SArray SInt
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_int_array_3d <opaque>
      (SArray
       (SArray
        (SArray SInt
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_real <opaque> SReal)
     (d_real_array <opaque>
      (SArray SReal
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_real_array_2d <opaque>
      (SArray
       (SArray SReal
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_real_array_3d <opaque>
      (SArray
       (SArray
        (SArray SReal
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_matrix <opaque>
      (SMatrix AoS
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_matrix_array <opaque>
      (SArray
       (SMatrix AoS
        ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
        ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_matrix_array_2d <opaque>
      (SArray
       (SArray
        (SMatrix AoS
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_matrix_array_3d <opaque>
      (SArray
       (SArray
        (SArray
         (SMatrix AoS
          ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_vector <opaque>
      (SVector AoS
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_vector_array <opaque>
      (SArray
       (SVector AoS
        ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_vector_array_2d <opaque>
      (SArray
       (SArray
        (SVector AoS
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_vector_array_3d <opaque>
      (SArray
       (SArray
        (SArray
         (SVector AoS
          ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_row_vector <opaque>
      (SRowVector AoS
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_row_vector_array <opaque>
      (SArray
       (SRowVector AoS
        ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_row_vector_array_2d <opaque>
      (SArray
       (SArray
        (SRowVector AoS
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
     (d_row_vector_array_3d <opaque>
      (SArray
       (SArray
        (SArray
         (SRowVector AoS
          ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
       ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
   (prepare_data
    (((pattern
       (Decl (decl_adtype DataOnly) (decl_id pos__) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable pos__) ()) UInt
        ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id N) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name N)
          (var ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id M) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name M)
          (var ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id K) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name K)
          (var ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern
              (FunApp (Operator Times)
               (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name K)
          (var ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern
           (FunApp (Operator Times)
            (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_int_1d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_int_1d_ar)
        (decl_type
         (Sized
          (SArray SInt
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_int_1d_ar))
          (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int_1d_ar))
          (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name d_int_1d_ar)
          (var
           ((pattern (Var d_int_1d_ar))
            (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_int_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_int_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_int_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_int_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SInt
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_int_3d_ar))
          (meta
           ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int_3d_ar))
          (meta
           ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name d_int_3d_ar)
          (var
           ((pattern (Var d_int_3d_ar))
            (meta
             ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id J) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var J)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str J)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern
              (FunApp (Operator PMinus)
               (((pattern (Lit Real 2.0))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
          (var_name J)
          (var
           ((pattern (Var J)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern
           (FunApp (Operator PMinus)
            (((pattern (Lit Real 2.0))
              (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Real 2.0))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
          (var_name J)
          (var
           ((pattern (Var J)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Real 2.0))
          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_real_1d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_real_1d_ar))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_real_1d_ar))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_real_3d_ar))
          (meta
           ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_real_3d_ar))
          (meta
           ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_vec)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_vec))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_1d_vec))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_1d_vec))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_3d_vec))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_3d_vec))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_row_vec))
          (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_row_vec))
          (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_1d_row_vec))
          (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_1d_row_vec))
          (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_3d_row_vec))
          (meta
           ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
            (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_3d_row_vec))
          (meta
           ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
            (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_ar_mat))
          (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_ar_mat))
          (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name d_ar_mat)
          (var
           ((pattern (Var d_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name d_ar_mat)
          (var
           ((pattern (Var d_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_simplex))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_simplex))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name d_simplex)
          (var
           ((pattern (Var d_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_1d_simplex))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_1d_simplex))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name d_1d_simplex)
          (var
           ((pattern (Var d_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_3d_simplex))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_3d_simplex))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name d_3d_simplex)
          (var
           ((pattern (Var d_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_cfcov_54))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_cfcov_54))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name d_cfcov_54)
          (var
           ((pattern (Var d_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_cfcov_33))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_cfcov_33))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name d_cfcov_33)
          (var
           ((pattern (Var d_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_cfcov_33_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_cfcov_33_ar))
          (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_cfcov_33_ar))
          (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name d_cfcov_33_ar)
          (var
           ((pattern (Var d_cfcov_33_ar))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_int) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_int_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_int_array)
        (decl_type
         (Sized
          (SArray SInt
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_int_array))
          (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int_array))
          (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_int_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_int_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray SInt
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_int_array_2d))
          (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int_array_2d))
          (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_int_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_int_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SInt
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_int_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_real) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_real)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_real))
          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_real_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_real_array)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_real_array))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_real_array))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_real_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_real_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray SReal
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_real_array_2d))
          (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_real_array_2d))
          (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_real_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_real_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_real_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_real_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_matrix)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_matrix))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_matrix))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_matrix_array)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_matrix_array))
          (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_matrix_array))
          (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_matrix_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_matrix_array_2d))
          (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_matrix_array_2d))
          (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_matrix_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_matrix_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SMatrix AoS
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_matrix_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_matrix_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vector))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_vector)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_vector))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_vector))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_vector_array)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_vector_array))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_vector_array))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_vector_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SVector AoS
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_vector_array_2d))
          (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_vector_array_2d))
          (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_vector_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_vector_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_vector_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vector))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_row_vector)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_row_vector))
          (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_row_vector))
          (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_row_vector_array)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_row_vector_array))
          (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_row_vector_array))
          (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_row_vector_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SRowVector AoS
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_row_vector_array_2d))
          (meta ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_row_vector_array_2d))
          (meta ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str d_row_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id d_row_vector_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var d_row_vector_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
            (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_row_vector_array_3d))
          (meta
           ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
            (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_int) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_1d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_1d)
        (decl_type
         (Sized
          (SArray SInt
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_1dk))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_1dk)
        (decl_type
         (Sized
          (SArray SInt
           ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_1dk) ()) (UArray UInt)
        ((pattern
          (FunApp (StanLib rep_array FnPlain)
           (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_a) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_a) ()) UInt
        ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_b) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_b) ()) UReal
        ((pattern
          (FunApp (Operator Times)
           (((pattern
              (Promotion
               ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var J)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_c) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_c) ()) UReal
        ((pattern
          (FunApp (UserDefined foo_bar1 FnPlain)
           (((pattern (Var td_b)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str td_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id td_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id x)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id y)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id dat)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id dat_int)
        (decl_type
         (Sized
          (SArray SInt
           ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id x_r)
        (decl_type
         (Sized
          (SArray
           (SArray SReal
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id x_i)
        (decl_type
         (Sized
          (SArray
           (SArray SInt
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_int) ()) UInt
        ((pattern
          (EOr
           ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_int) ()) UInt
        ((pattern
          (EAnd
           ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar m)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar n)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 5))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable td_ar_mat)
                                         ((Single
                                           ((pattern (Var m))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var n))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var i))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var j))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        (UArray (UArray UMatrix))
                                        ((pattern (Lit Real 0.4))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (Assignment
                ((LVariable td_simplex)
                 ((Single
                   ((pattern (Var i))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                UVector
                ((pattern
                  (FunApp (Operator Divide)
                   (((pattern (Lit Real 1.0))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern
                      (Promotion
                       ((pattern (Var N))
                        (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                       UReal DataOnly))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
              (meta <opaque>))
             ((pattern
               (For (loopvar n)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Assignment
                        ((LVariable td_1d_simplex)
                         ((Single
                           ((pattern (Var n))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                          (Single
                           ((pattern (Var i))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                        (UArray UVector)
                        ((pattern
                          (FunApp (Operator Divide)
                           (((pattern (Lit Real 1.0))
                             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                            ((pattern
                              (Promotion
                               ((pattern (Var N))
                                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                               UReal DataOnly))
                             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                      (meta <opaque>))
                     ((pattern
                       (For (loopvar m)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar k)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var K))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable td_3d_simplex)
                                         ((Single
                                           ((pattern (Var n))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var m))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var k))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var i))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        (UArray (UArray (UArray UVector)))
                                        ((pattern
                                          (FunApp (Operator Divide)
                                           (((pattern (Lit Real 1.0))
                                             (meta
                                              ((type_ UReal) (loc <opaque>)
                                               (adlevel DataOnly))))
                                            ((pattern
                                              (Promotion
                                               ((pattern (Var N))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly))))
                                               UReal DataOnly))
                                             (meta
                                              ((type_ UReal) (loc <opaque>)
                                               (adlevel DataOnly)))))))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Decl (decl_adtype DataOnly) (decl_id l_mat)
                        (decl_type
                         (Sized
                          (SMatrix AoS
                           ((pattern (Lit Int 2))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           ((pattern (Lit Int 3))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                        (initialize Default) (decl_annotations ())))
                      (meta <opaque>))
                     ((pattern
                       (Assignment ((LVariable l_mat) ()) UMatrix
                        ((pattern
                          (Indexed
                           ((pattern (Var d_ar_mat))
                            (meta
                             ((type_ (UArray (UArray UMatrix))) (loc <opaque>)
                              (adlevel DataOnly))))
                           ((Single
                             ((pattern (Var i))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                            (Single
                             ((pattern (Var j))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
                      (meta <opaque>))
                     ((pattern
                       (NRFunApp (CompilerInternal FnPrint)
                        (((pattern (Lit Str "ar dim1: "))
                          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Var i))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Str " ar dim2: "))
                          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Var j))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Lit Str " matrix: "))
                          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern (Var l_mat))
                          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_cfcov_54) ()) UMatrix
        ((pattern
          (FunApp (StanLib diag_matrix FnPlain)
           (((pattern
              (FunApp (StanLib rep_vector FnPlain)
               (((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (FunApp (StanLib rows FnPlain)
                   (((pattern (Var td_cfcov_54))
                     (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_cfcov_33) ()) UMatrix
        ((pattern
          (FunApp (StanLib diag_matrix FnPlain)
           (((pattern
              (FunApp (StanLib rep_vector FnPlain)
               (((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (FunApp (StanLib rows FnPlain)
                   (((pattern (Var td_cfcov_33))
                     (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Block
        (((pattern
           (Decl (decl_adtype DataOnly) (decl_id z) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype DataOnly) (decl_id blocked_tdata_vs)
            (decl_type
             (Sized
              (SRowVector AoS
               ((pattern (Lit Int 2))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (For (loopvar idx1__)
            (lower
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (upper
             ((pattern
               (FunApp (CompilerInternal FnLength)
                (((pattern (Var blocked_tdata_vs))
                  (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (body
             ((pattern
               (Block
                (((pattern
                   (Block
                    (((pattern
                       (Decl (decl_adtype DataOnly) (decl_id v) (decl_type (Unsized UReal))
                        (initialize Default) (decl_annotations ())))
                      (meta <opaque>))
                     ((pattern
                       (Assignment ((LVariable v) ()) UReal
                        ((pattern
                          (Indexed
                           ((pattern (Var blocked_tdata_vs))
                            (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
                           ((Single
                             ((pattern (Var idx1__))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                      (meta <opaque>))
                     ((pattern
                       (Assignment ((LVariable z) ()) UReal
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype DataOnly) (decl_id indices)
            (decl_type
             (Sized
              (SArray SInt
               ((pattern (Lit Int 4))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Assignment ((LVariable indices) ()) (UArray UInt)
            ((pattern
              (FunApp (CompilerInternal FnMakeArray)
               (((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 2))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 3))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 4))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))
          (meta <opaque>))
         ((pattern
           (Block
            (((pattern
               (Decl (decl_adtype DataOnly) (decl_id tmp1__)
                (decl_type (Unsized (UArray UInt))) (initialize Default)
                (decl_annotations ())))
              (meta <opaque>))
             ((pattern
               (Assignment ((LVariable tmp1__) ()) (UArray UInt)
                ((pattern
                  (Indexed
                   ((pattern (Var indices))
                    (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
                   ((Between
                     ((pattern (Lit Int 1))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 3))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                 (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))
              (meta <opaque>))
             ((pattern
               (For (loopvar idx1__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern
                   (FunApp (CompilerInternal FnLength)
                    (((pattern (Var tmp1__))
                      (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Block
                        (((pattern
                           (Decl (decl_adtype DataOnly) (decl_id i)
                            (decl_type (Unsized UInt)) (initialize Default)
                            (decl_annotations ())))
                          (meta <opaque>))
                         ((pattern
                           (Assignment ((LVariable i) ()) UInt
                            ((pattern
                              (Indexed
                               ((pattern (Var tmp1__))
                                (meta
                                 ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
                               ((Single
                                 ((pattern (Var idx1__))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
                          (meta <opaque>))
                         ((pattern
                           (Assignment ((LVariable z) ()) UReal
                            ((pattern
                              (Promotion
                               ((pattern (Var i))
                                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                               UReal DataOnly))
                             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_1dk) ()) (UArray UInt)
        ((pattern
          (Indexed
           ((pattern (Var td_1d))
            (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
           ((MultiIndex
             ((pattern (Var td_1dk))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_simplex) ()) UVector
        ((pattern
          (Indexed
           ((pattern (Var td_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
           ((Single
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            All)))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_simplex) ()) UVector
        ((pattern
          (Indexed
           ((pattern (Var td_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
           ((Single
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            All)))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_simplex) ()) UVector
        ((pattern
          (Indexed
           ((pattern (Var td_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
           ((Single
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (Between
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id arr_mul_ind)
        (decl_type
         (Sized
          (SArray
           (SArray SInt
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment
        ((LVariable arr_mul_ind)
         ((Single
           ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          (Between
           ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (UArray (UArray UInt))
        ((pattern
          (FunApp (CompilerInternal FnMakeArray)
           (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id x_mul_ind)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable x_mul_ind) ()) (UArray UReal)
        ((pattern
          (FunApp (CompilerInternal FnMakeArray)
           (((pattern
              (Promotion
               ((pattern (Lit Int 1))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 2))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_real)
        (decl_type (Sized SReal)) (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_real_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_real_array)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_real_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_real_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray SReal
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_real_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_real_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_matrix)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_matrix_array)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_matrix_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_matrix_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_matrix_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SMatrix AoS
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_vector))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_vector)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_vector_array)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_vector_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SVector AoS
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_vector_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_row_vector))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_row_vector)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_row_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_row_vector_array))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_row_vector_array)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_row_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_row_vector_array_2d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_row_vector_array_2d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SRowVector AoS
             ((pattern (Var d_int))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_row_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str transformed_data_row_vector_array_3d))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str d_int))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id transformed_data_row_vector_array_3d)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var d_int))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real) ()) UReal
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real) ()) UReal
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real) ()) UReal
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real) ()) UReal
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array_2d))
             (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array_2d))
             (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array_2d))
             (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array_2d))
             (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array_2d))
             (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array_2d))
             (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array_2d))
             (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array_2d))
             (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array) ()) (UArray UReal)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array_2d))
             (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array_2d))
             (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_2d) ()) (UArray (UArray UReal))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array_2d))
             (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array_2d))
             (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UInt)))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real_array_3d) ())
        (UArray (UArray (UArray UReal)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array) ()) (UArray UVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array))
             (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array) ()) (UArray UVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array))
             (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_2d) ())
        (UArray (UArray UVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array_2d))
             (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_2d) ())
        (UArray (UArray UVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array_2d))
             (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_3d) ())
        (UArray (UArray (UArray UVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_3d) ())
        (UArray (UArray (UArray UVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array) ()) (UArray UVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array))
             (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array) ()) (UArray UVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array))
             (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_2d) ())
        (UArray (UArray UVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array_2d))
             (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_2d) ())
        (UArray (UArray UVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array_2d))
             (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_3d) ())
        (UArray (UArray (UArray UVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_3d) ())
        (UArray (UArray (UArray UVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array) ()) (UArray UVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array))
             (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array))
             (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_2d) ())
        (UArray (UArray UVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array_2d))
             (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_vector_array_2d))
             (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_vector_array_3d) ())
        (UArray (UArray (UArray UVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector) ()) URowVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector))
             (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector) ()) URowVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector))
             (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array) ()) (UArray URowVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array))
             (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array) ()) (UArray URowVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array))
             (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_2d) ())
        (UArray (UArray URowVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array_2d))
             (meta
              ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_2d) ())
        (UArray (UArray URowVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array_2d))
             (meta
              ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_3d) ())
        (UArray (UArray (UArray URowVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_3d) ())
        (UArray (UArray (UArray URowVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector) ()) URowVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector))
             (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector) ()) URowVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector))
             (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array) ()) (UArray URowVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array))
             (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array) ()) (UArray URowVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array))
             (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_2d) ())
        (UArray (UArray URowVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array_2d))
             (meta
              ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_2d) ())
        (UArray (UArray URowVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array_2d))
             (meta
              ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_3d) ())
        (UArray (UArray (UArray URowVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_3d) ())
        (UArray (UArray (UArray URowVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector) ()) URowVector
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector))
             (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector))
             (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array) ()) (UArray URowVector)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array))
             (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array))
             (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_2d) ())
        (UArray (UArray URowVector))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array_2d))
             (meta
              ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array_2d))
             (meta
              ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray URowVector))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_row_vector_array_3d) ())
        (UArray (UArray (UArray URowVector)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_row_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_row_vector_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix) ()) UMatrix
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix) ()) UMatrix
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix) ()) UMatrix
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix) ()) UMatrix
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array) ()) (UArray UMatrix)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array))
             (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array) ()) (UArray UMatrix)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array))
             (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_2d) ())
        (UArray (UArray UMatrix))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array_2d))
             (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_2d) ())
        (UArray (UArray UMatrix))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array_2d))
             (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_3d) ())
        (UArray (UArray (UArray UMatrix)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_3d) ())
        (UArray (UArray (UArray UMatrix)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix) ()) UMatrix
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix) ()) UMatrix
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array) ()) (UArray UMatrix)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array))
             (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array) ()) (UArray UMatrix)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array))
             (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_2d) ())
        (UArray (UArray UMatrix))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array_2d))
             (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_2d) ())
        (UArray (UArray UMatrix))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array_2d))
             (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_3d) ())
        (UArray (UArray (UArray UMatrix)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_3d) ())
        (UArray (UArray (UArray UMatrix)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix) ()) UMatrix
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array) ()) (UArray UMatrix)
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array))
             (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array))
             (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_2d) ())
        (UArray (UArray UMatrix))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array_2d))
             (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_matrix_array_2d))
             (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_matrix_array_3d) ())
        (UArray (UArray (UArray UMatrix)))
        ((pattern
          (FunApp (Operator EltPow)
           (((pattern (Var d_matrix_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>)
               (adlevel DataOnly))))
            ((pattern (Var d_matrix_array_3d))
             (meta
              ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>)
               (adlevel DataOnly)))))))
         (meta
          ((type_ (UArray (UArray (UArray UMatrix)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable td_int) ()) UInt
        ((pattern
          (FunApp (Operator EltTimes)
           (((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_int)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable transformed_data_real) ()) UReal
        ((pattern
          (FunApp (Operator EltTimes)
           (((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var d_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name td_ar_mat)
          (var
           ((pattern (Var td_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name td_ar_mat)
          (var
           ((pattern (Var td_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name td_simplex)
          (var
           ((pattern (Var td_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name td_1d_simplex)
          (var
           ((pattern (Var td_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name td_3d_simplex)
          (var
           ((pattern (Var td_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name td_cfcov_54)
          (var
           ((pattern (Var td_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name td_cfcov_33)
          (var
           ((pattern (Var td_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_real_1d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSizePositive)
        (((pattern (Lit Str p_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSizePositive)
        (((pattern (Lit Str p_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSizePositive)
        (((pattern (Lit Str p_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (StanLib check_greater_or_equal FnPlain)
        (((pattern (Lit Str "cholesky_factor_cov p_cfcov_54"))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str "num rows (must be greater or equal to num cols)"))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (StanLib check_greater_or_equal FnPlain)
        (((pattern (Lit Str "cholesky_factor_cov p_cfcov_33"))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str "num rows (must be greater or equal to num cols)"))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str p_cfcov_33_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (StanLib check_greater_or_equal FnPlain)
        (((pattern (Lit Str "cholesky_factor_cov p_cfcov_33_ar"))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str "num rows (must be greater or equal to num cols)"))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_real_1d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str tp_cfcov_33_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_real_1d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_real_3d_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_1d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_1d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_row_vec))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_1d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_3d_simplex))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnValidateSize)
        (((pattern (Lit Str gq_cfcov_33_ar))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))))
   (log_prob
    (((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity) (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_upper) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Var p_real))
                  (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
               (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_lower) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Upper
                 ((pattern (Var p_upper))
                  (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
               (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (OffsetMultiplier
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id no_offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Multiplier
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_no_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Offset
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (LowerUpper
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id x_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id y_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id theta_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_real) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real_1d_ar) ()) (UArray UReal)
        ((pattern (Var p_real_1d_ar))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real_3d_ar) ()) (UArray (UArray (UArray UReal)))
        ((pattern (Var p_real_3d_ar))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_vec) ()) (UArray UVector)
        ((pattern (Var p_1d_vec))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_vec) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_vec))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_simplex) ()) UVector
        ((pattern (Var p_simplex))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_simplex) ()) (UArray UVector)
        ((pattern (Var p_1d_simplex))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_simplex) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_simplex))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_54) ()) UMatrix
        ((pattern (Var p_cfcov_54))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_33) ()) UMatrix
        ((pattern (Var p_cfcov_33))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_33_ar) ()) (UArray UMatrix)
        ((pattern (Var p_cfcov_33_ar))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_mat) ()) UMatrix
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_cfcov_54))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var p_mat))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_mat))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_vec) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var p_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar m)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar n)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 5))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable tp_ar_mat)
                                         ((Single
                                           ((pattern (Var m))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var n))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var i))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var j))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        (UArray (UArray UMatrix))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Real 0.4))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal AutoDiffable))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (Assignment
                ((LVariable tp_vec)
                 ((Single
                   ((pattern (Var i))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                UVector
                ((pattern
                  (FunApp (Operator Times)
                   (((pattern
                      (FunApp (Operator PMinus)
                       (((pattern (Lit Real 1.0))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern
                      (Indexed
                       ((pattern (Var p_vec))
                        (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                       ((Single
                         ((pattern (Var i))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_row_vec) ()) URowVector
        ((pattern
          (FunApp (Operator Transpose)
           (((pattern
              (Indexed
               ((pattern (Var tp_1d_vec))
                (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))
               ((Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_row_vec) ()) (UArray URowVector)
        ((pattern (Var p_1d_row_vec))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_row_vec) ()) (UArray (UArray (UArray URowVector)))
        ((pattern (Var p_3d_row_vec))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real) ()) UReal
        ((pattern
          (FunApp (Operator EltTimes)
           (((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real) ()) UReal
        ((pattern
          (FunApp (Operator EltDivide)
           (((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_real_1d_ar)
          (var
           ((pattern (Var tp_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_real_3d_ar)
          (var
           ((pattern (Var tp_real_3d_ar))
            (meta
             ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>)
              (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_vec)
          (var
           ((pattern (Var tp_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_ar_mat)
          (var
           ((pattern (Var tp_ar_mat))
            (meta
             ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_ar_mat)
          (var
           ((pattern (Var tp_ar_mat))
            (meta
             ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_simplex)
          (var
           ((pattern (Var tp_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_1d_simplex)
          (var
           ((pattern (Var tp_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_3d_simplex)
          (var
           ((pattern (Var tp_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
              (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_54)
          (var
           ((pattern (Var tp_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_33)
          (var
           ((pattern (Var tp_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_33_ar)
          (var
           ((pattern (Var tp_cfcov_33_ar))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Block
        (((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id tmp)
            (decl_type
             (Sized
              (SVector AoS
               ((pattern (Lit Int 0))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id tmp2)
            (decl_type
             (Sized
              (SArray
               (SVector AoS
                ((pattern (Lit Int 0))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               ((pattern (Lit Int 0))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id r1) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Assignment ((LVariable r1) ()) UReal
            ((pattern
              (FunApp (UserDefined foo_bar1 FnPlain)
               (((pattern (Var p_real))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id r2) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Assignment ((LVariable r2) ()) UReal
            ((pattern
              (Promotion
               ((pattern
                 (FunApp (UserDefined foo_bar1 FnPlain)
                  (((pattern (Var J))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
               UReal AutoDiffable))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var p_real))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var offset_multiplier))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var no_offset_multiplier))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var offset_no_multiplier))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_real_1d_ar))
                     (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (For (loopvar n)
            (lower
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (upper
             ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (body
             ((pattern
               (Block
                (((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_1d_vec))
                                (meta
                                 ((type_ (UArray UVector)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var n))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>))
                 ((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_1d_row_vec))
                                (meta
                                 ((type_ (UArray URowVector)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var n))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta
                              ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>))
                 ((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_1d_simplex))
                                (meta
                                 ((type_ (UArray UVector)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var n))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>))
                 ((pattern
                   (For (loopvar m)
                    (lower
                     ((pattern (Lit Int 1))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (upper
                     ((pattern (Var M))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (body
                     ((pattern
                       (Block
                        (((pattern
                           (For (loopvar k)
                            (lower
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                            (upper
                             ((pattern (Var K))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                            (body
                             ((pattern
                               (Block
                                (((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (FunApp (StanLib to_vector FnPlain)
                                           (((pattern
                                              (Indexed
                                               ((pattern (Var p_3d_vec))
                                                (meta
                                                 ((type_
                                                   (UArray (UArray (UArray UVector))))
                                                  (loc <opaque>) (adlevel AutoDiffable))))
                                               ((Single
                                                 ((pattern (Var n))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var m))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var k))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly))))))))
                                             (meta
                                              ((type_ UVector) (loc <opaque>)
                                               (adlevel AutoDiffable)))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var d_3d_vec))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UVector))))
                                              (loc <opaque>) (adlevel DataOnly))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>))
                                 ((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (FunApp (StanLib to_vector FnPlain)
                                           (((pattern
                                              (Indexed
                                               ((pattern (Var p_3d_row_vec))
                                                (meta
                                                 ((type_
                                                   (UArray (UArray (UArray URowVector))))
                                                  (loc <opaque>) (adlevel AutoDiffable))))
                                               ((Single
                                                 ((pattern (Var n))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var m))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var k))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly))))))))
                                             (meta
                                              ((type_ URowVector) (loc <opaque>)
                                               (adlevel AutoDiffable)))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var d_3d_row_vec))
                                            (meta
                                             ((type_ (UArray (UArray (UArray URowVector))))
                                              (loc <opaque>) (adlevel DataOnly))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ URowVector) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>))
                                 ((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (FunApp (StanLib to_vector FnPlain)
                                           (((pattern
                                              (Indexed
                                               ((pattern (Var p_3d_simplex))
                                                (meta
                                                 ((type_
                                                   (UArray (UArray (UArray UVector))))
                                                  (loc <opaque>) (adlevel AutoDiffable))))
                                               ((Single
                                                 ((pattern (Var n))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var m))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var k))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly))))))))
                                             (meta
                                              ((type_ UVector) (loc <opaque>)
                                               (adlevel AutoDiffable)))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var d_3d_simplex))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UVector))))
                                              (loc <opaque>) (adlevel DataOnly))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>))
                                 ((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (Indexed
                                           ((pattern (Var p_real_3d_ar))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UReal))))
                                              (loc <opaque>) (adlevel AutoDiffable))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var p_real_3d_ar))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UReal))))
                                              (loc <opaque>) (adlevel AutoDiffable))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (For (loopvar i)
            (lower
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (upper
             ((pattern (Lit Int 4))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (body
             ((pattern
               (Block
                (((pattern
                   (For (loopvar j)
                    (lower
                     ((pattern (Lit Int 1))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (upper
                     ((pattern (Lit Int 5))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (body
                     ((pattern
                       (Block
                        (((pattern
                           (TargetPE
                            ((pattern
                              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                               (((pattern
                                  (FunApp (StanLib to_vector FnPlain)
                                   (((pattern
                                      (Indexed
                                       ((pattern (Var p_ar_mat))
                                        (meta
                                         ((type_ (UArray (UArray UMatrix))) 
                                          (loc <opaque>) (adlevel AutoDiffable))))
                                       ((Single
                                         ((pattern (Var i))
                                          (meta
                                           ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                        (Single
                                         ((pattern (Var j))
                                          (meta
                                           ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                     (meta
                                      ((type_ UMatrix) (loc <opaque>)
                                       (adlevel AutoDiffable)))))))
                                 (meta
                                  ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                                ((pattern
                                  (Promotion
                                   ((pattern (Lit Int 0))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                                   UReal DataOnly))
                                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                                ((pattern
                                  (Promotion
                                   ((pattern (Lit Int 1))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                                   UReal DataOnly))
                                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (For (loopvar k)
            (lower
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (upper
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (body
             ((pattern
               (Block
                (((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_cfcov_33_ar))
                                (meta
                                 ((type_ (UArray UMatrix)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var k))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_vec))
                     (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var d_vec))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_row_vec))
                     (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_simplex))
                     (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_cfcov_54))
                     (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_cfcov_33))
                     (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib map_rect FnPlain)
               (((pattern (Var binomialf))
                 (meta
                  ((type_
                    (UFun
                     (((AutoDiffable UVector) (AutoDiffable UVector)
                       (DataOnly (UArray UReal)) (DataOnly (UArray UInt)))
                      (ReturnType UVector) FnPlain AoS)))
                   (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var tmp))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var tmp2))
                 (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var x_r))
                 (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Var x_i))
                 (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>)))))
      (meta <opaque>))))
   (reverse_mode_log_prob
    (((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity) (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_upper) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Var p_real))
                  (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
               (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_lower) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Upper
                 ((pattern (Var p_upper))
                  (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
               (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (OffsetMultiplier
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id no_offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Multiplier
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_no_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Offset
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (LowerUpper
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id x_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id y_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id theta_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id tp_real) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real_1d_ar) ()) (UArray UReal)
        ((pattern (Var p_real_1d_ar))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real_3d_ar) ()) (UArray (UArray (UArray UReal)))
        ((pattern (Var p_real_3d_ar))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_vec) ()) (UArray UVector)
        ((pattern (Var p_1d_vec))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_vec) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_vec))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_simplex) ()) UVector
        ((pattern (Var p_simplex))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_simplex) ()) (UArray UVector)
        ((pattern (Var p_1d_simplex))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_simplex) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_simplex))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_54) ()) UMatrix
        ((pattern (Var p_cfcov_54))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_33) ()) UMatrix
        ((pattern (Var p_cfcov_33))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_33_ar) ()) (UArray UMatrix)
        ((pattern (Var p_cfcov_33_ar))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_mat) ()) UMatrix
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_cfcov_54))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var p_mat))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_mat))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_vec) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var p_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar m)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar n)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 5))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable tp_ar_mat)
                                         ((Single
                                           ((pattern (Var m))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var n))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var i))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var j))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        (UArray (UArray UMatrix))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Real 0.4))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal AutoDiffable))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (Assignment
                ((LVariable tp_vec)
                 ((Single
                   ((pattern (Var i))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                UVector
                ((pattern
                  (FunApp (Operator Times)
                   (((pattern
                      (FunApp (Operator PMinus)
                       (((pattern (Lit Real 1.0))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern
                      (Indexed
                       ((pattern (Var p_vec))
                        (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                       ((Single
                         ((pattern (Var i))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_row_vec) ()) URowVector
        ((pattern
          (FunApp (Operator Transpose)
           (((pattern
              (Indexed
               ((pattern (Var tp_1d_vec))
                (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))
               ((Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_row_vec) ()) (UArray URowVector)
        ((pattern (Var p_1d_row_vec))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_row_vec) ()) (UArray (UArray (UArray URowVector)))
        ((pattern (Var p_3d_row_vec))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real) ()) UReal
        ((pattern
          (FunApp (Operator EltTimes)
           (((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real) ()) UReal
        ((pattern
          (FunApp (Operator EltDivide)
           (((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_real_1d_ar)
          (var
           ((pattern (Var tp_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_real_3d_ar)
          (var
           ((pattern (Var tp_real_3d_ar))
            (meta
             ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>)
              (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_vec)
          (var
           ((pattern (Var tp_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_ar_mat)
          (var
           ((pattern (Var tp_ar_mat))
            (meta
             ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_ar_mat)
          (var
           ((pattern (Var tp_ar_mat))
            (meta
             ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable)))))))
        (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_simplex)
          (var
           ((pattern (Var tp_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_1d_simplex)
          (var
           ((pattern (Var tp_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_3d_simplex)
          (var
           ((pattern (Var tp_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
              (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_54)
          (var
           ((pattern (Var tp_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_33)
          (var
           ((pattern (Var tp_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_33_ar)
          (var
           ((pattern (Var tp_cfcov_33_ar))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Block
        (((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id tmp)
            (decl_type
             (Sized
              (SVector AoS
               ((pattern (Lit Int 0))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id tmp2)
            (decl_type
             (Sized
              (SArray
               (SVector AoS
                ((pattern (Lit Int 0))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               ((pattern (Lit Int 0))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id r1) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Assignment ((LVariable r1) ()) UReal
            ((pattern
              (FunApp (UserDefined foo_bar1 FnPlain)
               (((pattern (Var p_real))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (Decl (decl_adtype AutoDiffable) (decl_id r2) (decl_type (Sized SReal))
            (initialize Default) (decl_annotations ())))
          (meta <opaque>))
         ((pattern
           (Assignment ((LVariable r2) ()) UReal
            ((pattern
              (Promotion
               ((pattern
                 (FunApp (UserDefined foo_bar1 FnPlain)
                  (((pattern (Var J))
                    (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
               UReal AutoDiffable))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var p_real))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var offset_multiplier))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var no_offset_multiplier))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern (Var offset_no_multiplier))
                 (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_real_1d_ar))
                     (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (For (loopvar n)
            (lower
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (upper
             ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (body
             ((pattern
               (Block
                (((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_1d_vec))
                                (meta
                                 ((type_ (UArray UVector)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var n))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>))
                 ((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_1d_row_vec))
                                (meta
                                 ((type_ (UArray URowVector)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var n))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta
                              ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>))
                 ((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_1d_simplex))
                                (meta
                                 ((type_ (UArray UVector)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var n))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>))
                 ((pattern
                   (For (loopvar m)
                    (lower
                     ((pattern (Lit Int 1))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (upper
                     ((pattern (Var M))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (body
                     ((pattern
                       (Block
                        (((pattern
                           (For (loopvar k)
                            (lower
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                            (upper
                             ((pattern (Var K))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                            (body
                             ((pattern
                               (Block
                                (((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (FunApp (StanLib to_vector FnPlain)
                                           (((pattern
                                              (Indexed
                                               ((pattern (Var p_3d_vec))
                                                (meta
                                                 ((type_
                                                   (UArray (UArray (UArray UVector))))
                                                  (loc <opaque>) (adlevel AutoDiffable))))
                                               ((Single
                                                 ((pattern (Var n))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var m))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var k))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly))))))))
                                             (meta
                                              ((type_ UVector) (loc <opaque>)
                                               (adlevel AutoDiffable)))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var d_3d_vec))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UVector))))
                                              (loc <opaque>) (adlevel DataOnly))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>))
                                 ((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (FunApp (StanLib to_vector FnPlain)
                                           (((pattern
                                              (Indexed
                                               ((pattern (Var p_3d_row_vec))
                                                (meta
                                                 ((type_
                                                   (UArray (UArray (UArray URowVector))))
                                                  (loc <opaque>) (adlevel AutoDiffable))))
                                               ((Single
                                                 ((pattern (Var n))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var m))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var k))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly))))))))
                                             (meta
                                              ((type_ URowVector) (loc <opaque>)
                                               (adlevel AutoDiffable)))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var d_3d_row_vec))
                                            (meta
                                             ((type_ (UArray (UArray (UArray URowVector))))
                                              (loc <opaque>) (adlevel DataOnly))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ URowVector) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>))
                                 ((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (FunApp (StanLib to_vector FnPlain)
                                           (((pattern
                                              (Indexed
                                               ((pattern (Var p_3d_simplex))
                                                (meta
                                                 ((type_
                                                   (UArray (UArray (UArray UVector))))
                                                  (loc <opaque>) (adlevel AutoDiffable))))
                                               ((Single
                                                 ((pattern (Var n))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var m))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly)))))
                                                (Single
                                                 ((pattern (Var k))
                                                  (meta
                                                   ((type_ UInt) (loc <opaque>)
                                                    (adlevel DataOnly))))))))
                                             (meta
                                              ((type_ UVector) (loc <opaque>)
                                               (adlevel AutoDiffable)))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var d_3d_simplex))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UVector))))
                                              (loc <opaque>) (adlevel DataOnly))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UVector) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>))
                                 ((pattern
                                   (TargetPE
                                    ((pattern
                                      (FunApp
                                       (StanLib normal_lpdf (FnDist Density Unnormalized))
                                       (((pattern
                                          (Indexed
                                           ((pattern (Var p_real_3d_ar))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UReal))))
                                              (loc <opaque>) (adlevel AutoDiffable))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Indexed
                                           ((pattern (Var p_real_3d_ar))
                                            (meta
                                             ((type_ (UArray (UArray (UArray UReal))))
                                              (loc <opaque>) (adlevel AutoDiffable))))
                                           ((Single
                                             ((pattern (Var n))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var m))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly)))))
                                            (Single
                                             ((pattern (Var k))
                                              (meta
                                               ((type_ UInt) (loc <opaque>)
                                                (adlevel DataOnly))))))))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Int 1))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal DataOnly))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                     (meta
                                      ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (For (loopvar i)
            (lower
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (upper
             ((pattern (Lit Int 4))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (body
             ((pattern
               (Block
                (((pattern
                   (For (loopvar j)
                    (lower
                     ((pattern (Lit Int 1))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (upper
                     ((pattern (Lit Int 5))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                    (body
                     ((pattern
                       (Block
                        (((pattern
                           (TargetPE
                            ((pattern
                              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                               (((pattern
                                  (FunApp (StanLib to_vector FnPlain)
                                   (((pattern
                                      (Indexed
                                       ((pattern (Var p_ar_mat))
                                        (meta
                                         ((type_ (UArray (UArray UMatrix))) 
                                          (loc <opaque>) (adlevel AutoDiffable))))
                                       ((Single
                                         ((pattern (Var i))
                                          (meta
                                           ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                        (Single
                                         ((pattern (Var j))
                                          (meta
                                           ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                     (meta
                                      ((type_ UMatrix) (loc <opaque>)
                                       (adlevel AutoDiffable)))))))
                                 (meta
                                  ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                                ((pattern
                                  (Promotion
                                   ((pattern (Lit Int 0))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                                   UReal DataOnly))
                                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                                ((pattern
                                  (Promotion
                                   ((pattern (Lit Int 1))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                                   UReal DataOnly))
                                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (For (loopvar k)
            (lower
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (upper
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (body
             ((pattern
               (Block
                (((pattern
                   (TargetPE
                    ((pattern
                      (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
                       (((pattern
                          (FunApp (StanLib to_vector FnPlain)
                           (((pattern
                              (Indexed
                               ((pattern (Var p_cfcov_33_ar))
                                (meta
                                 ((type_ (UArray UMatrix)) (loc <opaque>)
                                  (adlevel AutoDiffable))))
                               ((Single
                                 ((pattern (Var k))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 0))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                        ((pattern
                          (Promotion
                           ((pattern (Lit Int 1))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                           UReal DataOnly))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_vec))
                     (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var d_vec))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_row_vec))
                     (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_simplex))
                     (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_cfcov_54))
                     (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib normal_lpdf (FnDist Density Unnormalized))
               (((pattern
                  (FunApp (StanLib to_vector FnPlain)
                   (((pattern (Var p_cfcov_33))
                     (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 0))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                ((pattern
                  (Promotion
                   ((pattern (Lit Int 1))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                   UReal DataOnly))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>))
         ((pattern
           (TargetPE
            ((pattern
              (FunApp (StanLib map_rect FnPlain)
               (((pattern (Var binomialf))
                 (meta
                  ((type_
                    (UFun
                     (((AutoDiffable UVector) (AutoDiffable UVector)
                       (DataOnly (UArray UReal)) (DataOnly (UArray UInt)))
                      (ReturnType UVector) FnPlain AoS)))
                   (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var tmp))
                 (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var tmp2))
                 (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))
                ((pattern (Var x_r))
                 (meta ((type_ (UArray (UArray UReal))) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Var x_i))
                 (meta ((type_ (UArray (UArray UInt))) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
          (meta <opaque>)))))
      (meta <opaque>))))
   (generate_quantities
    (((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_real) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity) (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_upper) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Var p_real))
                  (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
               (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_lower) (decl_type (Sized SReal))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Upper
                 ((pattern (Var p_upper))
                  (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
               (dims ()) (mem_pattern AoS)))
             ()))
           (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (OffsetMultiplier
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id no_offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Multiplier
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id offset_no_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Offset
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (Lower
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam
               (constrain
                (LowerUpper
                 ((pattern (Lit Int 0))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (dims
                (((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Simplex)
               (dims
                (((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta
            ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
             (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Lit Int 5))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id p_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain CholeskyCov)
               (dims
                (((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id x_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id y_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize
         (Assign
          ((pattern
            (FunApp
             (CompilerInternal
              (FnReadParam (constrain Identity)
               (dims
                (((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
               (mem_pattern AoS)))
             ()))
           (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
        (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id theta_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id tp_real) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_real))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_upper))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_lower))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var offset_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var no_offset_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var offset_no_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var N))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var p_real_3d_ar))
                                       (meta
                                        ((type_ (UArray (UArray (UArray UReal))))
                                         (loc <opaque>) (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var p_1d_vec))
                               (meta
                                ((type_ (UArray UVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var p_3d_vec))
                                               (meta
                                                ((type_ (UArray (UArray (UArray UVector))))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_row_vec))
            (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var p_1d_row_vec))
                               (meta
                                ((type_ (UArray URowVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var p_3d_row_vec))
                                               (meta
                                                ((type_
                                                  (UArray (UArray (UArray URowVector))))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_mat))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 4))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var p_ar_mat))
                                               (meta
                                                ((type_ (UArray (UArray UMatrix)))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var p_1d_simplex))
                               (meta
                                ((type_ (UArray UVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var p_3d_simplex))
                                               (meta
                                                ((type_ (UArray (UArray (UArray UVector))))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var p_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var K))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var p_cfcov_33_ar))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var x_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var y_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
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
        ((pattern (Block (((pattern (Return ())) (meta <opaque>))))) (meta <opaque>)) ()))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real_1d_ar) ()) (UArray UReal)
        ((pattern (Var p_real_1d_ar))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real_3d_ar) ()) (UArray (UArray (UArray UReal)))
        ((pattern (Var p_real_3d_ar))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_vec) ()) (UArray UVector)
        ((pattern (Var p_1d_vec))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_vec) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_vec))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_simplex) ()) UVector
        ((pattern (Var p_simplex))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_simplex) ()) (UArray UVector)
        ((pattern (Var p_1d_simplex))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_simplex) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_simplex))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_54) ()) UMatrix
        ((pattern (Var p_cfcov_54))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_33) ()) UMatrix
        ((pattern (Var p_cfcov_33))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_cfcov_33_ar) ()) (UArray UMatrix)
        ((pattern (Var p_cfcov_33_ar))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_mat) ()) UMatrix
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_cfcov_54))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var p_mat))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_mat))
             (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_vec) ()) UVector
        ((pattern
          (FunApp (StanLib fma FnPlain)
           (((pattern (Var d_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var p_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_vec))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar m)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar n)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 5))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable tp_ar_mat)
                                         ((Single
                                           ((pattern (Var m))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var n))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var i))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var j))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        (UArray (UArray UMatrix))
                                        ((pattern
                                          (Promotion
                                           ((pattern (Lit Real 0.4))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly))))
                                           UReal AutoDiffable))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (Assignment
                ((LVariable tp_vec)
                 ((Single
                   ((pattern (Var i))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                UVector
                ((pattern
                  (FunApp (Operator Times)
                   (((pattern
                      (FunApp (Operator PMinus)
                       (((pattern (Lit Real 1.0))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern
                      (Indexed
                       ((pattern (Var p_vec))
                        (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
                       ((Single
                         ((pattern (Var i))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_row_vec) ()) URowVector
        ((pattern
          (FunApp (Operator Transpose)
           (((pattern
              (Indexed
               ((pattern (Var tp_1d_vec))
                (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel AutoDiffable))))
               ((Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_1d_row_vec) ()) (UArray URowVector)
        ((pattern (Var p_1d_row_vec))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_3d_row_vec) ()) (UArray (UArray (UArray URowVector)))
        ((pattern (Var p_3d_row_vec))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
           (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable theta_p) ()) UVector
        ((pattern
          (FunApp (StanLib algebra_solver FnPlain)
           (((pattern (Var algebra_system))
             (meta
              ((type_
                (UFun
                 (((AutoDiffable UVector) (AutoDiffable UVector)
                   (AutoDiffable (UArray UReal)) (AutoDiffable (UArray UInt)))
                  (ReturnType UVector) FnPlain AoS)))
               (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var x_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var y_p))
             (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var dat))
             (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Var dat_int))
             (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Real 0.01))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Promotion
               ((pattern (Lit Int 10))
                (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
               UReal DataOnly))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real) ()) UReal
        ((pattern
          (FunApp (Operator EltTimes)
           (((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable tp_real) ()) UReal
        ((pattern
          (FunApp (Operator EltDivide)
           (((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))
            ((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_real_1d_ar)
          (var
           ((pattern (Var tp_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_real_3d_ar)
          (var
           ((pattern (Var tp_real_3d_ar))
            (meta
             ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_vec)
          (var
           ((pattern (Var tp_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_ar_mat)
          (var
           ((pattern (Var tp_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name tp_ar_mat)
          (var
           ((pattern (Var tp_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_simplex)
          (var
           ((pattern (Var tp_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_1d_simplex)
          (var
           ((pattern (Var tp_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name tp_3d_simplex)
          (var
           ((pattern (Var tp_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_54)
          (var
           ((pattern (Var tp_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_33)
          (var
           ((pattern (Var tp_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name tp_cfcov_33_ar)
          (var
           ((pattern (Var tp_cfcov_33_ar))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (IfElse
        ((pattern (Var emit_transformed_parameters__))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
        ((pattern
          (Block
           (((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_real_1d_ar))
                   (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Var M))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (For (loopvar idx3__)
                               (lower
                                ((pattern (Lit Int 1))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (upper
                                ((pattern (Var N))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (body
                                ((pattern
                                  (Block
                                   (((pattern
                                      (NRFunApp
                                       (CompilerInternal
                                        (FnWriteParam (unconstrain_opt ())
                                         (var
                                          ((pattern
                                            (Indexed
                                             ((pattern (Var tp_real_3d_ar))
                                              (meta
                                               ((type_ (UArray (UArray (UArray UReal))))
                                                (loc <opaque>) (adlevel DataOnly))))
                                             ((Single
                                               ((pattern (Var idx3__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly)))))
                                              (Single
                                               ((pattern (Var idx2__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly)))))
                                              (Single
                                               ((pattern (Var idx1__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly))))))))
                                           (meta
                                            ((type_ UReal) (loc <opaque>)
                                             (adlevel DataOnly)))))))
                                       ()))
                                     (meta <opaque>)))))
                                 (meta <opaque>)))))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_vec))
                   (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Var N))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (NRFunApp
                               (CompilerInternal
                                (FnWriteParam (unconstrain_opt ())
                                 (var
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var tp_1d_vec))
                                      (meta
                                       ((type_ (UArray UVector)) (loc <opaque>)
                                        (adlevel DataOnly))))
                                     ((Single
                                       ((pattern (Var idx2__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                      (Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                               ()))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Var K))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (For (loopvar idx3__)
                               (lower
                                ((pattern (Lit Int 1))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (upper
                                ((pattern (Var M))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (body
                                ((pattern
                                  (Block
                                   (((pattern
                                      (For (loopvar idx4__)
                                       (lower
                                        ((pattern (Lit Int 1))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (upper
                                        ((pattern (Var N))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (body
                                        ((pattern
                                          (Block
                                           (((pattern
                                              (NRFunApp
                                               (CompilerInternal
                                                (FnWriteParam (unconstrain_opt ())
                                                 (var
                                                  ((pattern
                                                    (Indexed
                                                     ((pattern (Var tp_3d_vec))
                                                      (meta
                                                       ((type_
                                                         (UArray (UArray (UArray UVector))))
                                                        (loc <opaque>) 
                                                        (adlevel DataOnly))))
                                                     ((Single
                                                       ((pattern (Var idx4__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx3__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx2__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx1__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly))))))))
                                                   (meta
                                                    ((type_ UReal) (loc <opaque>)
                                                     (adlevel DataOnly)))))))
                                               ()))
                                             (meta <opaque>)))))
                                         (meta <opaque>)))))
                                     (meta <opaque>)))))
                                 (meta <opaque>)))))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_row_vec))
                   (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Var N))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (NRFunApp
                               (CompilerInternal
                                (FnWriteParam (unconstrain_opt ())
                                 (var
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var tp_1d_row_vec))
                                      (meta
                                       ((type_ (UArray URowVector)) (loc <opaque>)
                                        (adlevel DataOnly))))
                                     ((Single
                                       ((pattern (Var idx2__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                      (Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                               ()))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Var K))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (For (loopvar idx3__)
                               (lower
                                ((pattern (Lit Int 1))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (upper
                                ((pattern (Var M))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (body
                                ((pattern
                                  (Block
                                   (((pattern
                                      (For (loopvar idx4__)
                                       (lower
                                        ((pattern (Lit Int 1))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (upper
                                        ((pattern (Var N))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (body
                                        ((pattern
                                          (Block
                                           (((pattern
                                              (NRFunApp
                                               (CompilerInternal
                                                (FnWriteParam (unconstrain_opt ())
                                                 (var
                                                  ((pattern
                                                    (Indexed
                                                     ((pattern (Var tp_3d_row_vec))
                                                      (meta
                                                       ((type_
                                                         (UArray
                                                          (UArray (UArray URowVector))))
                                                        (loc <opaque>) 
                                                        (adlevel DataOnly))))
                                                     ((Single
                                                       ((pattern (Var idx4__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx3__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx2__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx1__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly))))))))
                                                   (meta
                                                    ((type_ UReal) (loc <opaque>)
                                                     (adlevel DataOnly)))))))
                                               ()))
                                             (meta <opaque>)))))
                                         (meta <opaque>)))))
                                     (meta <opaque>)))))
                                 (meta <opaque>)))))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_mat))
                   (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Lit Int 3))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Lit Int 2))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (For (loopvar idx3__)
                               (lower
                                ((pattern (Lit Int 1))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (upper
                                ((pattern (Lit Int 5))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (body
                                ((pattern
                                  (Block
                                   (((pattern
                                      (For (loopvar idx4__)
                                       (lower
                                        ((pattern (Lit Int 1))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (upper
                                        ((pattern (Lit Int 4))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (body
                                        ((pattern
                                          (Block
                                           (((pattern
                                              (NRFunApp
                                               (CompilerInternal
                                                (FnWriteParam (unconstrain_opt ())
                                                 (var
                                                  ((pattern
                                                    (Indexed
                                                     ((pattern (Var tp_ar_mat))
                                                      (meta
                                                       ((type_ (UArray (UArray UMatrix)))
                                                        (loc <opaque>) 
                                                        (adlevel DataOnly))))
                                                     ((Single
                                                       ((pattern (Var idx4__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx3__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx2__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx1__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly))))))))
                                                   (meta
                                                    ((type_ UReal) (loc <opaque>)
                                                     (adlevel DataOnly)))))))
                                               ()))
                                             (meta <opaque>)))))
                                         (meta <opaque>)))))
                                     (meta <opaque>)))))
                                 (meta <opaque>)))))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_simplex))
                   (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Var N))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (NRFunApp
                               (CompilerInternal
                                (FnWriteParam (unconstrain_opt ())
                                 (var
                                  ((pattern
                                    (Indexed
                                     ((pattern (Var tp_1d_simplex))
                                      (meta
                                       ((type_ (UArray UVector)) (loc <opaque>)
                                        (adlevel DataOnly))))
                                     ((Single
                                       ((pattern (Var idx2__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                      (Single
                                       ((pattern (Var idx1__))
                                        (meta
                                         ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                   (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                               ()))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Var K))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (For (loopvar idx3__)
                               (lower
                                ((pattern (Lit Int 1))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (upper
                                ((pattern (Var M))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (body
                                ((pattern
                                  (Block
                                   (((pattern
                                      (For (loopvar idx4__)
                                       (lower
                                        ((pattern (Lit Int 1))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (upper
                                        ((pattern (Var N))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (body
                                        ((pattern
                                          (Block
                                           (((pattern
                                              (NRFunApp
                                               (CompilerInternal
                                                (FnWriteParam (unconstrain_opt ())
                                                 (var
                                                  ((pattern
                                                    (Indexed
                                                     ((pattern (Var tp_3d_simplex))
                                                      (meta
                                                       ((type_
                                                         (UArray (UArray (UArray UVector))))
                                                        (loc <opaque>) 
                                                        (adlevel DataOnly))))
                                                     ((Single
                                                       ((pattern (Var idx4__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx3__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx2__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly)))))
                                                      (Single
                                                       ((pattern (Var idx1__))
                                                        (meta
                                                         ((type_ UInt) 
                                                          (loc <opaque>)
                                                          (adlevel DataOnly))))))))
                                                   (meta
                                                    ((type_ UReal) (loc <opaque>)
                                                     (adlevel DataOnly)))))))
                                               ()))
                                             (meta <opaque>)))))
                                         (meta <opaque>)))))
                                     (meta <opaque>)))))
                                 (meta <opaque>)))))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_cfcov_54))
                   (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_cfcov_33))
                   (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (For (loopvar idx1__)
               (lower
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (upper
                ((pattern (Lit Int 3))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
               (body
                ((pattern
                  (Block
                   (((pattern
                      (For (loopvar idx2__)
                       (lower
                        ((pattern (Lit Int 1))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (upper
                        ((pattern (Lit Int 3))
                         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                       (body
                        ((pattern
                          (Block
                           (((pattern
                              (For (loopvar idx3__)
                               (lower
                                ((pattern (Lit Int 1))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (upper
                                ((pattern (Var K))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (body
                                ((pattern
                                  (Block
                                   (((pattern
                                      (NRFunApp
                                       (CompilerInternal
                                        (FnWriteParam (unconstrain_opt ())
                                         (var
                                          ((pattern
                                            (Indexed
                                             ((pattern (Var tp_cfcov_33_ar))
                                              (meta
                                               ((type_ (UArray UMatrix)) 
                                                (loc <opaque>) (adlevel DataOnly))))
                                             ((Single
                                               ((pattern (Var idx3__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly)))))
                                              (Single
                                               ((pattern (Var idx2__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly)))))
                                              (Single
                                               ((pattern (Var idx1__))
                                                (meta
                                                 ((type_ UInt) (loc <opaque>)
                                                  (adlevel DataOnly))))))))
                                           (meta
                                            ((type_ UReal) (loc <opaque>)
                                             (adlevel DataOnly)))))))
                                       ()))
                                     (meta <opaque>)))))
                                 (meta <opaque>)))))
                             (meta <opaque>)))))
                         (meta <opaque>)))))
                     (meta <opaque>)))))
                 (meta <opaque>)))))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var theta_p))
                   (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>))
            ((pattern
              (NRFunApp
               (CompilerInternal
                (FnWriteParam (unconstrain_opt ())
                 (var
                  ((pattern (Var tp_real))
                   (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
               ()))
             (meta <opaque>)))))
         (meta <opaque>))
        ()))
      (meta <opaque>))
     ((pattern
       (IfElse
        ((pattern
          (FunApp (Operator PNot)
           (((pattern (Var emit_generated_quantities__))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
        ((pattern (Block (((pattern (Return ())) (meta <opaque>))))) (meta <opaque>)) ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_r1) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_r1) ()) UReal
        ((pattern
          (FunApp (UserDefined foo_bar1 FnPlain)
           (((pattern (Var p_real))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_r2) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_r2) ()) UReal
        ((pattern
          (FunApp (UserDefined foo_bar1 FnPlain)
           (((pattern (Var J)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id gq_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id indices)
        (decl_type
         (Sized
          (SArray SInt
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable indices) ()) (UArray UInt)
        ((pattern
          (FunApp (CompilerInternal FnMakeArray)
           (((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id indexing_mat)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res1)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res2)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res3)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res11)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res21)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res31)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res4)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype DataOnly) (decl_id idx_res5)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_real_1d_ar) ()) (UArray UReal)
        ((pattern
          (Indexed
           ((pattern (Var p_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
           (All
            (Single
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_real_3d_ar) ()) (UArray (UArray (UArray UReal)))
        ((pattern (Var p_real_3d_ar))
         (meta
          ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_1d_vec) ()) (UArray UVector)
        ((pattern (Var p_1d_vec))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_3d_vec) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_vec))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_row_vec) ()) URowVector
        ((pattern (Var p_row_vec))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_1d_row_vec) ()) (UArray URowVector)
        ((pattern (Var p_1d_row_vec))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_3d_row_vec) ()) (UArray (UArray (UArray URowVector)))
        ((pattern (Var p_3d_row_vec))
         (meta
          ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_simplex) ()) UVector
        ((pattern
          (Indexed
           ((pattern (Var p_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
           ((Single
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (Between
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_1d_simplex) ()) (UArray UVector)
        ((pattern (Var p_1d_simplex))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_3d_simplex) ()) (UArray (UArray (UArray UVector)))
        ((pattern (Var p_3d_simplex))
         (meta
          ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_cfcov_54) ()) UMatrix
        ((pattern (Var p_cfcov_54))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_cfcov_33) ()) UMatrix
        ((pattern (Var p_cfcov_33))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable gq_cfcov_33_ar) ()) (UArray UMatrix)
        ((pattern (Var p_cfcov_33_ar))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar m)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar n)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 5))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable gq_ar_mat)
                                         ((Single
                                           ((pattern (Var m))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var n))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var i))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var j))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        (UArray (UArray UMatrix))
                                        ((pattern (Lit Real 0.4))
                                         (meta
                                          ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (Assignment
                ((LVariable gq_vec)
                 ((Single
                   ((pattern (Var i))
                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                UVector
                ((pattern
                  (FunApp (Operator Times)
                   (((pattern
                      (FunApp (Operator PMinus)
                       (((pattern (Lit Real 1.0))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
                    ((pattern
                      (Indexed
                       ((pattern (Var p_vec))
                        (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
                       ((Single
                         ((pattern (Var i))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                     (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar k)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (Assignment
                                ((LVariable indexing_mat)
                                 ((Single
                                   ((pattern (Var k))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var i))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var j))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                                (UArray UMatrix)
                                ((pattern
                                  (FunApp (StanLib normal_rng FnRng)
                                   (((pattern (Lit Int 0))
                                     (meta
                                      ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                                    ((pattern (Lit Int 1))
                                     (meta
                                      ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern
           (FunApp (StanLib size FnPlain)
            (((pattern (Var indices))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern
                   (FunApp (StanLib size FnPlain)
                    (((pattern (Var indices))
                      (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Assignment
                        ((LVariable idx_res1)
                         ((Single
                           ((pattern (Var i))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                          (Single
                           ((pattern (Var j))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                        (UArray UMatrix)
                        ((pattern
                          (Indexed
                           ((pattern (Var indexing_mat))
                            (meta
                             ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
                           ((Single
                             ((pattern
                               (Indexed
                                ((pattern (Var indices))
                                 (meta
                                  ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
                                ((Single
                                  ((pattern (Var i))
                                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                            (Single
                             ((pattern
                               (Indexed
                                ((pattern (Var indices))
                                 (meta
                                  ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
                                ((Single
                                  ((pattern (Var j))
                                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable idx_res11) ()) (UArray UMatrix)
        ((pattern
          (Indexed
           ((pattern (Var indexing_mat))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
           ((MultiIndex
             ((pattern (Var indices))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))
            (MultiIndex
             ((pattern (Var indices))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (IfElse
        ((pattern
          (FunApp (Operator NEquals)
           (((pattern
              (Indexed
               ((pattern
                 (Indexed
                  ((pattern (Var indexing_mat))
                   (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
                  ((MultiIndex
                    ((pattern (Var indices))
                     (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))
                   (MultiIndex
                    ((pattern (Var indices))
                     (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
                (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
               ((Single
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Indexed
               ((pattern (Var idx_res1))
                (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
               ((Single
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
        ((pattern
          (Block
           (((pattern
              (NRFunApp (CompilerInternal FnReject)
               (((pattern (Lit Str "indexing test 1 failed"))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern
                   (FunApp (StanLib size FnPlain)
                    (((pattern (Var indices))
                      (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Assignment
                        ((LVariable idx_res2)
                         ((Single
                           ((pattern (Var i))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                          (Single
                           ((pattern (Var j))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                        (UArray UMatrix)
                        ((pattern
                          (Indexed
                           ((pattern (Var indexing_mat))
                            (meta
                             ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
                           ((Single
                             ((pattern (Var i))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                            (Single
                             ((pattern
                               (Indexed
                                ((pattern (Var indices))
                                 (meta
                                  ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))
                                ((Single
                                  ((pattern (Var j))
                                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                         (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable idx_res21) ()) (UArray UMatrix)
        ((pattern
          (Indexed
           ((pattern (Var indexing_mat))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
           (All
            (MultiIndex
             ((pattern (Var indices))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (IfElse
        ((pattern
          (FunApp (Operator NEquals)
           (((pattern
              (Indexed
               ((pattern
                 (Indexed
                  ((pattern (Var indexing_mat))
                   (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
                  (All
                   (MultiIndex
                    ((pattern (Var indices))
                     (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
                (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
               ((Single
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Indexed
               ((pattern (Var idx_res2))
                (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
               ((Single
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
        ((pattern
          (Block
           (((pattern
              (NRFunApp (CompilerInternal FnReject)
               (((pattern (Lit Str "indexing test 2 failed"))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar i)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern
           (FunApp (StanLib size FnPlain)
            (((pattern (Var indices))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar j)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar k)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern
                           (FunApp (StanLib size FnPlain)
                            (((pattern (Var indices))
                              (meta
                               ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (Assignment
                                ((LVariable idx_res3)
                                 ((Single
                                   ((pattern (Var i))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var j))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var k))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                                (UArray UMatrix)
                                ((pattern
                                  (Indexed
                                   ((pattern (Var indexing_mat))
                                    (meta
                                     ((type_ (UArray UMatrix)) (loc <opaque>)
                                      (adlevel DataOnly))))
                                   ((Single
                                     ((pattern
                                       (Indexed
                                        ((pattern (Var indices))
                                         (meta
                                          ((type_ (UArray UInt)) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((Single
                                          ((pattern (Var i))
                                           (meta
                                            ((type_ UInt) (loc <opaque>)
                                             (adlevel DataOnly))))))))
                                      (meta
                                       ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                    (Single
                                     ((pattern (Var j))
                                      (meta
                                       ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                    (Single
                                     ((pattern
                                       (Indexed
                                        ((pattern (Var indices))
                                         (meta
                                          ((type_ (UArray UInt)) (loc <opaque>)
                                           (adlevel DataOnly))))
                                        ((Single
                                          ((pattern (Var k))
                                           (meta
                                            ((type_ UInt) (loc <opaque>)
                                             (adlevel DataOnly))))))))
                                      (meta
                                       ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable idx_res31) ()) (UArray UMatrix)
        ((pattern
          (Indexed
           ((pattern (Var indexing_mat))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
           ((MultiIndex
             ((pattern (Var indices))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))
            All
            (MultiIndex
             ((pattern (Var indices))
              (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (IfElse
        ((pattern
          (FunApp (Operator NEquals)
           (((pattern
              (Indexed
               ((pattern
                 (Indexed
                  ((pattern (Var indexing_mat))
                   (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
                  ((MultiIndex
                    ((pattern (Var indices))
                     (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))
                   All
                   (MultiIndex
                    ((pattern (Var indices))
                     (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly))))))))
                (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
               ((Single
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
            ((pattern
              (Indexed
               ((pattern (Var idx_res3))
                (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
               ((Single
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (Single
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
             (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
        ((pattern
          (Block
           (((pattern
              (NRFunApp (CompilerInternal FnReject)
               (((pattern (Lit Str "indexing test 3 failed"))
                 (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
             (meta <opaque>)))))
         (meta <opaque>))
        ()))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable idx_res4) ()) (UArray URowVector)
        ((pattern
          (Indexed
           ((pattern (Var indexing_mat))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
           ((Between
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (Single
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            All)))
         (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable idx_res5) ()) (UArray UVector)
        ((pattern
          (Indexed
           ((pattern (Var indexing_mat))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
           ((Upfrom
             ((pattern (Lit Int 4))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (Between
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            (Single
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
         (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name gq_real_1d_ar)
          (var
           ((pattern (Var gq_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name gq_real_3d_ar)
          (var
           ((pattern (Var gq_real_3d_ar))
            (meta
             ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name gq_vec)
          (var
           ((pattern (Var gq_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Lower
            ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name gq_ar_mat)
          (var
           ((pattern (Var gq_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck
          (trans
           (Upper
            ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
          (var_name gq_ar_mat)
          (var
           ((pattern (Var gq_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        (((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name gq_simplex)
          (var
           ((pattern (Var gq_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name gq_1d_simplex)
          (var
           ((pattern (Var gq_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans Simplex) (var_name gq_3d_simplex)
          (var
           ((pattern (Var gq_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name gq_cfcov_54)
          (var
           ((pattern (Var gq_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name gq_cfcov_33)
          (var
           ((pattern (Var gq_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnCheck (trans CholeskyCov) (var_name gq_cfcov_33_ar)
          (var
           ((pattern (Var gq_cfcov_33_ar))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_r1)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_r2)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var N))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var gq_real_3d_ar))
                                       (meta
                                        ((type_ (UArray (UArray (UArray UReal))))
                                         (loc <opaque>) (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var gq_1d_vec))
                               (meta
                                ((type_ (UArray UVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var gq_3d_vec))
                                               (meta
                                                ((type_ (UArray (UArray (UArray UVector))))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_row_vec))
            (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var gq_1d_row_vec))
                               (meta
                                ((type_ (UArray URowVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var gq_3d_row_vec))
                                               (meta
                                                ((type_
                                                  (UArray (UArray (UArray URowVector))))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 4))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var gq_ar_mat))
                                               (meta
                                                ((type_ (UArray (UArray UMatrix)))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var gq_1d_simplex))
                               (meta
                                ((type_ (UArray UVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (NRFunApp
                                        (CompilerInternal
                                         (FnWriteParam (unconstrain_opt ())
                                          (var
                                           ((pattern
                                             (Indexed
                                              ((pattern (Var gq_3d_simplex))
                                               (meta
                                                ((type_ (UArray (UArray (UArray UVector))))
                                                 (loc <opaque>) (adlevel DataOnly))))
                                              ((Single
                                                ((pattern (Var idx4__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx3__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx2__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly)))))
                                               (Single
                                                ((pattern (Var idx1__))
                                                 (meta
                                                  ((type_ UInt) (loc <opaque>)
                                                   (adlevel DataOnly))))))))
                                            (meta
                                             ((type_ UReal) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        ()))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var gq_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var K))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var gq_cfcov_33_ar))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt ())
          (var
           ((pattern (Var indices))
            (meta ((type_ (UArray UInt)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var indexing_mat))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var idx_res1))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var idx_res2))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var idx_res3))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var idx_res11))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var idx_res21))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (NRFunApp
                                (CompilerInternal
                                 (FnWriteParam (unconstrain_opt ())
                                  (var
                                   ((pattern
                                     (Indexed
                                      ((pattern (Var idx_res31))
                                       (meta
                                        ((type_ (UArray UMatrix)) (loc <opaque>)
                                         (adlevel DataOnly))))
                                      ((Single
                                        ((pattern (Var idx3__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx2__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                       (Single
                                        ((pattern (Var idx1__))
                                         (meta
                                          ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                                    (meta
                                     ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                                ()))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var idx_res4))
                               (meta
                                ((type_ (UArray URowVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (NRFunApp
                        (CompilerInternal
                         (FnWriteParam (unconstrain_opt ())
                          (var
                           ((pattern
                             (Indexed
                              ((pattern (Var idx_res5))
                               (meta
                                ((type_ (UArray UVector)) (loc <opaque>)
                                 (adlevel DataOnly))))
                              ((Single
                                ((pattern (Var idx2__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                               (Single
                                ((pattern (Var idx1__))
                                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))))
                            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
                        ()))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))))
   (transform_inits
    (((pattern
       (Decl (decl_adtype DataOnly) (decl_id pos__) (decl_type (Sized SInt))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable pos__) ()) UInt
        ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_real)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_real))
          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_real))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_upper) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_upper)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_upper))
          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Var p_real))
              (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
          (var
           ((pattern (Var p_upper))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_lower) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_lower)) (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_lower))
          (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Upper
             ((pattern (Var p_upper))
              (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
          (var
           ((pattern (Var p_lower))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var offset_multiplier))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str offset_multiplier))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((OffsetMultiplier
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var offset_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id no_offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var no_offset_multiplier))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str no_offset_multiplier))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Multiplier
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var no_offset_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_no_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var offset_no_multiplier))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str offset_no_multiplier))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Offset
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var offset_no_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_real_1d_ar))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_real_1d_ar))
          (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_real_3d_ar))
          (meta
           ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_real_3d_ar))
          (meta
           ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_real_3d_ar))
            (meta
             ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_vec)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_vec))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_1d_vec))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_1d_vec))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_1d_vec))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_3d_vec))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_3d_vec))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_3d_vec))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_row_vec))
          (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_row_vec))
          (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_row_vec))
            (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_1d_row_vec))
          (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_1d_row_vec))
          (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_1d_row_vec))
            (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_3d_row_vec))
          (meta
           ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
            (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_3d_row_vec))
          (meta
           ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
            (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_3d_row_vec))
            (meta
             ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
              (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_mat)) (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_mat))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_mat))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_ar_mat))
          (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_ar_mat))
          (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((LowerUpper
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_simplex))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_simplex))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Simplex))
          (var
           ((pattern (Var p_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_1d_simplex))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_1d_simplex))
          (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Simplex))
          (var
           ((pattern (Var p_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_3d_simplex))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_3d_simplex))
          (meta
           ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Simplex))
          (var
           ((pattern (Var p_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_cfcov_54))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_cfcov_54))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (CholeskyCov))
          (var
           ((pattern (Var p_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_cfcov_33))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_cfcov_33))
          (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (CholeskyCov))
          (var
           ((pattern (Var p_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var p_cfcov_33_ar))
          (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str p_cfcov_33_ar))
          (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (CholeskyCov))
          (var
           ((pattern (Var p_cfcov_33_ar))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id x_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var x_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str x_p))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var x_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id y_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (NRFunApp (CompilerInternal FnReadData)
        (((pattern (Var y_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Var context__))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Str y_p))
          (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var y_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))))
   (unconstrain_array
    (((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_real) ()) UReal
        ((pattern (FunApp (CompilerInternal FnReadDeserializer) ()))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_real))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_upper) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_upper) ()) UReal
        ((pattern (FunApp (CompilerInternal FnReadDeserializer) ()))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Var p_real))
              (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
          (var
           ((pattern (Var p_upper))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_lower) (decl_type (Sized SReal))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_lower) ()) UReal
        ((pattern (FunApp (CompilerInternal FnReadDeserializer) ()))
         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Upper
             ((pattern (Var p_upper))
              (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable)))))))
          (var
           ((pattern (Var p_lower))
            (meta ((type_ UReal) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable offset_multiplier) ()) (UArray UReal)
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((OffsetMultiplier
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var offset_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id no_offset_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable no_offset_multiplier) ()) (UArray UReal)
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Multiplier
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var no_offset_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id offset_no_multiplier)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable offset_no_multiplier) ()) (UArray UReal)
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Offset
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var offset_no_multiplier))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_1d_ar)
        (decl_type
         (Sized
          (SArray SReal
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_real_1d_ar) ()) (UArray UReal)
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_real_1d_ar))
            (meta ((type_ (UArray UReal)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_real_3d_ar)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray SReal
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var M))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var N))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (Assignment
                                ((LVariable p_real_3d_ar)
                                 ((Single
                                   ((pattern (Var idx3__))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var idx2__))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var idx1__))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                                UReal
                                ((pattern
                                  (FunApp (CompilerInternal FnReadDeserializer) ()))
                                 (meta
                                  ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_real_3d_ar))
            (meta
             ((type_ (UArray (UArray (UArray UReal)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_vec)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_vec) ()) UVector
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((Lower
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_vec))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_vec)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Assignment
                        ((LVariable p_1d_vec)
                         ((Single
                           ((pattern (Var idx2__))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                          (Single
                           ((pattern (Var idx1__))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                        UVector
                        ((pattern (FunApp (CompilerInternal FnReadDeserializer) ()))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_1d_vec))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable p_3d_vec)
                                         ((Single
                                           ((pattern (Var idx4__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx3__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx2__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx1__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        UVector
                                        ((pattern
                                          (FunApp (CompilerInternal FnReadDeserializer) ()))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_3d_vec))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_row_vec)
        (decl_type
         (Sized
          (SRowVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_row_vec) ()) URowVector
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ URowVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_row_vec))
            (meta ((type_ URowVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Assignment
                        ((LVariable p_1d_row_vec)
                         ((Single
                           ((pattern (Var idx2__))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                          (Single
                           ((pattern (Var idx1__))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                        URowVector
                        ((pattern (FunApp (CompilerInternal FnReadDeserializer) ()))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_1d_row_vec))
            (meta ((type_ (UArray URowVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_row_vec)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SRowVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable p_3d_row_vec)
                                         ((Single
                                           ((pattern (Var idx4__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx3__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx2__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx1__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        URowVector
                                        ((pattern
                                          (FunApp (CompilerInternal FnReadDeserializer) ()))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_3d_row_vec))
            (meta
             ((type_ (UArray (UArray (UArray URowVector)))) (loc <opaque>)
              (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_mat)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_mat) ()) UMatrix
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var p_mat))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_ar_mat)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SMatrix AoS
             ((pattern (Lit Int 2))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 3))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 2))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Lit Int 5))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Lit Int 4))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable p_ar_mat)
                                         ((Single
                                           ((pattern (Var idx4__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx3__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx2__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx1__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        UMatrix
                                        ((pattern
                                          (FunApp (CompilerInternal FnReadDeserializer) ()))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam
          (unconstrain_opt
           ((LowerUpper
             ((pattern (Lit Int 0))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (var
           ((pattern (Var p_ar_mat))
            (meta ((type_ (UArray (UArray UMatrix))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_simplex)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_simplex) ()) UVector
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Simplex))
          (var
           ((pattern (Var p_simplex))
            (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_1d_simplex)
        (decl_type
         (Sized
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var N))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (Assignment
                        ((LVariable p_1d_simplex)
                         ((Single
                           ((pattern (Var idx2__))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                          (Single
                           ((pattern (Var idx1__))
                            (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                        UVector
                        ((pattern (FunApp (CompilerInternal FnReadDeserializer) ()))
                         (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Simplex))
          (var
           ((pattern (Var p_1d_simplex))
            (meta ((type_ (UArray UVector)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_3d_simplex)
        (decl_type
         (Sized
          (SArray
           (SArray
            (SArray
             (SVector AoS
              ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
             ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
            ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Var K))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var M))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (For (loopvar idx4__)
                                (lower
                                 ((pattern (Lit Int 1))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (upper
                                 ((pattern (Var N))
                                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                (body
                                 ((pattern
                                   (Block
                                    (((pattern
                                       (Assignment
                                        ((LVariable p_3d_simplex)
                                         ((Single
                                           ((pattern (Var idx4__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx3__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx2__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))
                                          (Single
                                           ((pattern (Var idx1__))
                                            (meta
                                             ((type_ UInt) (loc <opaque>)
                                              (adlevel DataOnly)))))))
                                        UVector
                                        ((pattern
                                          (FunApp (CompilerInternal FnReadDeserializer) ()))
                                         (meta
                                          ((type_ UReal) (loc <opaque>)
                                           (adlevel AutoDiffable))))))
                                      (meta <opaque>)))))
                                  (meta <opaque>)))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Simplex))
          (var
           ((pattern (Var p_3d_simplex))
            (meta
             ((type_ (UArray (UArray (UArray UVector)))) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_54)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_cfcov_54) ()) UMatrix
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (CholeskyCov))
          (var
           ((pattern (Var p_cfcov_54))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33)
        (decl_type
         (Sized
          (SMatrix AoS
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable p_cfcov_33) ()) UMatrix
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UMatrix) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (CholeskyCov))
          (var
           ((pattern (Var p_cfcov_33))
            (meta ((type_ UMatrix) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id p_cfcov_33_ar)
        (decl_type
         (Sized
          (SArray
           (SMatrix AoS
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
            ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (For (loopvar idx1__)
        (lower
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (upper
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
        (body
         ((pattern
           (Block
            (((pattern
               (For (loopvar idx2__)
                (lower
                 ((pattern (Lit Int 1))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (upper
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                (body
                 ((pattern
                   (Block
                    (((pattern
                       (For (loopvar idx3__)
                        (lower
                         ((pattern (Lit Int 1))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (upper
                         ((pattern (Var K))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                        (body
                         ((pattern
                           (Block
                            (((pattern
                               (Assignment
                                ((LVariable p_cfcov_33_ar)
                                 ((Single
                                   ((pattern (Var idx3__))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var idx2__))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
                                  (Single
                                   ((pattern (Var idx1__))
                                    (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                                UMatrix
                                ((pattern
                                  (FunApp (CompilerInternal FnReadDeserializer) ()))
                                 (meta
                                  ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
                              (meta <opaque>)))))
                          (meta <opaque>)))))
                      (meta <opaque>)))))
                  (meta <opaque>)))))
              (meta <opaque>)))))
          (meta <opaque>)))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (CholeskyCov))
          (var
           ((pattern (Var p_cfcov_33_ar))
            (meta ((type_ (UArray UMatrix)) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id x_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable x_p) ()) UVector
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var x_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))
     ((pattern
       (Decl (decl_adtype AutoDiffable) (decl_id y_p)
        (decl_type
         (Sized
          (SVector AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
        (initialize Default) (decl_annotations ())))
      (meta <opaque>))
     ((pattern
       (Assignment ((LVariable y_p) ()) UVector
        ((pattern
          (FunApp (CompilerInternal FnReadDeserializer)
           (((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
         (meta ((type_ UVector) (loc <opaque>) (adlevel AutoDiffable))))))
      (meta <opaque>))
     ((pattern
       (NRFunApp
        (CompilerInternal
         (FnWriteParam (unconstrain_opt (Identity))
          (var
           ((pattern (Var y_p)) (meta ((type_ UVector) (loc <opaque>) (adlevel DataOnly)))))))
        ()))
      (meta <opaque>))))
   (output_vars
    ((p_real <opaque>
      ((out_unconstrained_st SReal) (out_constrained_st SReal) (out_block Parameters)
       (out_trans Identity) (out_annotations ())))
     (p_upper <opaque>
      ((out_unconstrained_st SReal) (out_constrained_st SReal) (out_block Parameters)
       (out_trans
        (Lower
         ((pattern (Var p_real))
          (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
       (out_annotations ())))
     (p_lower <opaque>
      ((out_unconstrained_st SReal) (out_constrained_st SReal) (out_block Parameters)
       (out_trans
        (Upper
         ((pattern (Var p_upper))
          (meta ((type_ UReal) (loc <opaque>) (adlevel AutoDiffable))))))
       (out_annotations ())))
     (offset_multiplier <opaque>
      ((out_unconstrained_st
        (SArray SReal
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray SReal
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters)
       (out_trans
        (OffsetMultiplier
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (no_offset_multiplier <opaque>
      ((out_unconstrained_st
        (SArray SReal
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray SReal
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters)
       (out_trans
        (Multiplier
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (offset_no_multiplier <opaque>
      ((out_unconstrained_st
        (SArray SReal
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray SReal
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters)
       (out_trans
        (Offset
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (p_real_1d_ar <opaque>
      ((out_unconstrained_st
        (SArray SReal
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray SReal
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters)
       (out_trans
        (Lower
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (p_real_3d_ar <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray SReal
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray SReal
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters)
       (out_trans
        (Lower
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (p_vec <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters)
       (out_trans
        (Lower
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (p_1d_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (p_3d_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (p_row_vec <opaque>
      ((out_unconstrained_st
        (SRowVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SRowVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (p_1d_row_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (p_3d_row_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (p_mat <opaque>
      ((out_unconstrained_st
        (SMatrix AoS
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (p_ar_mat <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SMatrix AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SMatrix AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters)
       (out_trans
        (LowerUpper
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (p_simplex <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Minus)
            (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Simplex) (out_annotations ())))
     (p_1d_simplex <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern
            (FunApp (Operator Minus)
             (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern (Lit Int 1))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Simplex) (out_annotations ())))
     (p_3d_simplex <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern
              (FunApp (Operator Minus)
               (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Simplex) (out_annotations ())))
     (p_cfcov_54 <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Plus)
            (((pattern
               (FunApp (Operator Plus)
                (((pattern
                   (FunApp (Operator Divide)
                    (((pattern
                       (FunApp (Operator Times)
                        (((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern
                           (FunApp (Operator Minus)
                            (((pattern (Lit Int 4))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 2))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern
               (FunApp (Operator Times)
                (((pattern
                   (FunApp (Operator Minus)
                    (((pattern (Lit Int 5))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 4))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans CholeskyCov) (out_annotations ())))
     (p_cfcov_33 <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Plus)
            (((pattern
               (FunApp (Operator Plus)
                (((pattern
                   (FunApp (Operator Divide)
                    (((pattern
                       (FunApp (Operator Times)
                        (((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern
                           (FunApp (Operator Minus)
                            (((pattern (Lit Int 3))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 2))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern
               (FunApp (Operator Times)
                (((pattern
                   (FunApp (Operator Minus)
                    (((pattern (Lit Int 3))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 3))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans CholeskyCov) (out_annotations ())))
     (p_cfcov_33_ar <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern
            (FunApp (Operator Plus)
             (((pattern
                (FunApp (Operator Plus)
                 (((pattern
                    (FunApp (Operator Divide)
                     (((pattern
                        (FunApp (Operator Times)
                         (((pattern (Lit Int 3))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                          ((pattern
                            (FunApp (Operator Minus)
                             (((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Lit Int 2))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Lit Int 3))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern
                (FunApp (Operator Times)
                 (((pattern
                    (FunApp (Operator Minus)
                     (((pattern (Lit Int 3))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Lit Int 3))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Lit Int 3))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans CholeskyCov) (out_annotations ())))
     (x_p <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (y_p <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block Parameters) (out_trans Identity) (out_annotations ())))
     (tp_real_1d_ar <opaque>
      ((out_unconstrained_st
        (SArray SReal
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray SReal
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters)
       (out_trans
        (Lower
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (tp_real_3d_ar <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray SReal
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray SReal
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters)
       (out_trans
        (Lower
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (tp_vec <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters)
       (out_trans
        (Upper
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (tp_1d_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (tp_3d_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (tp_row_vec <opaque>
      ((out_unconstrained_st
        (SRowVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SRowVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (tp_1d_row_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (tp_3d_row_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (tp_mat <opaque>
      ((out_unconstrained_st
        (SMatrix AoS
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (tp_ar_mat <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SMatrix AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SMatrix AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters)
       (out_trans
        (LowerUpper
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (tp_simplex <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Minus)
            (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Simplex) (out_annotations ())))
     (tp_1d_simplex <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern
            (FunApp (Operator Minus)
             (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern (Lit Int 1))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Simplex) (out_annotations ())))
     (tp_3d_simplex <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern
              (FunApp (Operator Minus)
               (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Simplex) (out_annotations ())))
     (tp_cfcov_54 <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Plus)
            (((pattern
               (FunApp (Operator Plus)
                (((pattern
                   (FunApp (Operator Divide)
                    (((pattern
                       (FunApp (Operator Times)
                        (((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern
                           (FunApp (Operator Minus)
                            (((pattern (Lit Int 4))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 2))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern
               (FunApp (Operator Times)
                (((pattern
                   (FunApp (Operator Minus)
                    (((pattern (Lit Int 5))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 4))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans CholeskyCov) (out_annotations ())))
     (tp_cfcov_33 <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Plus)
            (((pattern
               (FunApp (Operator Plus)
                (((pattern
                   (FunApp (Operator Divide)
                    (((pattern
                       (FunApp (Operator Times)
                        (((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern
                           (FunApp (Operator Minus)
                            (((pattern (Lit Int 3))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 2))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern
               (FunApp (Operator Times)
                (((pattern
                   (FunApp (Operator Minus)
                    (((pattern (Lit Int 3))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 3))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans CholeskyCov) (out_annotations ())))
     (tp_cfcov_33_ar <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern
            (FunApp (Operator Plus)
             (((pattern
                (FunApp (Operator Plus)
                 (((pattern
                    (FunApp (Operator Divide)
                     (((pattern
                        (FunApp (Operator Times)
                         (((pattern (Lit Int 3))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                          ((pattern
                            (FunApp (Operator Minus)
                             (((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Lit Int 2))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Lit Int 3))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern
                (FunApp (Operator Times)
                 (((pattern
                    (FunApp (Operator Minus)
                     (((pattern (Lit Int 3))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Lit Int 3))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Lit Int 3))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans CholeskyCov) (out_annotations ())))
     (theta_p <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (tp_real <opaque>
      ((out_unconstrained_st SReal) (out_constrained_st SReal)
       (out_block TransformedParameters) (out_trans Identity) (out_annotations ())))
     (gq_r1 <opaque>
      ((out_unconstrained_st SReal) (out_constrained_st SReal)
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (gq_r2 <opaque>
      ((out_unconstrained_st SReal) (out_constrained_st SReal)
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (gq_real_1d_ar <opaque>
      ((out_unconstrained_st
        (SArray SReal
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray SReal
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities)
       (out_trans
        (Lower
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (gq_real_3d_ar <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray SReal
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray SReal
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities)
       (out_trans
        (Lower
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (gq_vec <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities)
       (out_trans
        (Upper
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (gq_1d_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (gq_3d_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (gq_row_vec <opaque>
      ((out_unconstrained_st
        (SRowVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SRowVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (gq_1d_row_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (gq_3d_row_vec <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SRowVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (gq_ar_mat <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SMatrix AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SMatrix AoS
           ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
           ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities)
       (out_trans
        (LowerUpper
         ((pattern (Lit Int 0)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 1)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_annotations ())))
     (gq_simplex <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Minus)
            (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern (Lit Int 1))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SVector AoS
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Simplex) (out_annotations ())))
     (gq_1d_simplex <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern
            (FunApp (Operator Minus)
             (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern (Lit Int 1))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SVector AoS
          ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Simplex) (out_annotations ())))
     (gq_3d_simplex <opaque>
      ((out_unconstrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern
              (FunApp (Operator Minus)
               (((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                ((pattern (Lit Int 1))
                 (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
             (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SArray
          (SArray
           (SVector AoS
            ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
           ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
          ((pattern (Var M)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var N)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Simplex) (out_annotations ())))
     (gq_cfcov_54 <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Plus)
            (((pattern
               (FunApp (Operator Plus)
                (((pattern
                   (FunApp (Operator Divide)
                    (((pattern
                       (FunApp (Operator Times)
                        (((pattern (Lit Int 4))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern
                           (FunApp (Operator Minus)
                            (((pattern (Lit Int 4))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 2))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern
               (FunApp (Operator Times)
                (((pattern
                   (FunApp (Operator Minus)
                    (((pattern (Lit Int 5))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 4))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 4))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans CholeskyCov) (out_annotations ())))
     (gq_cfcov_33 <opaque>
      ((out_unconstrained_st
        (SVector AoS
         ((pattern
           (FunApp (Operator Plus)
            (((pattern
               (FunApp (Operator Plus)
                (((pattern
                   (FunApp (Operator Divide)
                    (((pattern
                       (FunApp (Operator Times)
                        (((pattern (Lit Int 3))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                         ((pattern
                           (FunApp (Operator Minus)
                            (((pattern (Lit Int 3))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                             ((pattern (Lit Int 1))
                              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 2))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
             ((pattern
               (FunApp (Operator Times)
                (((pattern
                   (FunApp (Operator Minus)
                    (((pattern (Lit Int 3))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                     ((pattern (Lit Int 3))
                      (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                 ((pattern (Lit Int 3))
                  (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
              (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
          (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SMatrix AoS
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans CholeskyCov) (out_annotations ())))
     (gq_cfcov_33_ar <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern
            (FunApp (Operator Plus)
             (((pattern
                (FunApp (Operator Plus)
                 (((pattern
                    (FunApp (Operator Divide)
                     (((pattern
                        (FunApp (Operator Times)
                         (((pattern (Lit Int 3))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                          ((pattern
                            (FunApp (Operator Minus)
                             (((pattern (Lit Int 3))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                              ((pattern (Lit Int 1))
                               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Lit Int 2))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Lit Int 3))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
              ((pattern
                (FunApp (Operator Times)
                 (((pattern
                    (FunApp (Operator Minus)
                     (((pattern (Lit Int 3))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                      ((pattern (Lit Int 3))
                       (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
                  ((pattern (Lit Int 3))
                   (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
               (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))))
           (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Var K)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans CholeskyCov) (out_annotations ())))
     (indices <opaque>
      ((out_unconstrained_st
        (SArray SInt
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray SInt
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (indexing_mat <opaque>
      ((out_unconstrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res1 <opaque>
      ((out_unconstrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res2 <opaque>
      ((out_unconstrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res3 <opaque>
      ((out_unconstrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res11 <opaque>
      ((out_unconstrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res21 <opaque>
      ((out_unconstrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 5)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res31 <opaque>
      ((out_unconstrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SMatrix AoS
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))
          ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res4 <opaque>
      ((out_unconstrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SRowVector AoS
          ((pattern (Lit Int 4)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 3)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))
     (idx_res5 <opaque>
      ((out_unconstrained_st
        (SArray
         (SVector AoS
          ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_constrained_st
        (SArray
         (SVector AoS
          ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly)))))
         ((pattern (Lit Int 2)) (meta ((type_ UInt) (loc <opaque>) (adlevel DataOnly))))))
       (out_block GeneratedQuantities) (out_trans Identity) (out_annotations ())))))
   (prog_name mother_model) (prog_path mother.stan))
