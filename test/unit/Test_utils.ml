open Frontend
open Std
open Result.Syntax

let untyped_ast_of_string s =
  let res, warnings = Parse.parse_program (`Code s) in
  Fmt.epr "%a" (Fmt.list ~sep:Fmt.nop Warnings.pp) warnings;
  res

let error_to_string ~code =
  Fmt.str "%a" (Errors.pp ?printed_filename:None ?code:(Some code))

let typed_ast_of_string_exn code =
  let ast =
    let* ast = untyped_ast_of_string code in
    Typechecker.check_program ~allow_undefined_functions:true ast
    |> Result.map_error ~f:(fun e -> Errors.Semantic_error e) in
  ast |> Result.map_error ~f:(error_to_string ~code) |> Result.get_ok' |> fst

let mir_of_string s = typed_ast_of_string_exn s |> Ast_to_Mir.trans_prog ""

let print_labels statements i line : unit =
  let labels =
    List.filter_map statements ~f:(fun (label, (stmt, line_num)) ->
        match stmt with
        | Middle.Stmt.Pattern.Block _ | SList _ -> None
        | _ -> Option.some_if (line_num = i + 1) (Int.to_string label)) in
  match labels with
  | [] -> print_endline line
  | _ -> Fmt.pr "%s // label: %s@." line (String.concat ~sep:", " labels)

let function_body_exn (mir : Middle.Program.Typed.t) name :
    Middle.Stmt.Located.t =
  match
    List.find_map mir.functions_block ~f:(fun f ->
        if String.equal f.Middle.Program.fdname name then f.fdbody else None)
  with
  | Some body -> body
  | None -> Fmt.failwith "No body for function %s" name

(** Compile a program to optimized MIR through the same driver path as stanc, so
    [flags] selects the optimizations exactly like the command line does. *)
let compile_mir code flags =
  (* stan2mir sets the global model name, which later mir_of_string calls
     read *)
  let model_name = !Typechecker.model_name in
  Fun.protect
    ~finally:(fun () -> Typechecker.model_name := model_name)
    (fun () ->
      match
        Driver.Entry.stan2mir "entry_test_model" (`Code code) flags (fun _ ->
            ())
      with
      | Ok mir -> mir
      | Error error -> failwith (error_to_string ~code error))
