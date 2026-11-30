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

let function_body_exn (mir : Middle.Program.Typed.t) name =
  match
    List.find_map mir.functions_block ~f:(fun f ->
        if String.equal f.Middle.Program.fdname name then f.fdbody else None)
  with
  | Some body -> body
  | None -> Fmt.failwith "No body for function %s" name

let statement_map ?(block = `Model) source =
  let open Middle in
  let mir = mir_of_string (String.trim source) in
  let body =
    match block with
    | `Model -> Stmt.{meta= Location_span.empty; pattern= SList mir.log_prob}
    | `Function name -> function_body_exn mir name in
  Analysis_and_optimization.Dataflow_utils.build_statement_map
    (fun Stmt.{pattern; _} -> pattern)
    (fun Stmt.{meta; _} -> meta)
    body

let describe_line source =
  let lines = String.split_lines (String.trim source) |> Array.of_list in
  fun line -> Printf.sprintf "line %d: %s" line (String.trim lines.(line - 1))

let print_related heading = function
  | [] -> Fmt.pr "  %s: none@." heading
  | statements ->
      Fmt.pr "  %s:@." heading;
      List.iter statements ~f:(Fmt.pr "    %s@.")

let statement_on_line statements ~line_of line =
  let matches =
    Analysis_and_optimization.Dataflow_types.LabelMap.bindings statements
    |> List.filter ~f:(fun (_, (stmt, info)) ->
        match stmt with
        | Middle.Stmt.Pattern.Block _ | SList _ -> false
        | _ -> line_of info = line) in
  match matches with
  | [statement] -> statement
  | _ ->
      Fmt.failwith "Expected one statement on line %d, found %d" line
        (List.length matches)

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
