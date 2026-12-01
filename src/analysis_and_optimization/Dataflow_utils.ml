open Std
open Middle
open Dataflow_types
open Mir_utils

(** Merge two maps whose values are sets, and union the sets when there's a
    collision. *)
let merge_set_maps (module M : Map.S) m1 m2 =
  let merge_map_elems _ e1 e2 = Some (Set.Poly.union e1 e2) in
  M.union ~f:merge_map_elems m1 m2

(** See interface file *)
let build_statement_map extract metadata stmt =
  let rec build_statement_map_rec next_label map stmt =
    let this_label = next_label in
    let next_label' = next_label + 1 in
    let f (label, map) stmt = build_statement_map_rec label map stmt in
    let (next_label'', map), built =
      fwd_traverse_statement (extract stmt) ~init:(next_label', map) ~f in
    ( ( next_label''
      , LabelMap.add map ~key:this_label ~data:(built, metadata stmt) )
    , this_label ) in
  let (_, map), _ = build_statement_map_rec 1 LabelMap.empty stmt in
  map

(* TODO: this currently does not seem to be labelling inside function bodies.
   Could we also do that? *)

(** See interface file *)
let rec build_recursive_statement rebuild statement_map label =
  let stmt_ints, meta = LabelMap.find label statement_map in
  let build_stmt = build_recursive_statement rebuild statement_map in
  let stmt = Stmt.Pattern.map Fun.id build_stmt stmt_ints in
  rebuild stmt meta

(** Represents the state required to build control flow information during an
    MIR traversal, where
    - breaks is the set of Breaks seen since the beginning of their loop
    - continues is the set of Continues seen since the beginning of their loop
    - returns is the set of Returns seen since the beginning of their function
      definition
    - exits is the set of nodes that could have been the last one to execute
      before this node *)
type cf_state =
  { breaks: label Set.Poly.t
  ; continues: label Set.Poly.t
  ; returns: label Set.Poly.t
  ; exits: label Set.Poly.t }

(** Represents the control flow information at each node in the control graph,
    where
    - predecessors points to the nodes which could have executed before this
      node
    - controls records the enclosing branches and loops, and jumps which
      influence the execution of this node *)
type cf_edges = {predecessors: label Set.Poly.t; controls: controls}

(** Join the state of a controlflow traversal across different branches of
    execution such as over if/else branch. *)
let join_cf_states (state1 : cf_state) (state2 : cf_state) : cf_state =
  { breaks= Set.Poly.union state1.breaks state2.breaks
  ; continues= Set.Poly.union state1.continues state2.continues
  ; returns= Set.Poly.union state1.returns state2.returns
  ; exits= Set.Poly.union state1.exits state2.exits }

(** Check if the statement controls the execution of its substatements. *)
let is_ctrl_flow pattern =
  match pattern with
  | Stmt.Pattern.IfElse _ -> true
  | While _ -> true
  | For _ -> true
  | _ -> false

(* [build_statement_map] numbers MIR statements starting at 1. *)
let exit_label = 0

(** Simultaneously builds the controlflow parent graph, the predecessor graph
    and the exit set of a statement. It's advantageous to build them together
    because they both rely on some of the same Break, Continue and Return
    bookkeeping. *)
let build_cf_graphs ?(flatten_loops = false) ?(blocks_after_body = true)
    statement_map =
  let rec build_cf_graph_rec (enclosing : enclosing_control list) ~next
      ~break_to ~continue_to
      ((in_state, in_map) : cf_state * cf_edges LabelMap.t) (label : label) :
      cf_state * cf_edges LabelMap.t =
    let stmt, _ = LabelMap.find label statement_map in
    let substmt_preds =
      match stmt with
      | (Stmt.Pattern.Block _ | Profile _) when blocks_after_body ->
          in_state.exits
      | _ -> Set.Poly.singleton label in
    (* The accumulated state after traversing substatements *)
    let child_init = {in_state with exits= substmt_preds} in
    let successors, (substmt_state_unlooped, substmt_map) =
      match stmt with
      | IfElse (_, then_s, else_s_opt) ->
          let visit side =
            build_cf_graph_rec
              (enclosing @ [{id= label; side= Some side}])
              ~next ~break_to ~continue_to in
          let then_state, after_then_map =
            visit Then (child_init, in_map) then_s in
          ( Branch (then_s, Option.value else_s_opt ~default:next)
          , Option.value_map else_s_opt
              ~default:(join_cf_states then_state child_init, after_then_map)
              ~f:(fun else_s ->
                (* The control-flow state starts from the same point on both
                   branches. The graph map is only an accumulator of uniquely
                   labelled nodes, so carry it through the branches instead of
                   persistently unioning two maps that share the whole
                   prefix. *)
                let else_state, after_both_map =
                  visit Else (child_init, after_then_map) else_s in
                (join_cf_states then_state else_state, after_both_map)) )
      | For {body; _} | While (_, body) ->
          let enclosing = enclosing @ [{id= label; side= None}] in
          ( Branch (body, next)
          , build_cf_graph_rec enclosing ~next:label ~break_to:next
              ~continue_to:label (child_init, in_map) body )
      | Block children | Profile (_, children) | SList children ->
          let next_child children =
            Option.value (List.hd children) ~default:next in
          let rec visit_children state = function
            | [] -> state
            | child :: rest ->
                let state =
                  build_cf_graph_rec enclosing ~next:(next_child rest) ~break_to
                    ~continue_to state child in
                visit_children state rest in
          ( Goto (next_child children)
          , visit_children (child_init, in_map) children )
      | Break -> (Goto break_to, (child_init, in_map))
      | Continue -> (Goto continue_to, (child_init, in_map))
      | Return _ | NRFunApp (CompilerInternal (FnReject | FnFatalError), _) ->
          (Goto exit_label, (child_init, in_map))
      | Assignment _ | TargetPE _ | JacobianPE _ | NRFunApp _ | Decl _ | Skip ->
          (Goto next, (child_init, in_map)) in
    (* If the statement is a loop, we need to include the loop body exits as
       predecessors of the loop *)
    let substmt_state, predecessors =
      match stmt with
      | For _ | While _ ->
          (* Loop statements are preceded by:

             1. The statements that come before the loop

             2. The natural exit points of the loop body

             3. Continue statements in the loop body This comment mangling
             brought to you by the autoformatter *)
          let loop_predecessors =
            Set.Poly.union_list
              [ (*1*) in_state.exits; (*2*) substmt_state_unlooped.exits; (*3*)
                Set.Poly.diff substmt_state_unlooped.continues
                  in_state.continues ] in
          (* Loop exits are:

             1. The loop node itself, since the last action of a typical loop
             execution is to check if there are any iterations remaining

             2. Break statements in the loop body, since broken loops don't
             execute the loop statement *)
          let loop_exits =
            if flatten_loops then substmt_state_unlooped.exits
            else
              Set.Poly.union_list
                [ (*1*) Set.Poly.singleton label; (*2*)
                  Set.Poly.diff substmt_state_unlooped.breaks in_state.breaks ]
          in
          ({substmt_state_unlooped with exits= loop_exits}, loop_predecessors)
      | (Block _ | Profile _) when blocks_after_body ->
          (* Block statements are preceded by the natural exit points of the
             block body *)
          let block_predecessors = substmt_state_unlooped.exits in
          (* Block exits are just the block node *)
          let block_exits = Set.Poly.singleton label in
          ({substmt_state_unlooped with exits= block_exits}, block_predecessors)
      | _ -> (substmt_state_unlooped, in_state.exits) in
    (* Some statements interact with the break/return/continue states E.g.,
       loops nullify breaks and continues in their body, but are still affected
       by breaks and input continues *)
    let breaks_out, returns_out, continues_out, extra_cf_deps =
      match stmt with
      | Break ->
          ( Set.Poly.add label substmt_state.breaks
          , substmt_state.returns
          , substmt_state.continues
          , Set.Poly.empty )
      | Return _ ->
          ( substmt_state.breaks
          , Set.Poly.add label substmt_state.returns
          , substmt_state.continues
          , Set.Poly.empty )
      | Continue ->
          ( substmt_state.breaks
          , substmt_state.returns
          , Set.Poly.add label substmt_state.continues
          , Set.Poly.empty )
      | While _ | For _ ->
          ( in_state.breaks
          , substmt_state.returns
          , in_state.continues
          , Set.Poly.union substmt_state.breaks substmt_state.returns )
      | _ ->
          ( substmt_state.breaks
          , substmt_state.returns
          , substmt_state.continues
          , Set.Poly.empty ) in
    let jump_ids =
      Set.Poly.union_list [in_state.returns; in_state.continues; extra_cf_deps]
    in
    ( { breaks= breaks_out
      ; continues= continues_out
      ; returns= returns_out
      ; exits= substmt_state.exits }
    , LabelMap.add substmt_map ~key:label
        ~data:{controls= {enclosing; jump_ids; successors}; predecessors} )
  in
  let state, edges =
    build_cf_graph_rec [] ~next:exit_label ~break_to:exit_label
      ~continue_to:exit_label
      ( { breaks= Set.Poly.empty
        ; continues= Set.Poly.empty
        ; returns= Set.Poly.empty
        ; exits= Set.Poly.empty }
      , LabelMap.empty )
      1 in
  ( state.exits
  , LabelMap.map edges ~f:(fun e -> e.predecessors)
  , LabelMap.map edges ~f:(fun e -> e.controls) )

let enclosing_loop_ids (statement_id : label)
    (statement_pattern : ('e, 's) Stmt.Pattern.t)
    (statement_controls : controls) : label list =
  List.filter_map statement_controls.enclosing ~f:(function
    | {id; side= None} -> Some id
    | {side= Some _; _} -> None)
  @ match statement_pattern with For _ | While _ -> [statement_id] | _ -> []

let build_controls statement_map =
  let _, _, controls = build_cf_graphs statement_map in
  controls

let get_control_dependencies controls =
  let size = LabelMap.cardinal controls + 1 in
  let predecessors = Array.make size [] in
  let reachable = Array.make size false in
  let rec visit id =
    if id <> exit_label && not reachable.(id) then (
      reachable.(id) <- true;
      let edge target =
        predecessors.(target) <- id :: predecessors.(target);
        visit target in
      match (LabelMap.find id controls).successors with
      | Goto target -> edge target
      | Branch (yes, no) ->
          edge yes;
          edge no) in
  visit 1;
  (* A statement postdominates a label if every path from that label to exit
     passes through the statement. At a branch, intersect the sets for its two
     successors. An unknown set places no restriction until a path to exit has
     been found. *)
  let postdom = Array.make size None in
  postdom.(exit_label) <- Some (Set.Poly.singleton exit_label);
  let pending = Queue.create () in
  let enqueue id = Queue.add id pending in
  List.iter predecessors.(exit_label) ~f:enqueue;
  while not (Queue.is_empty pending) do
    let id = Queue.take pending in
    let successors_postdom =
      match (LabelMap.find id controls).successors with
      | Goto target -> postdom.(target)
      | Branch (yes, no) ->
          Option.blend Set.Poly.inter postdom.(yes) postdom.(no) in
    let updated = Option.map successors_postdom ~f:(Set.Poly.add id) in
    if not (Option.equal Set.Poly.equal updated postdom.(id)) then (
      postdom.(id) <- updated;
      List.iter predecessors.(id) ~f:enqueue)
  done;
  (* A branch directly controls the statements that postdominate exactly one of
     its two successors. *)
  let direct = Array.make size Set.Poly.empty in
  LabelMap.iter controls ~f:(fun ~key:id ~data:control ->
      match control.successors with
      | Branch (yes, no) when reachable.(id) ->
          let yes = Option.get postdom.(yes) and no = Option.get postdom.(no) in
          let add_branch label =
            direct.(label) <- Set.Poly.add id direct.(label) in
          Set.Poly.iter (Set.Poly.diff yes no) ~f:add_branch;
          Set.Poly.iter (Set.Poly.diff no yes) ~f:add_branch
      | _ -> ());
  let rec collect id seen =
    if Set.Poly.mem id seen then seen
    else Set.Poly.fold direct.(id) ~init:(Set.Poly.add id seen) ~f:collect in
  fun id -> Set.Poly.fold direct.(id) ~init:Set.Poly.empty ~f:collect

(** See interface file *)
let build_cf_graph statement_map =
  let controls = build_controls statement_map in
  let dependencies = get_control_dependencies controls in
  LabelMap.mapi controls ~f:(fun id _ -> dependencies id)

(** See interface file *)
let build_predecessor_graph ?(flatten_loops = false) ?(blocks_after_body = true)
    statement_map =
  let exits, pred_graph, _ =
    build_cf_graphs ~flatten_loops ~blocks_after_body statement_map in
  (exits, pred_graph)
