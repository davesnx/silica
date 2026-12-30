open Silica
module Memory = Silica_memory

let element = Node.element
let text = Node.text
let id value = Attr.string "id" value

module Job = struct
  type state = Idle | Running | Finished of string
  type event = Start | Answered of (string, string) Remote.answer

  let endpoint =
    Remote.declare ~path:"/api/job" ~input:Codec.int ~output:Codec.string
      ~rejected:Codec.string

  let name = function
    | Idle ->
        "idle"
    | Running ->
        "running"
    | Finished _ ->
        "finished"

  let machine =
    Machine.make ~id:"job" ~init:Idle
      ~shape:(Machine.shape ~name ~names:[ "idle"; "running"; "finished" ] ())
      ~events:
        (Machine.shape
           ~name:(function Start -> "start" | Answered _ -> "answered")
           ()
        )
      ~owns:(function
        | Running ->
            [ Remote.call endpoint 1 (fun answer -> Answered answer) ]
        | Idle | Finished _ ->
            []
        )
      (fun state event ->
        match (state, event) with
        | Idle, Start ->
            Go Running
        | Running, Answered (Ok value) | Running, Answered (Rejected value) ->
            Go (Finished value)
        | Running, Answered (Failed _) ->
            Go (Finished "failed")
        | _ ->
            Ignore
      )

  let view state =
    element "div"
      [ id "job" ]
      [
        element "p"
          [ id "job-state" ]
          [
            text
              ( match state with
              | Finished value ->
                  "finished " ^ value
              | Idle | Running ->
                  name state
              );
          ];
        ( match state with
        | Idle ->
            element "button"
              [ id "job-start"; Attr.on_press Start ]
              [ text "start job" ]
        | Running | Finished _ ->
            Node.list []
        );
      ]

  let component = Component.make machine view
end

module Row = struct
  type props = { key : int; label : int }
  type state = { clicks : int; seen : int }
  type event = Bump

  let machine =
    Machine.make_with_props ~id:"row" ~init:{ clicks = 0; seen = -1 }
      ~shape:
        (Machine.shape
           ~name:(fun state ->
             if state.clicks >= 2 then
               "done"
             else
               "counting"
           )
           ~names:[ "counting"; "done" ] ()
        )
      ~events:(Machine.shape ~name:(fun Bump -> "bump") ())
      ~final:(fun state -> state.clicks >= 2)
      ~on_props:(fun _ props state -> Go { state with seen = props.label })
      (fun _ state Bump -> Go { state with clicks = state.clicks + 1 })

  let view props state =
    let key = string_of_int props.key in
    element "li" []
      [
        element "span"
          [ id ("row-text-" ^ key) ]
          [
            text
              (Printf.sprintf "row %d label %d seen %d clicks %d" props.key
                 props.label state.seen state.clicks
              );
          ];
        ( if state.clicks < 2 then
            element "button"
              [ id ("bump-" ^ key); Attr.on_press Bump ]
              [ text ("bump " ^ key) ]
          else
            Node.list []
        );
      ]

  let component = Component.make_with_props machine view
end

module Board = struct
  type state = {
    items : int list;
    label : int;
    last : int option;
    finished : int list;
    job : bool;
  }

  type event =
    | Add
    | Remove_first
    | Reverse
    | Relabel
    | Toggle_job
    | Bumped of int
    | Done of int

  let free items = List.find_opt (fun key -> not (List.mem key items)) [ 1; 2 ]

  let machine =
    Machine.make ~id:"board"
      ~init:{ items = [ 1 ]; label = 0; last = None; finished = []; job = true }
      ~shape:(Machine.shape ~name:(fun _ -> "board") ~names:[ "board" ] ())
      ~events:
        (Machine.shape
           ~name:(function
             | Add ->
                 "add"
             | Remove_first ->
                 "remove first"
             | Reverse ->
                 "reverse"
             | Relabel ->
                 "relabel"
             | Toggle_job ->
                 "toggle job"
             | Bumped _ ->
                 "bumped"
             | Done _ ->
                 "done"
             )
           ()
        )
      (fun state event ->
        match event with
        | Add -> (
            match free state.items with
            | Some key ->
                Go { state with items = state.items @ [ key ] }
            | None ->
                Ignore
          )
        | Remove_first -> (
            match state.items with
            | _ :: rest ->
                Go { state with items = rest }
            | [] ->
                Ignore
          )
        | Reverse ->
            Go { state with items = List.rev state.items }
        | Relabel ->
            Go { state with label = 1 - state.label }
        | Toggle_job ->
            Go { state with job = not state.job }
        | Bumped key ->
            Go { state with last = Some key }
        | Done key ->
            Go
              {
                state with
                finished = List.sort_uniq compare (key :: state.finished);
              }
      )

  let button name event =
    element "button" [ id name; Attr.on_press event ] [ text name ]

  let view state =
    element "main" []
      [
        element "p"
          [ id "board-state" ]
          [
            text
              (Printf.sprintf "label %d last %s finished %s" state.label
                 ( match state.last with
                 | Some key ->
                     string_of_int key
                 | None ->
                     "none"
                 )
                 (String.concat "," (List.map string_of_int state.finished))
              );
          ];
        ( if free state.items <> None then
            button "add" Add
          else
            Node.list []
        );
        ( if state.items <> [] then
            button "remove-first" Remove_first
          else
            Node.list []
        );
        ( if List.length state.items = 2 then
            button "reverse" Reverse
          else
            Node.list []
        );
        button "relabel" Relabel;
        button "toggle-job" Toggle_job;
        element "ul"
          [ id "rows" ]
          (List.map
             (fun key ->
               Component.node_with_props ~key:(string_of_int key)
                 ~props:{ Row.key; label = state.label }
                 ~output:(fun Row.Bump _ -> [ Bumped key ])
                 ~on_final:(fun _ -> [ Done key ])
                 Row.component
             )
             state.items
          );
        ( if state.job then
            Component.node Job.component
          else
            Node.list []
        );
      ]

  let component = Component.make machine view
end

let listed ?(samples = []) ?(max_instances = 3) component =
  Check_model.Child
    {
      component;
      samples;
      inputs = (fun _ -> []);
      within = (fun _ -> true);
      max_instances;
      names = [];
      check = (fun ~snapshot:_ ~view:_ ~event:_ ~name:_ -> []);
    }

let job_samples = [ Check_model.answers Job.endpoint [ "ok" ] ]
let keys = Check_rules.default_keys

let model () =
  Check_tree.joint
    ~own_actions:(ref (fun _ -> []))
    ~keys ~arrivals:2
    ~own:(fun event : (unit, Board.event) Check.input -> Event event)
    ~own_of:(function
      | (Event event : (unit, Board.event) Check.input) ->
          Some event
      | Props _ | In_child _ ->
          None
      )
    ~into:(fun child_event : (unit, Board.event) Check.input ->
      In_child child_event
    )
    ~out_of:(function
      | (In_child child_event : (unit, Board.event) Check.input) ->
          Some child_event
      | Event _ | Props _ ->
          None
      )
    ~children:
      [ listed Row.component; listed ~samples:job_samples Job.component ]
    (Check_model.component_model ~client_only:false ~keys
       ~inputs:(fun _ -> [])
       ~props:[] ~samples:[] ~arrivals:2 Board.component
    )

let id_at view path =
  match
    List.find_opt
      (fun element -> Accessibility.path element = path)
      (Accessibility.elements view)
  with
  | Some element -> (
      match Accessibility.attribute element "id" with
      | Some id ->
          id
      | None ->
          Alcotest.failf "the element at %s has no id" path
    )
  | None ->
      Alcotest.failf "no element at %s" path

let newest_job_request memory =
  match
    List.rev
      (List.filter
         (fun request -> Memory.path request = "/api/job")
         (Memory.pending memory)
      )
  with
  | request :: _ ->
      request
  | [] ->
      Alcotest.fail "no pending job request"

let perform (model : (_, _, _, _) Check_model.model) memory node
    (move : _ Check_model.move) =
  let view = model.view node in
  match (move.via, model.cause node view move) with
  | Check_model.By_view, Check_model.View { handler = "press"; element; _ } ->
      Memory.press (Memory.by_id memory (id_at view element))
  | Check_model.By_answer _, _ -> (
      match (move.event : (unit, Board.event) Check.input) with
      | In_child (Child_event { witness; event; _ }) -> (
          match
            Type.Id.provably_equal witness (Machine.type_id Job.machine)
          with
          | Some Type.Equal -> (
              let request = newest_job_request memory in
              match event with
              | Job.Answered (Ok value) ->
                  Memory.reply request
                    (Codec.to_string (Remote.output Job.endpoint) value)
              | Job.Answered (Failed (Remote.Http status)) ->
                  Memory.reply ~status request "boom"
              | Job.Answered (Failed (Remote.Network reason)) ->
                  Memory.network_error request reason
              | Job.Answered (Rejected _ | Failed (Remote.Decode _)) | Job.Start
                ->
                  Alcotest.fail "the fixture gives no such answer"
            )
          | None ->
              Alcotest.fail "an answer for a machine other than the job"
        )
      | _ ->
          Alcotest.fail "an answer that is not of a child"
    )
  | _, cause ->
      Alcotest.failf "the fixture has no step %s" (Check.describe_cause cause)

let memory_equals_checker () =
  let model = model () in
  let start =
    match model.start () with
    | [ (node, _) ] ->
        node
    | _ ->
        Alcotest.fail "one start expected"
  in
  let seen = Hashtbl.create 1024 in
  let queue = Queue.create () in
  Hashtbl.replace seen start ();
  Queue.add (start, []) queue;
  let compared = ref 0 in
  let props_changes = ref 0
  and unmounted_calls = ref 0
  and reorders = ref 0
  and finals = ref 0 in
  let replay path =
    let memory = Memory.mount Board.component in
    ignore
      (List.fold_left
         (fun at move ->
           perform model memory at move;
           let next, _, _ = model.step at move in
           next
         )
         start path
      );
    memory
  in
  let sent (joint : _ Check_tree.joint) =
    List.length
      (List.filter
         (fun (entry : Check_tree.running) -> entry.final_sent)
         joint.running
      )
  in
  Alcotest.(check string)
    "the start"
    (View_text.to_string (model.view start))
    (Memory.view_text (replay []));
  while not (Queue.is_empty queue) do
    let node, path = Queue.pop queue in
    List.iter
      (fun (move : _ Check_model.move) ->
        let next, _, how = model.step node move in
        if how <> Machine.Unhandled || Check_model.ignorable move.via then (
          let steps = List.rev (move :: path) in
          Alcotest.(check string)
            (Printf.sprintf "view after %d steps" (List.length steps))
            (View_text.to_string (model.view next))
            (Memory.view_text (replay steps));
          incr compared;
          ( match move.event with
          | Check.Event Board.Relabel when node.running <> [] ->
              incr props_changes
          | Check.Event Board.Reverse ->
              incr reorders
          | Check.Event Board.Toggle_job
            when List.exists
                   (fun (entry : Check_tree.running) ->
                     model.tree.state_of node entry.instance = Some "running"
                     && model.tree.state_of next entry.instance = None
                   )
                   node.running ->
              incr unmounted_calls
          | _ ->
              ()
          );
          if sent next > sent node then incr finals;
          if not (Hashtbl.mem seen next) then (
            Hashtbl.replace seen next ();
            Queue.add (next, move :: path) queue
          )
        )
      )
      (model.enabled node (model.view node))
  done;
  Alcotest.(check bool) "many joint snapshots" true (!compared > 100);
  Alcotest.(check bool) "props changes" true (!props_changes > 0);
  Alcotest.(check bool) "reorders" true (!reorders > 0);
  Alcotest.(check bool)
    "unmounts with a running call" true (!unmounted_calls > 0);
  Alcotest.(check bool) "finals" true (!finals > 0)

let board ?(row = Check.child ~max_instances:3 Row.component) () =
  Check.component
    ~children:
      [
        row;
        Check.child
          ~samples:[ Check.answers Job.endpoint [ "ok" ] ]
          Job.component;
      ]
    Board.component

let joint_check_passes () =
  let report = Check.run (board ()) in
  if not (Check.passed report) then Alcotest.failf "%a" Check.pp_report report;
  Alcotest.(check (list string))
    "machines" [ "board"; "row"; "job" ]
    (List.map fst report.machines);
  Alcotest.(check (list string))
    "specs" [ "board"; "row"; "job" ]
    (List.map (fun (spec : Spec.t) -> spec.id) report.specs);
  Alcotest.(check (list string)) "nothing left out" [] report.not_explored

let unlisted_child_is_not_explored () =
  let report =
    Check.run
      (Check.component ~children:[ Check.child Row.component ] Board.component)
  in
  Alcotest.(check bool)
    "the job is not explored" true
    (List.mem "component job" report.not_explored)

let instances_over_the_bound_do_not_run () =
  let report =
    Check.run (board ~row:(Check.child ~max_instances:1 Row.component) ())
  in
  Alcotest.(check bool)
    "the second row is listed" true
    (List.mem "component row (instances 2 to 2 not run)" report.not_explored)

let contains text needle =
  let length = String.length needle in
  let rec scan index =
    index + length <= String.length text
    && (String.sub text index length = needle || scan (index + 1))
  in
  scan 0

let violation_names_the_instance () =
  let row =
    Check.child ~max_instances:3
      ~properties:
        [
          Check.always ~name:"rows never finish" (Check.state_named "counting");
        ]
      Row.component
  in
  let report = Check.run (board ~row ()) in
  match
    List.filter
      (fun (violation : (_, _) Check.violation) ->
        violation.rule = "rows never finish"
      )
      report.violations
  with
  | violation :: _ ->
      Alcotest.(check bool)
        "the message names the instance" true
        (contains violation.message "In the child row at instance 0/");
      let steps = Check.steps violation.counterexample in
      Alcotest.(check bool)
        "a row took a step" true
        (List.exists
           (fun (step : _ Check.step) ->
             step.machine = "row" && step.instance <> "0" && step.event = "bump"
           )
           steps
        );
      Alcotest.(check (list string))
        "the last step goes to done" [ "done" ]
        (match List.rev steps with step :: _ -> [ step.target ] | [] -> [])
  | [] ->
      Alcotest.fail "no violation of the row property"

let text_of view = View_text.to_string view

let temporal_properties_hold_on_the_parent () =
  let report =
    Check.run
      (Check.component
         ~children:
           [
             Check.child ~max_instances:3 Row.component;
             Check.child
               ~samples:[ Check.answers Job.endpoint [ "ok" ] ]
               Job.component;
           ]
         ~properties:
           [
             Check.always ~name:"the board runs no action of its own"
               (Check.not_ (Check.action (fun _ -> true)));
             Check.leads_to ~name:"an own action leads to a job"
               ~from:(Check.action (fun _ -> true))
               ~to_:(Check.view (fun view -> contains (text_of view) "job"))
               ();
             Check.leads_to ~name:"a running job leads to its end"
               ~from:(Check.view (fun view -> contains (text_of view) "running"))
               ~to_:
                 (Check.view (fun view ->
                      not (contains (text_of view) "running")
                  )
                 )
               ();
           ]
         Board.component
      )
  in
  if not (Check.passed report) then Alcotest.failf "%a" Check.pp_report report

let temporal_violation_shows_child_steps () =
  let report =
    Check.run
      (Check.component
         ~children:[ Check.child ~max_instances:3 Row.component ]
         ~properties:
           [
             Check.leads_to ~name:"a bumped row finishes"
               ~from:
                 (Check.view (fun view -> contains (text_of view) "clicks 1"))
               ~to_:
                 (Check.state (fun (state : Board.state) -> state.finished <> [])
                 )
               ();
           ]
         Board.component
      )
  in
  match
    List.filter
      (fun (violation : (_, _) Check.violation) ->
        violation.rule = "a bumped row finishes"
      )
      report.violations
  with
  | [ violation ] ->
      Alcotest.(check bool)
        "a row step is in the counterexample" true
        (List.exists
           (fun (step : _ Check.step) ->
             step.machine = "row" && step.instance <> "0"
           )
           (Check.steps violation.counterexample)
        )
  | violations ->
      Alcotest.failf "expected one violation, got %d:@.%a"
        (List.length violations) Check.pp_report report

let temporal_child_property_is_rejected () =
  match
    Check.child
      ~properties:
        [
          Check.leads_to ~name:"temporal"
            ~from:(Check.state_named "counting")
            ~to_:(Check.state_named "done") ();
        ]
      Row.component
  with
  | _ ->
      Alcotest.fail "a temporal child property was accepted"
  | exception Check.Invalid_check message ->
      Alcotest.(check bool)
        "the message names the property" true
        (contains message "temporal")

let () =
  Alcotest.run "joint"
    [
      ( "joint",
        [
          Alcotest.test_case "memory renders what the checker sees" `Quick
            memory_equals_checker;
          Alcotest.test_case "a joint check passes" `Quick joint_check_passes;
          Alcotest.test_case "an unlisted child is not explored" `Quick
            unlisted_child_is_not_explored;
          Alcotest.test_case "instances over the bound do not run" `Quick
            instances_over_the_bound_do_not_run;
          Alcotest.test_case "a violation in a child names the instance" `Quick
            violation_names_the_instance;
          Alcotest.test_case "temporal properties hold on the parent" `Quick
            temporal_properties_hold_on_the_parent;
          Alcotest.test_case "a temporal violation shows the child steps" `Quick
            temporal_violation_shows_child_steps;
          Alcotest.test_case "a temporal child property is rejected" `Quick
            temporal_child_property_is_rejected;
        ]
      );
    ]
