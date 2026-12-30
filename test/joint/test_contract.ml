open Silica

let row_props =
  [
    { Row.key = 1; label = 0 };
    { key = 1; label = 1 };
    { key = 2; label = 0 };
    { key = 2; label = 1 };
  ]

let job_samples = [ Check.answers Job.endpoint [ "ok" ] ]
let rows () = Check.run (Check.component ~props:row_props Row.component)
let job () = Check.run (Check.component ~samples:job_samples Job.component)

let properties =
  [
    Check.always ~name:"no row bumps"
      (Check.state (fun (state : Board.state) -> state.last = None));
    Check.always ~name:"no row finishes"
      (Check.state (fun (state : Board.state) -> state.finished = []));
    Check.leads_to ~name:"a bumped row finishes"
      ~from:(Check.state (fun (state : Board.state) -> state.last <> None))
      ~to_:(Check.state (fun (state : Board.state) -> state.finished <> []))
      ();
  ]

let joint () =
  Check.component ~properties
    ~children:
      [
        Check.child ~max_instances:3 Row.component;
        Check.child ~samples:job_samples Job.component;
      ]
    Board.component

let assumed () =
  Check.component ~properties
    ~children:
      [
        Check.contract ~max_instances:3 (rows ()) Row.component;
        Check.contract (job ()) Job.component;
      ]
    Board.component

let found (report : (_, _) Check.report) =
  List.sort compare
    (List.map
       (fun (violation : _ Check.violation) ->
         (violation.rule, violation.state_name, violation.message)
       )
       report.violations
    )

let last_cause (violation : _ Check.violation) =
  match List.rev (Check.steps violation.counterexample) with
  | step :: _ ->
      Check.describe_cause step.cause
  | [] ->
      "no step"

let invalid message f =
  Alcotest.check_raises message (Check.Invalid_check message) (fun () ->
      ignore (f ())
  )

let test_contract_of_a_child () =
  let report = rows () in
  Alcotest.(check bool) "the child check is complete" true report.complete;
  Alcotest.(check string)
    "the contract"
    "contract of row, from the check row:\n\
     start with props 1: counting\n\
     start with props 2: counting\n\
     start with props 3: counting\n\
     start with props 4: counting\n\
     counting with props 1: bump -> counting; bump -> done (final); props 2 -> \
     counting; props 3 -> counting; props 4 -> counting\n\
     counting with props 2: bump -> counting; bump -> done (final); props 1 -> \
     counting; props 3 -> counting; props 4 -> counting\n\
     counting with props 3: bump -> counting; bump -> done (final); props 1 -> \
     counting; props 2 -> counting; props 4 -> counting\n\
     counting with props 4: bump -> counting; bump -> done (final); props 1 -> \
     counting; props 2 -> counting; props 3 -> counting\n\
     done (final) with props 1: props 2 -> done (final); props 3 -> done \
     (final); props 4 -> done (final)\n\
     done (final) with props 2: props 1 -> done (final); props 3 -> done \
     (final); props 4 -> done (final)\n\
     done (final) with props 3: props 1 -> done (final); props 2 -> done \
     (final); props 4 -> done (final)\n\
     done (final) with props 4: props 1 -> done (final); props 2 -> done \
     (final); props 3 -> done (final)"
    (Format.asprintf "%a" Check.pp_contract report.contract)

let test_same_violations () =
  let joint = Check.run (joint ()) and assumed = Check.run (assumed ()) in
  Alcotest.(check (list (triple string string string)))
    "the same rules, states and messages" (found joint) (found assumed);
  Alcotest.(check (list string))
    "the contract check names its steps"
    [ "the contract of row"; "the contract of row"; "the contract of row" ]
    (List.map last_cause assumed.violations);
  Alcotest.(check string) "the id" "board+row~contract+job~contract" assumed.id

let test_uncovered_props () =
  let narrow =
    Check.run
      (Check.component ~props:[ { Row.key = 1; label = 0 } ] Row.component)
  in
  let report =
    Check.run
      (Check.component
         ~children:[ Check.contract narrow Row.component ]
         Board.component
      )
  in
  Alcotest.(check (list string))
    "each uncovered props is a violation"
    [
      "In the child row at instance board/6.#1:row: In its state counting, the \
       contract of row does not cover the props: the parent gives it other \
       props, which the check row did not give it there.";
      "In the child row at instance board/6.#1:row: In its state counting, the \
       contract of row does not cover the props: the parent starts it with \
       other props, which the check row did not.";
      "In the child row at instance board/6.#1:row: In its state done, the \
       contract of row does not cover the props: the parent gives it other \
       props, which the check row did not give it there.";
      "In the child row at instance board/6.#2:row: In its state counting, the \
       contract of row does not cover the props: the parent starts it with \
       other props, which the check row did not.";
    ]
    (List.sort compare
       (List.filter_map
          (fun (violation : _ Check.violation) ->
            if violation.rule = "contract-props" then
              Some violation.message
            else
              None
          )
          report.violations
       )
    )

let test_stale_contract () =
  let report = rows () in
  invalid
    "the contract from the check row is of another machine with the id row: \
     the contract is stale; make it again from a check of this component"
    (fun () ->
      Check.contract report (Component.make_with_props (Row.make "row") Row.view)
  );
  invalid "the contract from the check row is of the machine row, not row-copy"
    (fun () ->
      Check.contract report
        (Component.make_with_props (Row.make "row-copy") Row.view)
  );
  invalid
    "the check board+row+job gives no contract of board: its check runs \
     children, and a contract does not keep their navigation, blocks and steps"
    (fun () -> Check.contract (Check.run (joint ())) Board.component
  );
  invalid
    "the contract of row comes from the check row, which delivered 2 arrivals, \
     fewer than the 3 of this check; give ~arrivals:3 to that check" (fun () ->
      Check.run
        (Check.component ~arrivals:3
           ~children:[ Check.contract report Row.component ]
           Board.component
        )
  )

let test_fewer_states () =
  let joint = Check.run (joint ()) and assumed = Check.run (assumed ()) in
  Alcotest.(check (pair int int))
    "states with the children, then with their contracts" (2050, 584)
    (joint.states, assumed.states)

let () =
  Alcotest.run "contract"
    [
      ( "contract",
        [
          Alcotest.test_case "a contract comes from the check of a child alone"
            `Quick test_contract_of_a_child;
          Alcotest.test_case
            "a contract finds the violations of the joint check" `Quick
            test_same_violations;
          Alcotest.test_case "props outside the contract are violations" `Quick
            test_uncovered_props;
          Alcotest.test_case "a stale contract is refused" `Quick
            test_stale_contract;
          Alcotest.test_case "a contract explores fewer states" `Quick
            test_fewer_states;
        ]
      );
    ]
