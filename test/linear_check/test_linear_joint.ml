open Linear_checks

let run name check =
  let start = Unix.gettimeofday () in
  let report = Check.run check in
  Printf.printf "%s: %d states, %d transitions, %.1f s, machines: [%s]\n" name
    report.Check.states report.transitions
    (Unix.gettimeofday () -. start)
    (String.concat "; "
       (List.map
          (fun (machine, count) -> Printf.sprintf "%s %d" machine count)
          report.machines
       )
    );
  if not (Check.passed report) then
    Alcotest.fail (Format.asprintf "%a" Check.pp_report report);
  report

let runs report machines =
  Alcotest.(check (list string))
    "the machines that ran" machines
    (List.map fst report.Check.machines)

let test_router_with_list () =
  runs
    (run "router with the list" (router_with_list ()))
    [ "router"; "issue-list" ]

let test_router_with_detail () =
  runs
    (run "router with the detail" (router_with_detail ()))
    [ "router"; "issue-detail" ]

let test_router_with_create () =
  let report =
    run "router with create and its dialog" (router_with_create ())
  in
  runs report [ "router"; "create-issue"; "create-issue-dialog" ];
  Alcotest.(check bool)
    "the create page and its dialog are not left out" false
    (List.exists
       (fun entry ->
         entry = "component create-issue"
         || entry = "component create-issue-dialog"
       )
       report.not_explored
    )

let test_create_with_dialog () =
  runs
    (run "create with its dialog"
       (create_with_dialog
          ~props:
            [ Linear_routes.list; { Linear_routes.list with create = true } ]
          ()
       )
    )
    [ "create-issue"; "create-issue-dialog" ]

let test_comments_with_rows () =
  runs
    (run "comments with their rows" (comments_with_rows ()))
    [ "comments"; "comment"; "comment-composer" ]

let () =
  Alcotest.run "linear joint"
    [
      ( "joint",
        [
          Alcotest.test_case "router with the list" `Quick test_router_with_list;
          Alcotest.test_case "router with the detail" `Quick
            test_router_with_detail;
          Alcotest.test_case "router with create and its dialog" `Quick
            test_router_with_create;
          Alcotest.test_case "create with its dialog" `Quick
            test_create_with_dialog;
          Alcotest.test_case "comments with their rows" `Quick
            test_comments_with_rows;
        ]
      );
    ]
