let test_page (name, page) () =
  let start = Unix.gettimeofday () in
  let report = Check.run (Example_checks.joint_router page) in
  Printf.printf "router with %s: %d states, %d transitions, %.1f s\n" name
    report.Check.states report.transitions
    (Unix.gettimeofday () -. start);
  if not (Check.passed report) then
    Alcotest.fail (Format.asprintf "%a" Check.pp_report report);
  Alcotest.(check int)
    "the router and the page ran" 2
    (List.length report.machines)

let () =
  Alcotest.run "example joint"
    [
      ( "router with each page",
        List.map
          (fun ((name, _) as page) ->
            Alcotest.test_case name `Quick (test_page page)
          )
          Example_checks.joint_pages
      );
    ]
