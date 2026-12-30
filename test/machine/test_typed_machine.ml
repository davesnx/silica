open Silica

module Door = struct
  type _ state =
    | Closed : [ `closed ] state
    | Opening : int -> [ `opening ] state
    | Open : string -> [ `open_ ] state

  type (_, _) event =
    | Push : ([ `closed ], [ `opening ]) event
    | Arrived : ([ `opening ], Machine.chosen) event
    | Note : string -> ([ `open_ ], [ `open_ ]) event
    | Shut : ([< `opening | `open_ ], [ `closed ]) event
    | Reset : ('from, [ `closed ]) event

  type any = Any : _ state -> any
  type sent = Sent : 'from state * ('from, _) event -> sent

  let closed : [ `closed ] Kind.t = Kind.make "closed"
  let opening : [ `opening ] Kind.t = Kind.make "opening"
  let open_ : [ `open_ ] Kind.t = Kind.make "open"

  let kind : type kind. kind state -> kind Kind.t = function
    | Closed ->
        closed
    | Opening _ ->
        opening
    | Open _ ->
        open_

  let update : type from to_.
      from state ->
      (from, to_) event ->
      (any, sent, from state, to_ state) Machine.next =
   fun state event ->
    match (state, event) with
    | Closed, Push ->
        Go (Opening 1)
    | Opening count, Arrived ->
        if count > 0 then
          Choose (Go (Any (Open "fresh")))
        else
          Choose (Go (Any Closed))
    | Open _, Note text ->
        Go (Open text)
    | (Opening _ | Open _), Shut ->
        Go Closed
    | _, Reset ->
        Go Closed

  let during (Any state) =
    match state with
    | Opening _ ->
        [ Host.after 100 (Sent (state, Arrived)) ]
    | Open _ ->
        [ Host.after 500 (Sent (state, Shut)) ]
    | Closed ->
        []
end

let door =
  Machine.make
    (module Door)
    ~id:"door" ~init:Closed
    ~states:[ "closed"; "opening"; "open" ]
    ~during:Door.during Door.update

module Feed = struct
  type _ state = Live : [ `list ] state | Offline : [ `list ] state

  type (_, _) event =
    | Drop : ([ `list ], [ `list ]) event
    | Back : ([ `list ], [ `list ]) event

  type any = Any : _ state -> any
  type sent = Sent : 'from state * ('from, _) event -> sent

  let list : [ `list ] Kind.t = Kind.make "list"
  let live = Kind.sub list "live"
  let offline = Kind.sub list "offline"

  let kind : type kind. kind state -> kind Kind.t = function
    | Live ->
        live
    | Offline ->
        offline
end

let feed =
  let update : type from to_.
      from Feed.state ->
      (from, to_) Feed.event ->
      (Feed.any, Feed.sent, from Feed.state, to_ Feed.state) Machine.next =
   fun _ event -> match event with Drop -> Go Offline | Back -> Go Live
  in
  Machine.make
    (module Feed)
    ~id:"feed" ~init:Live
    ~during:(fun (Any state) ->
      match state with
      | Live ->
          [ Host.after 1000 (Feed.Sent (state, Drop)) ]
      | Offline ->
          [ Host.after 1000 (Feed.Sent (state, Drop)) ]
    )
    update

module Badge = struct
  type _ state = Hidden : [ `hidden ] state | Shown : int -> [ `shown ] state
  type (_, _) event = Dismiss : ([ `shown ], [ `hidden ]) event
  type any = Any : _ state -> any
  type sent = Sent : 'from state * ('from, _) event -> sent

  let hidden : [ `hidden ] Kind.t = Kind.make "hidden"
  let shown : [ `shown ] Kind.t = Kind.make "shown"

  let kind : type kind. kind state -> kind Kind.t = function
    | Hidden ->
        hidden
    | Shown _ ->
        shown
end

let badge =
  let open Badge in
  let update : type from to_.
      int ->
      from state ->
      (from, to_) event ->
      (any, sent, from state, to_ state) Machine.next =
   fun limit state event ->
    match (state, event) with
    | Shown count, Dismiss ->
        if count > limit then
          Ignore
        else
          Go Hidden
  in
  let on_props _ count (Any state) : (any, sent, any, any) Machine.next =
    match state with
    | Hidden when count > 0 ->
        Go (Any (Shown count))
    | Shown _ when count = 0 ->
        Go (Any Hidden)
    | Shown _ ->
        Reenter (Any (Shown count))
    | Hidden ->
        Ignore
  in
  Machine.make_with_props
    (module Badge)
    ~id:"badge" ~init:Hidden ~on_props update

module Fetch = struct
  let double =
    Remote.declare ~path:"/api/double" ~input:Codec.int ~output:Codec.int
      ~rejected:Codec.string

  let machine = Remote_machine.make ~id:"fetch" double
end

let name machine state = Machine.name machine state
let names = Alcotest.(list string)

let how =
  Alcotest.testable
    (fun formatter how ->
      Format.pp_print_string formatter
        ( match how with
        | Machine.Unhandled ->
            "unhandled"
        | Kept ->
            "kept"
        | Entered ->
            "entered"
        )
    )
    ( = )

let action_names actions =
  List.map
    (function
      | Action.Start_timer { id; _ } ->
          "start " ^ id
      | Stop id ->
          "stop " ^ id
      | Run _ ->
          "run"
      | Start_held { id; _ } ->
          "held " ^ id
      | Start_call { id; _ } ->
          "call " ^ id
      | Start_live { id; _ } ->
          "live " ^ id
      )
    actions

let open_door () =
  let closed, _ = Machine.start door in
  let opening, _, _ =
    Machine.step door closed (Door.Sent (Door.Closed, Push))
  in
  opening

let test_states () =
  Alcotest.(check (option names))
    "states"
    (Some [ "closed"; "opening"; "open" ])
    (Machine.states door)

let test_go () =
  let closed, _ = Machine.start door in
  let opening, actions, change =
    Machine.step door closed (Door.Sent (Door.Closed, Push))
  in
  Alcotest.(check string) "state" "opening" (name door opening);
  Alcotest.check how "how" Entered change;
  Alcotest.(check names)
    "timer of opening"
    [ "start door/opening/after 100ms" ]
    (action_names actions)

let test_late_event () =
  let opening = open_door () in
  let after, actions, change =
    Machine.step door opening (Door.Sent (Door.Closed, Push))
  in
  Alcotest.check how "dropped" Unhandled change;
  Alcotest.(check string) "same state" "opening" (name door after);
  Alcotest.(check names) "no actions" [] (action_names actions);
  Alcotest.(check bool)
    "can is false for a late event" false
    (Machine.can door opening (Door.Sent (Door.Closed, Push)))

let test_choose () =
  let opening = open_door () in
  let arrived =
    match opening with
    | Door.Any (Door.Opening _ as state) ->
        Door.Sent (state, Arrived)
    | Door.Any (Door.Closed | Door.Open _) ->
        Alcotest.fail "not opening"
  in
  let after, _, change = Machine.step door opening arrived in
  Alcotest.check how "entered" Entered change;
  Alcotest.(check bool)
    "the data chose open" true
    (after = Door.Any (Door.Open "fresh"))

let test_start_kinds () =
  let opening = open_door () in
  let closed, _, change =
    Machine.step door opening (Door.Sent (Door.Opening 1, Shut))
  in
  Alcotest.check how "shut from opening" Entered change;
  Alcotest.(check string) "closed" "closed" (name door closed);
  let late, _, change =
    Machine.step door opening (Door.Sent (Door.Open "x", Shut))
  in
  Alcotest.check how "an event made in another listed kind is late" Unhandled
    change;
  Alcotest.(check string) "still opening" "opening" (name door late);
  let late, _, change =
    Machine.step door opening (Door.Sent (Door.Closed, Reset))
  in
  Alcotest.check how "a free event made in another kind is late" Unhandled
    change;
  Alcotest.(check string) "still opening" "opening" (name door late)

let test_same_kind_keeps_resources () =
  let opened = Door.Any (Door.Open "a") in
  let next, actions, change =
    Machine.step door opened (Door.Sent (Door.Open "a", Note "b"))
  in
  Alcotest.check how "kept" Kept change;
  Alcotest.(check bool) "data changed" true (next = Door.Any (Door.Open "b"));
  Alcotest.(check names)
    "the timer keeps running though its event holds older data" []
    (action_names actions);
  Alcotest.(check int)
    "one timer runs" 1
    (List.length (Machine.active door next))

let test_sub_states () =
  let live, _ = Machine.start feed in
  Alcotest.(check string) "live" "list.live" (Machine.name feed live);
  let offline, actions, change =
    Machine.step feed live (Feed.Sent (Feed.Live, Drop))
  in
  Alcotest.(check string) "offline" "list.offline" (Machine.name feed offline);
  Alcotest.check how "kept" Kept change;
  Alcotest.(check names) "the timer keeps running" [] (action_names actions);
  let live, _, change =
    Machine.step feed offline (Feed.Sent (Feed.Live, Back))
  in
  Alcotest.check how "an event of the other sub-state is not late" Kept change;
  Alcotest.(check string) "live again" "list.live" (Machine.name feed live)

let test_props () =
  let hidden, _ = Machine.start_with_props badge 0 in
  Alcotest.(check string) "hidden" "hidden" (Machine.name badge hidden);
  let shown, _, change = Machine.set_props badge ~previous:0 3 hidden in
  Alcotest.check how "on_props chose shown" Entered change;
  Alcotest.(check bool) "count" true (shown = Badge.Any (Badge.Shown 3));
  let dismiss = Badge.Sent (Badge.Shown 3, Dismiss) in
  let _, _, change = Machine.step_with_props badge 2 shown dismiss in
  Alcotest.check how "the guard on props refuses" Unhandled change;
  Alcotest.(check bool)
    "can sees the guard" false
    (Machine.can_with_props badge 2 shown dismiss);
  let after, _, change = Machine.step_with_props badge 5 shown dismiss in
  Alcotest.check how "dismissed" Entered change;
  Alcotest.(check string) "hidden" "hidden" (Machine.name badge after)

let test_remote () =
  let machine = Fetch.machine in
  let idle, _ = Machine.start machine in
  let loading, actions, change =
    Machine.step machine idle (Remote_machine.Sent (Idle, Load 4))
  in
  Alcotest.check how "entered" Entered change;
  Alcotest.(check string) "loading" "loading" (Machine.name machine loading);
  Alcotest.(check bool)
    "the call starts" true
    ( match action_names actions with
    | [ started ] ->
        String.starts_with ~prefix:"call fetch/loading/" started
    | _ ->
        false
    );
  let answer =
    match loading with
    | Remote_machine.Any (Loading _ as state) ->
        Remote_machine.Sent (state, Settled (Remote.Ok 8))
    | Remote_machine.Any (Idle | Ready _ | Rejected _ | Failed _) ->
        Alcotest.fail "not loading"
  in
  let ready, _, _ = Machine.step machine loading answer in
  Alcotest.(check (option int)) "data" (Some 8) (Remote_machine.data ready);
  let reset, _, _ =
    Machine.step machine ready
      (Remote_machine.Sent (Ready { input = 4; data = 8 }, Reset))
  in
  Alcotest.(check string) "idle" "idle" (Machine.name machine reset);
  let late, _, change = Machine.step machine reset answer in
  Alcotest.check how "an answer after reset is late" Unhandled change;
  Alcotest.(check string) "still idle" "idle" (Machine.name machine late);
  let codec = Remote_machine.event_codec Fetch.double in
  Alcotest.(check bool)
    "the event codec keeps the state" true
    (codec.decode (codec.encode answer) = Ok answer);
  Alcotest.(check bool)
    "the codec refuses Retry from loading" true
    (Result.is_error
       (codec.decode
          (Codec.constructor "Sent"
             [
               (Remote_machine.state_codec Fetch.double).encode loading;
               Codec.constructor "Retry" [];
             ]
          )
       )
    )

type message = Url of string

let test_receive () =
  let machine =
    Machine.receive
      ~message:(fun (Door.Sent _) -> Url "inner")
      ~event:(fun (Door.Any state) (Url _) -> Door.Sent (state, Reset))
      door
  in
  let opening, _, _ = Machine.step machine (Door.Any Closed) (Url "/") in
  Alcotest.(check string)
    "reset from closed" "closed"
    (Machine.name machine opening);
  let opened = Door.Any (Door.Open "a") in
  let closed, actions, change = Machine.step machine opened (Url "/") in
  Alcotest.check how "a message is never late" Entered change;
  Alcotest.(check string) "closed" "closed" (Machine.name machine closed);
  Alcotest.(check names)
    "the timer of open stops"
    [ "stop door/open/after 500ms" ]
    (action_names actions)

let () =
  Alcotest.run "typed machine"
    [
      ( "steps",
        [
          Alcotest.test_case "states" `Quick test_states;
          Alcotest.test_case "go" `Quick test_go;
          Alcotest.test_case "late event" `Quick test_late_event;
          Alcotest.test_case "choose" `Quick test_choose;
          Alcotest.test_case "start kinds" `Quick test_start_kinds;
          Alcotest.test_case "same kind keeps resources" `Quick
            test_same_kind_keeps_resources;
          Alcotest.test_case "sub-states" `Quick test_sub_states;
          Alcotest.test_case "props" `Quick test_props;
          Alcotest.test_case "remote machine" `Quick test_remote;
          Alcotest.test_case "receive" `Quick test_receive;
        ]
      );
    ]
