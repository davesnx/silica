open Silica

let navigation_of : type c e. c Action.host list -> e Action.host list =
 fun actions ->
  List.filter_map
    (function
      | Action.Run (Action.Navigate url) ->
          Some (Action.Run (Action.Navigate url))
      | Action.Run (Action.Replace url) ->
          Some (Action.Run (Action.Replace url))
      | Action.Run Action.Back ->
          Some (Action.Run Action.Back)
      | Action.Run Action.Forward ->
          Some (Action.Run Action.Forward)
      | Action.Run Action.Reload ->
          Some (Action.Run Action.Reload)
      | Action.Run (Action.Resume navigation) ->
          Some (Action.Run (Action.Resume navigation))
      | Action.Run Action.Revert_navigation ->
          Some (Action.Run Action.Revert_navigation)
      | _ ->
          None
      )
    actions

type ('s, 'e) step = {
  source : int;
  event : 'e;
  target : 's;
  next : int;
  how : Machine.how;
  navigation : 'e Action.host list;
}

type ('s, 'e) change = {
  target : 's;
  next : int;
  how : Machine.how;
  navigation : 'e Action.host list;
}

type ('p, 's, 'e) state = {
  props : 'p;
  name : string;
  final : bool;
  steps : int list;
  changes : ('p * ('s, 'e) change option) list;
  links : string list;
  exit : 'e Action.host list;
}

type ('p, 's, 'e) start = {
  props : 'p;
  snapshot : 's;
  state : int;
  navigation : 'e Action.host list;
}

type ('p, 's, 'e) t = {
  machine : ('p, 's, 'e) Machine.t;
  check : string;
  keys : Key.t list;
  arrivals : int;
  starts : ('p, 's, 'e) start list;
  states : ('p, 's, 'e) state array;
  steps : ('s, 'e) step array;
  not_explored : string list;
}

type contract = Contract : ('p, 's, 'e) t -> contract | Refused of string

type 'p point =
  | At of int
  | Stuck of { props : 'p; name : string; reason : string }

type 'a set = { members : ('a, unit) Hashtbl.t; order : 'a Dynarray.t }

let set () = { members = Hashtbl.create 64; order = Dynarray.create () }

let add set value =
  if not (Hashtbl.mem set.members value) then (
    Hashtbl.replace set.members value ();
    Dynarray.add_last set.order value
  )

type ('p, 's, 'e) recorder = {
  machine : ('p, 's, 'e) Machine.t;
  keys : Key.t list;
  arrivals : int;
  index : ('p * string * bool, int) Hashtbl.t;
  states : ('p * string * bool) Dynarray.t;
  links : (int, string list) Hashtbl.t;
  exits : (int, 'e Action.host list list) Hashtbl.t;
  mutable refused : string option;
  mutable starts : ('p * 's * 'e Action.host list) list;
  steps : (int * 'e * 's * Machine.how * 'e Action.host list) set;
  changes : (int * 'p * 's * Machine.how * 'e Action.host list) set;
}

let recorder ~keys ~arrivals machine =
  {
    machine;
    keys;
    arrivals;
    index = Hashtbl.create 64;
    states = Dynarray.create ();
    links = Hashtbl.create 64;
    exits = Hashtbl.create 64;
    refused = None;
    starts = [];
    steps = set ();
    changes = set ();
  }

let state recorder props snapshot =
  let key =
    ( props,
      Machine.name recorder.machine snapshot,
      Machine.is_final recorder.machine snapshot
    )
  in
  match Hashtbl.find_opt recorder.index key with
  | Some index ->
      index
  | None ->
      let index = Dynarray.length recorder.states in
      Dynarray.add_last recorder.states key;
      Hashtbl.replace recorder.index key index;
      index

let refuse recorder reason =
  if recorder.refused = None then recorder.refused <- Some reason

let started recorder props snapshot actions =
  ignore (state recorder props snapshot);
  if not (List.exists (fun (known, _, _) -> known = props) recorder.starts) then
    recorder.starts <-
      recorder.starts @ [ (props, snapshot, navigation_of actions) ]

let explored recorder props snapshot ~held view =
  let index = state recorder props snapshot in
  let name = Machine.name recorder.machine snapshot in
  let known =
    Option.value ~default:[] (Hashtbl.find_opt recorder.links index)
  in
  Hashtbl.replace recorder.links index
    (known
    @ List.filter
        (fun href -> not (List.mem href known))
        (Check_rules.reachable_links view)
    );
  ( match Machine.exit_with_props recorder.machine props snapshot with
  | actions ->
      let exit = navigation_of actions in
      let exits =
        Option.value ~default:[] (Hashtbl.find_opt recorder.exits index)
      in
      if not (List.mem exit exits) then
        Hashtbl.replace recorder.exits index (exits @ [ exit ])
  | exception error ->
      refuse recorder
        (Printf.sprintf "the exit of its state %s raised %s" name
           (Printexc.to_string error)
        )
  );
  if List.exists (function Action.Block _ -> true | _ -> false) held then
    refuse recorder
      (Printf.sprintf
         "its state %s holds a block (Host.block), which its check tries only \
          with sample navigations, not with the navigations of the parent"
         name
      )

let stepped recorder ~props ~from event target actions how =
  add recorder.steps
    (state recorder props from, event, target, how, navigation_of actions)

let changed recorder ~props ~from next target actions how =
  add recorder.changes
    (state recorder props from, next, target, how, navigation_of actions)

let finish recorder ~within ~check ~not_explored =
  let props_of index =
    let props, _, _ = Dynarray.get recorder.states index in
    props
  in
  let steps =
    Array.of_list
      (List.filter_map
         (fun (source, event, target, how, navigation) ->
           if within target then
             Some
               {
                 source;
                 event;
                 target;
                 next = state recorder (props_of source) target;
                 how;
                 navigation;
               }
           else
             None
         )
         (Dynarray.to_list recorder.steps.order)
      )
  in
  let changes =
    List.filter_map
      (fun (source, props, target, how, navigation) ->
        if within target then
          Some
            ( source,
              props,
              { target; next = state recorder props target; how; navigation }
            )
        else
          None
      )
      (Dynarray.to_list recorder.changes.order)
  in
  let starts =
    List.map
      (fun (props, snapshot, navigation) ->
        { props; snapshot; state = state recorder props snapshot; navigation }
      )
      recorder.starts
  in
  let ambiguous_exit =
    Hashtbl.fold
      (fun index exits found ->
        match (found, exits) with
        | Some _, _ | None, ([] | [ _ ]) ->
            found
        | None, _ :: _ :: _ ->
            let _, name, _ = Dynarray.get recorder.states index in
            Some name
      )
      recorder.exits None
  in
  match (recorder.refused, ambiguous_exit) with
  | Some reason, _ ->
      Refused reason
  | None, Some name ->
      Refused
        (Printf.sprintf
           "the exit of its state %s navigates in some snapshots and not in \
            others"
           name
        )
  | None, None ->
      let states =
        Array.mapi
          (fun index (props, name, final) ->
            let from_here =
              List.filter_map
                (fun (source, props, change) ->
                  if source = index then
                    Some (props, change)
                  else
                    None
                )
                changes
            in
            let on_final (change : (_, _) change) =
              let _, _, next_final = Dynarray.get recorder.states change.next in
              if next_final && not final then
                Some change.target
              else
                None
            in
            let outcomes props =
              List.fold_left
                (fun outcomes (other, (change : (_, _) change)) ->
                  let outcome =
                    (change.next, change.how, change.navigation, on_final change)
                  in
                  if other = props && not (List.mem_assoc outcome outcomes) then
                    outcomes @ [ (outcome, change) ]
                  else
                    outcomes
                )
                [] from_here
            in
            {
              props;
              name;
              final;
              steps =
                List.filter
                  (fun step -> steps.(step).source = index)
                  (List.init (Array.length steps) Fun.id);
              changes =
                List.fold_left
                  (fun found (props, _) ->
                    if List.mem_assoc props found then
                      found
                    else
                      found
                      @ [
                          ( props,
                            match outcomes props with
                            | [ (_, change) ] ->
                                Some change
                            | [] | _ :: _ :: _ ->
                                None
                          );
                        ]
                  )
                  [] from_here;
              links =
                Option.value ~default:[] (Hashtbl.find_opt recorder.links index);
              exit =
                ( match Hashtbl.find_opt recorder.exits index with
                | Some (exit :: _) ->
                    exit
                | Some [] | None ->
                    []
                );
            }
          )
          (Dynarray.to_array recorder.states)
      in
      Contract
        {
          machine = recorder.machine;
          check;
          keys = recorder.keys;
          arrivals = recorder.arrivals;
          starts;
          states;
          steps;
          not_explored;
        }

let start (contract : (_, _, _) t) props =
  List.find_opt (fun (start : _ start) -> start.props = props) contract.starts

let props_of (contract : (_, _, _) t) = function
  | At index ->
      contract.states.(index).props
  | Stuck { props; _ } ->
      props

let name_of (contract : (_, _, _) t) = function
  | At index ->
      contract.states.(index).name
  | Stuck { name; _ } ->
      name

let described (contract : (_, _, _) t) props =
  match Machine.props_codec contract.machine with
  | Ok (codec : _ Codec.t) ->
      "props " ^ Codec.to_string codec props
  | Error _ -> (
      match
        List.find_index
          (fun (start : _ start) -> start.props = props)
          contract.starts
      with
      | Some index ->
          Printf.sprintf "props %d" (index + 1)
      | None ->
          "other props"
    )

let stuck_at_start (contract : (_, _, _) t) props =
  Stuck
    {
      props;
      name = Machine.name contract.machine (Machine.init contract.machine);
      reason =
        Printf.sprintf
          "the parent starts it with %s, which the check %s did not"
          (described contract props) contract.check;
    }

let new_props (contract : (_, _, _) t) point props =
  match point with
  | Stuck stuck ->
      (Stuck { stuck with props }, None)
  | At index -> (
      let state = contract.states.(index) in
      match List.assoc_opt props state.changes with
      | Some (Some change) ->
          (At change.next, Some change)
      | Some None ->
          ( Stuck
              {
                props;
                name = state.name;
                reason =
                  Printf.sprintf
                    "the parent gives it %s, which leads to more than one \
                     outcome in the check %s"
                    (described contract props) contract.check;
              },
            None
          )
      | None ->
          ( Stuck
              {
                props;
                name = state.name;
                reason =
                  Printf.sprintf
                    "the parent gives it %s, which the check %s did not give \
                     it there"
                    (described contract props) contract.check;
              },
            None
          )
    )

let event_label machine event =
  Option.value ~default:"an event" (Machine.event_name machine event)

let navigation_text actions =
  match actions with
  | [] ->
      ""
  | actions ->
      ", then " ^ String.concat ", " (List.map Transition.describe actions)

let pp formatter = function
  | Refused reason ->
      Format.fprintf formatter "no contract: %s" reason
  | Contract contract ->
      let state_text index =
        let state = contract.states.(index) in
        if state.final then
          state.name ^ " (final)"
        else
          state.name
      in
      let with_props props =
        match Machine.default_props contract.machine with
        | Some _ ->
            ""
        | None ->
            " with " ^ described contract props
      in
      Format.fprintf formatter "@[<v>contract of %s, from the check %s:"
        (Machine.id contract.machine)
        contract.check;
      List.iter
        (fun (start : _ start) ->
          Format.fprintf formatter "@,start%s: %s%s" (with_props start.props)
            (state_text start.state)
            (navigation_text start.navigation)
        )
        contract.starts;
      Array.iteri
        (fun index (state : (_, _, _) state) ->
          let steps =
            List.map
              (fun step ->
                let step = contract.steps.(step) in
                Printf.sprintf "%s -> %s%s"
                  (event_label contract.machine step.event)
                  (state_text step.next)
                  (navigation_text step.navigation)
              )
              state.steps
          and changes =
            List.map
              (fun (props, change) ->
                Printf.sprintf "%s -> %s" (described contract props)
                  ( match change with
                  | Some (change : (_, _) change) ->
                      state_text change.next ^ navigation_text change.navigation
                  | None ->
                      "more than one outcome"
                  )
              )
              state.changes
          and links =
            match state.links with
            | [] ->
                []
            | links ->
                [ "links " ^ String.concat " " links ]
          and exit =
            match state.exit with
            | [] ->
                []
            | exit ->
                [ "exit" ^ navigation_text exit ]
          in
          Format.fprintf formatter "@,%s%s: %s" (state_text index)
            (with_props state.props)
            ( match steps @ changes @ links @ exit with
            | [] ->
                "nothing"
            | parts ->
                String.concat "; " parts
            )
        )
        contract.states;
      List.iter
        (fun entry -> Format.fprintf formatter "@,not explored: %s" entry)
        contract.not_explored;
      Format.fprintf formatter "@]"
