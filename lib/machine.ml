type chosen = [ `chosen ]

type ('any, 'sent, 'current, 'target) next =
  | Ignore : ('any, 'sent, 'current, 'target) next
  | Stay : 'sent Action.t list -> ('any, 'sent, 'current, 'current) next
  | Go : 'target -> ('any, 'sent, 'current, 'target) next
  | Go_with :
      'target * 'sent Action.t list
      -> ('any, 'sent, 'current, 'target) next
  | Reenter : 'target -> ('any, 'sent, 'current, 'target) next
  | Choose :
      ('any, 'sent, 'any, 'any) next
      -> ('any, 'sent, 'current, 'target) next

module Plain = struct
  type ('s, 'e) t =
    | Ignore
    | Stay of 'e Action.t list
    | Go of 's
    | Go_with of 's * 'e Action.t list
    | Reenter of 's
end

type resource =
  | Timer of { id : string; ms : int }
  | Call of { id : string; path : string }
  | Subscription of { id : string; topic : string }
  | Held of { id : string; name : string }

type how = Unhandled | Kept | Entered

type ('p, 's, 'e) t = {
  id : string;
  init : 's;
  name : 's -> string;
  states : string list option;
  event_name : ('e -> string) option;
  final : 's -> bool;
  during : 'p -> 's -> 'e Host.t list;
  entry : 'p -> 's -> 'e Action.t list;
  exit : 'p -> 's -> 'e Action.t list;
  first : 'e Action.t list;
  on_props : 'p option -> 'p -> 's -> ('s, 'e) Plain.t;
  update : 'p -> 's -> 'e -> ('s, 'e) Plain.t;
  same : 's -> 's -> bool;
  rewitness : 's -> 'e -> 'e;
  default_props : 'p option;
  type_id : ('p * 's * 'e) Type.Id.t;
}

let id machine = machine.id
let init machine = machine.init
let name machine = machine.name
let states machine = machine.states

let event_name machine event =
  Option.map (fun event_name -> event_name event) machine.event_name

type codecs =
  | Codecs : {
      id : string;
      type_id : ('p * 's * 'e) Type.Id.t;
      props : 'p Codec.t option;
      state : 's Codec.t option;
      event : 'e Codec.t option;
    }
      -> codecs

let registered : codecs list ref = ref []

let codecs (type p s e) (machine : (p, s, e) t) :
    (p Codec.t option * s Codec.t option * e Codec.t option) option =
  let rec find :
      codecs list ->
      (p Codec.t option * s Codec.t option * e Codec.t option) option = function
    | [] ->
        None
    | Codecs entry :: rest -> (
        match Type.Id.provably_equal entry.type_id machine.type_id with
        | Some Type.Equal ->
            Some (entry.props, entry.state, entry.event)
        | None ->
            find rest
      )
  in
  find !registered

let register_codecs machine ?props ?state ?event () =
  registered :=
    Codecs { id = machine.id; type_id = machine.type_id; props; state; event }
    :: List.filter
         (fun (Codecs { type_id; _ }) ->
           Option.is_none (Type.Id.provably_equal type_id machine.type_id)
         )
         !registered

let codec machine what = function
  | Some (Some codec) ->
      Ok codec
  | Some None ->
      Error
        ("the machine \"" ^ machine.id ^ "\" is registered with no " ^ what
       ^ " codec: give ~" ^ what ^ " to Machine.register_codecs"
        )
  | None ->
      Error
        ("the machine \"" ^ machine.id
       ^ "\" has no registered codecs: call Machine.register_codecs on it in \
          the codec module of the app (Codecs.register in app/shared/codecs.ml \
          of an app that silica new made), and call it before asking for a \
          codec, such as at the start of check/main.ml"
        )

let props_codec machine =
  codec machine "props"
    (Option.map (fun (props, _, _) -> props) (codecs machine))

let state_codec machine =
  codec machine "state"
    (Option.map (fun (_, state, _) -> state) (codecs machine))

let event_codec machine =
  codec machine "event"
    (Option.map (fun (_, _, event) -> event) (codecs machine))

let registered_codecs () = List.map (fun (Codecs { id; _ }) -> id) !registered
let is_final machine = machine.final
let default_props machine = machine.default_props
let type_id machine = machine.type_id
let run actions = List.map (fun action -> Action.Run action) actions

let owner machine state =
  let name = name machine state in
  match String.index_opt name '.' with
  | Some dot ->
      String.sub name 0 dot
  | None ->
      name

let owned machine props state =
  let prefix = machine.id ^ "/" ^ owner machine state ^ "/" in
  let counts = Hashtbl.create 8 in
  List.map
    (fun source ->
      let key = Host.key source in
      let count = 1 + Option.value ~default:0 (Hashtbl.find_opt counts key) in
      Hashtbl.replace counts key count;
      let unique =
        if count = 1 then
          key
        else
          key ^ "#" ^ string_of_int count
      in
      (prefix ^ unique, source)
    )
    (machine.during props state)

let active_with_props machine props state =
  List.map
    (fun (id, source) ->
      match (Host.delay source, Host.topic source) with
      | Some ms, _ ->
          Timer { id; ms }
      | None, Some topic ->
          Subscription { id; topic }
      | None, None when Host.is_held source ->
          Held { id; name = Host.name source }
      | None, None ->
          Call { id; path = Host.name source }
    )
    (owned machine props state)

let held_with_props machine props state =
  List.filter_map Host.held (machine.during props state)

let starts sources = List.map (fun (id, source) -> Host.start id source) sources
let stops sources = List.map (fun (id, _) -> Action.Stop id) sources

let enter machine props state =
  run (machine.entry props state) @ starts (owned machine props state)

let exit_with_props machine props state =
  run (machine.exit props state) @ stops (owned machine props state)

let without others sources =
  List.filter (fun (id, _) -> not (List.mem_assoc id others)) sources

let move ?finished machine ~from_props ~to_props state next ~reenter actions =
  if
    reenter
    || owner machine next <> owner machine state
    || not (machine.same state next)
  then
    ( next,
      exit_with_props machine from_props state
      @ run actions
      @ enter machine to_props next,
      Entered
    )
  else
    let before =
      List.filter
        (fun (id, _) -> Some id <> finished)
        (owned machine from_props state)
    and after = owned machine to_props next in
    let changed =
      List.filter
        (fun (id, source) ->
          match List.assoc_opt id before with
          | Some old ->
              not (Host.same (Host.map (machine.rewitness next) old) source)
          | None ->
              false
        )
        after
    in
    ( next,
      stops (without after before @ changed)
      @ run actions
      @ starts (without before after @ changed),
      Kept
    )

let apply ?finished machine ~from_props ~to_props state = function
  | Plain.Ignore ->
      move ?finished machine ~from_props ~to_props state state ~reenter:false []
  | Plain.Stay actions ->
      move ?finished machine ~from_props ~to_props state state ~reenter:false
        actions
  | Plain.Go next ->
      move ?finished machine ~from_props ~to_props state next ~reenter:false []
  | Plain.Go_with (next, actions) ->
      move ?finished machine ~from_props ~to_props state next ~reenter:false
        actions
  | Plain.Reenter next ->
      move machine ~from_props ~to_props state next ~reenter:true []

let step_with_props ?finished machine props state event =
  if machine.final state then
    (state, [], Unhandled)
  else
    match machine.update props state event with
    | Plain.Ignore ->
        (state, [], Unhandled)
    | (Plain.Stay _ | Plain.Go _ | Plain.Go_with _ | Plain.Reenter _) as next ->
        apply ?finished machine ~from_props:props ~to_props:props state next

let can_with_props machine props state event =
  (not (machine.final state))
  &&
  match machine.update props state event with
  | Plain.Ignore ->
      false
  | Plain.Stay _ | Plain.Go _ | Plain.Go_with _ | Plain.Reenter _ ->
      true

let props_step machine ~previous props state =
  let next =
    if machine.final state then
      Plain.Ignore
    else
      machine.on_props previous props state
  in
  let from_props = Option.value previous ~default:props in
  let state, actions, how =
    apply machine ~from_props ~to_props:props state next
  in
  match (next, actions) with
  | Plain.Ignore, [] ->
      (state, [], Unhandled)
  | (Plain.Ignore | Plain.Stay _ | Plain.Go _ | Plain.Go_with _ | Plain.Reenter _), _ ->
      (state, actions, how)

let start_with_props machine props =
  let state = machine.init in
  let state, actions, _ = props_step machine ~previous:None props state in
  (state, run machine.first @ enter machine props machine.init @ actions)

let resume_with_props machine props state = starts (owned machine props state)

let set_props machine ~previous props state =
  props_step machine ~previous:(Some previous) props state

let start machine = start_with_props machine ()
let resume machine state = resume_with_props machine () state

let step ?finished machine state event =
  step_with_props ?finished machine () state event

let exit machine state = exit_with_props machine () state
let active machine state = active_with_props machine () state
let held machine state = held_with_props machine () state
let can machine state event = can_with_props machine () state event

let build ~id ~init ~name ~states ~event_name ~during ~entry ~exit ~final ~start
    ~on_props ~same ~rewitness ~default_props update =
  {
    id;
    init;
    name;
    states;
    event_name;
    final = Option.value final ~default:(fun _ -> false);
    during = Option.value during ~default:(fun _ _ -> []);
    entry = Option.value entry ~default:(fun _ _ -> []);
    exit = Option.value exit ~default:(fun _ _ -> []);
    first = Option.value start ~default:[];
    on_props = Option.value on_props ~default:(fun _ _ _ -> Plain.Ignore);
    update;
    same;
    rewitness;
    default_props;
    type_id = Type.Id.make ();
  }


let without_props function_ = Option.map (fun f () state -> f state) function_

let rec plain : type any sent current target.
    (target -> any) -> (any, sent, current, target) next -> (any, sent) Plain.t
    =
 fun pack -> function
  | Ignore ->
      Plain.Ignore
  | Stay actions ->
      Plain.Stay actions
  | Go target ->
      Plain.Go (pack target)
  | Go_with (target, actions) ->
      Plain.Go_with (pack target, actions)
  | Reenter target ->
      Plain.Reenter (pack target)
  | Choose next ->
      plain Fun.id next

let props_next
    (on_props : ('p option -> 'p -> 's -> ('s, 'e, 's, 's) next) option) =
  Option.map
    (fun on_props previous props state ->
      plain Fun.id (on_props previous props state)
    )
    on_props

module type Kinds = sig
  type _ state
  type (_, _) event
  type any = Any : _ state -> any
  type sent = Sent : 'from state * ('from, _) event -> sent

  val kind : 'kind state -> 'kind Kind.t
end

let make_with_props (module Kinds : Kinds) (type p) ~id ~init ?states
    ?event_name ?during ?entry ?exit ?final ?start ?on_props
    (update :
      'from 'to_.
      p ->
      'from Kinds.state ->
      ('from, 'to_) Kinds.event ->
      (Kinds.any, Kinds.sent, 'from Kinds.state, 'to_ Kinds.state) next
      ) : (p, Kinds.any, Kinds.sent) t =
  let pack state = Kinds.Any state in
  let same (Kinds.Any first) (Kinds.Any second) =
    Option.is_some (Kind.same (Kinds.kind first) (Kinds.kind second))
  in
  let rewitness (Kinds.Any state) (Kinds.Sent (made, event) as sent) =
    match Kind.same (Kinds.kind made) (Kinds.kind state) with
    | Some Equal ->
        Kinds.Sent (state, event)
    | None ->
        sent
  in
  let step props (Kinds.Any state) (Kinds.Sent (made, event)) =
    match Kind.same (Kinds.kind made) (Kinds.kind state) with
    | Some Equal ->
        plain pack (update props state event)
    | None ->
        Plain.Ignore
  in
  build ~id ~init:(Kinds.Any init)
    ~name:(fun (Kinds.Any state) -> Kind.name (Kinds.kind state))
    ~states ~event_name ~during ~entry ~exit ~final ~start
    ~on_props:(props_next on_props) ~same ~rewitness ~default_props:None step

let make (module Kinds : Kinds) ~id ~init ?states ?event_name ?during ?entry
    ?exit ?final ?start
    (update :
      'from 'to_.
      'from Kinds.state ->
      ('from, 'to_) Kinds.event ->
      (Kinds.any, Kinds.sent, 'from Kinds.state, 'to_ Kinds.state) next
      ) : (unit, Kinds.any, Kinds.sent) t =
  {
    (make_with_props
       (module Kinds)
       ~id ~init ?states ?event_name ?during:(without_props during)
       ?entry:(without_props entry) ?exit:(without_props exit) ?final ?start
       (fun () state event -> update state event)
    )
    with
    default_props = Some ();
  }

module type Kinds_generic = sig
  type (_, _) state
  type (_, _, _) event
  type 'params any = Any : ('params, _) state -> 'params any

  type 'params sent =
    | Sent : ('params, 'from) state * ('params, 'from, _) event -> 'params sent

  val kind : ('params, 'kind) state -> 'kind Kind.t
end

let make_generic_with_props (module Kinds : Kinds_generic) (type params p) ~id
    ~init ?states ?event_name ?during ?entry ?exit ?final ?start ?on_props
    (update :
      'from 'to_.
      p ->
      (params, 'from) Kinds.state ->
      (params, 'from, 'to_) Kinds.event ->
      ( params Kinds.any,
        params Kinds.sent,
        (params, 'from) Kinds.state,
        (params, 'to_) Kinds.state )
      next
      ) : (p, params Kinds.any, params Kinds.sent) t =
  let pack state : params Kinds.any = Kinds.Any state in
  let same (Kinds.Any first : params Kinds.any)
      (Kinds.Any second : params Kinds.any) =
    Option.is_some (Kind.same (Kinds.kind first) (Kinds.kind second))
  in
  let rewitness (Kinds.Any state : params Kinds.any)
      (Kinds.Sent (made, event) as sent : params Kinds.sent) =
    match Kind.same (Kinds.kind made) (Kinds.kind state) with
    | Some Equal ->
        Kinds.Sent (state, event)
    | None ->
        sent
  in
  let step props (Kinds.Any state : params Kinds.any)
      (Kinds.Sent (made, event) : params Kinds.sent) =
    match Kind.same (Kinds.kind made) (Kinds.kind state) with
    | Some Equal ->
        plain pack (update props state event)
    | None ->
        Plain.Ignore
  in
  build ~id ~init:(Kinds.Any init)
    ~name:(fun (Kinds.Any state : params Kinds.any) ->
      Kind.name (Kinds.kind state)
    )
    ~states ~event_name ~during ~entry ~exit ~final ~start
    ~on_props:(props_next on_props) ~same ~rewitness ~default_props:None step

let make_generic (module Kinds : Kinds_generic) (type params) ~id ~init ?states
    ?event_name ?during ?entry ?exit ?final ?start
    (update :
      'from 'to_.
      (params, 'from) Kinds.state ->
      (params, 'from, 'to_) Kinds.event ->
      ( params Kinds.any,
        params Kinds.sent,
        (params, 'from) Kinds.state,
        (params, 'to_) Kinds.state )
      next
      ) : (unit, params Kinds.any, params Kinds.sent) t =
  {
    (make_generic_with_props
       (module Kinds)
       ~id ~init ?states ?event_name ?during:(without_props during)
       ?entry:(without_props entry) ?exit:(without_props exit) ?final ?start
       (fun () state event -> update state event)
    )
    with
    default_props = Some ();
  }

let receive ~message ~event ?event_name machine =
  let actions list = List.map (Action.map message) list in
  let next = function
    | Plain.Ignore ->
        Plain.Ignore
    | Plain.Stay list ->
        Plain.Stay (actions list)
    | Plain.Go state ->
        Plain.Go state
    | Plain.Go_with (state, list) ->
        Plain.Go_with (state, actions list)
    | Plain.Reenter state ->
        Plain.Reenter state
  in
  {
    id = machine.id;
    init = machine.init;
    name = machine.name;
    states = machine.states;
    event_name;
    final = machine.final;
    during =
      (fun props state ->
        List.map (Host.map message) (machine.during props state)
      );
    entry = (fun props state -> actions (machine.entry props state));
    exit = (fun props state -> actions (machine.exit props state));
    first = actions machine.first;
    on_props =
      (fun previous props state ->
        next (machine.on_props previous props state)
      );
    update =
      (fun props state received ->
        next (machine.update props state (event state received))
      );
    same = machine.same;
    rewitness = (fun _ received -> received);
    default_props = machine.default_props;
    type_id = Type.Id.make ();
  }
