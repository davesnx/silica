(** Statecharts whose transitions the compiler checks.

    The states are a GADT indexed by their kind, a polymorphic variant tag such
    as [[ `idle ]]. An event is indexed by the kinds it can start from and the
    kind it goes to. The update is one total function: the compiler refuses a
    pair of a state and an event that cannot happen, and a step to a kind that
    the event does not name. The view and [during] of a state can only make
    events that start from the kind of that state.

    {[
      module Save = struct
        type _ state =
          | Idle : [ `idle ] state
          | Saving : [ `saving ] state
          | Saved : string -> [ `saved ] state

        type (_, _) event =
          | Save : ([ `idle ], [ `saving ]) event
          | Answer :
              (string, string) Remote.answer
              -> ([ `saving ], Machine.chosen) event
          | Reset : ([< `saving | `saved ], [ `idle ]) event

        type any = Any : _ state -> any
        type sent = Sent : 'from state * ('from, _) event -> sent

        let idle : [ `idle ] Kind.t = Kind.make "idle"
        let saving : [ `saving ] Kind.t = Kind.make "saving"
        let saved : [ `saved ] Kind.t = Kind.make "saved"

        let kind : type kind. kind state -> kind Kind.t = function
          | Idle ->
              idle
          | Saving ->
              saving
          | Saved _ ->
              saved
      end

      open Save

      let update : type from to_.
          from state ->
          (from, to_) event ->
          (any, sent, from state, to_ state) Machine.next =
       fun state event ->
        match (state, event) with
        | Idle, Save ->
            Go Saving
        | Saving, Answer (Ok time) ->
            Choose (Go (Any (Saved time)))
        | Saving, Answer _ ->
            Choose (Go (Any Idle))
        | (Saving | Saved _), Reset ->
            Go Idle

      let machine =
        Machine.make (module Save) ~id:"save" ~init:Idle
          ~states:[ "idle"; "saving"; "saved" ]
          ~during:(fun (Any state) ->
            match state with
            | Saving ->
                [
                  Remote.call save "draft" (fun answer ->
                      Sent (state, Answer answer)
                  );
                ]
            | Saved _ ->
                [ Host.after 2000 (Sent (state, Reset)) ]
            | Idle ->
                []
          )
          update
    ]}

    The module of the machine gives the types of {!Kinds}: [state], [event],
    [any], [sent] and the function [kind]. An update has no [| _ -> Ignore]
    arm: a pair that cannot happen is left out, or written with [-> .].

    {b Start kinds.} An event that starts from one kind names it:
    [([ `idle ], ...) event]. An event that starts from some kinds lists them:
    [([< `saving | `saved ], ...) event]. An event that can start from every
    kind leaves the start free: [('from, [ `idle ]) event].

    {b Events and their state.} A view or a [during] list makes an event with
    [Sent (state, event)], where [state] is the state that it shows. The type of
    [event] must start from the kind of [state]. silica keeps the state with the
    event. When the event arrives and the machine is in a state of another kind,
    the event is late: silica drops it, and the update does not see it. When it
    arrives in a state of the same kind, the update gets the current state.

    {b Targets that data decides.} When the data of the event, the state or the
    props decides the next state, the event goes to {!chosen}, and the update
    wraps its step in [Choose]. The compiler does not check that target.

    {b Steps.} The machine enters a state when its name changes. A step to a
    state with the same name keeps its resources running, except those whose
    {!Host.key} changed; [Reenter] stops and starts them all again. A step to
    another kind always exits and enters. A sub-state ({!Kind.sub}) has a name
    with a dot: the part before the first dot is the state that owns the
    resources, so a step from ["list.live"] to ["list.offline"] runs no [exit]
    and no [entry] and keeps each resource whose key did not change, while the
    spec, the traces and the golden views still show two states. Hosts carry
    this out through the actions {!Action.host}: [Start_timer], [Start_call],
    [Start_live], [Start_held] and [Stop]; a host drops a timer or answer whose
    id was stopped.

    A component with props uses [make_with_props]: the update, [during], [entry]
    and [exit] get the props, and the props are not an event. A machine whose
    states have a type parameter, such as the input of a call, uses
    [make_generic] (see {!Kinds_generic}). *)

type chosen = [ `chosen ]
(** The target of an event when data decides the next state. The update gives
    [Choose next] for such an event, and the compiler does not check the target
    of [next]. *)

(** The step that the update gives for a state ['current] and an event whose
    target state is ['target]. ['any] and ['sent] are the [any] and [sent] of
    the machine (see {!Kinds}). *)
type ('any, 'sent, 'current, 'target) next =
  | Ignore : ('any, 'sent, 'current, 'target) next
      (** The event is not handled: the snapshot does not change. Give it when
          a guard on the data or the props refuses the event. *)
  | Stay : 'sent Action.t list -> ('any, 'sent, 'current, 'current) next
      (** Keep the snapshot and run the actions. Only for an event that goes to
          its start kind, or inside [Choose]. *)
  | Go : 'target -> ('any, 'sent, 'current, 'target) next
      (** Go to the state. When its name is the name of the current one, or a
          sub-state of the same state, no exit, no entry, and the resources
          whose key did not change keep running. *)
  | Go_with :
      'target * 'sent Action.t list
      -> ('any, 'sent, 'current, 'target) next
      (** Like [Go], and run the actions between the exit and the entry. *)
  | Reenter : 'target -> ('any, 'sent, 'current, 'target) next
      (** Like [Go], but exit and enter also when the name does not change:
          all resources start again. A debounce is [Reenter] on a state with a
          timer in [during]. *)
  | Choose :
      ('any, 'sent, 'any, 'any) next
      -> ('any, 'sent, 'current, 'target) next
      (** The step of an event whose target data decides. The step inside goes
          to a packed state, such as [Choose (Go (Any (Saved time)))], and the
          compiler does not check its kind. Use it only for an event that goes
          to {!chosen}. *)

type ('p, 's, 'e) t
(** A machine with props ['p], snapshots ['s] and events ['e]. For a machine
    made by {!make}, the snapshots are the [any] and the events the [sent] of
    its module. *)

(** The types of a machine. *)
module type Kinds = sig
  type _ state
  (** The states, indexed by their kind. *)

  type (_, _) event
  (** The events, indexed by the kinds they start from and the kind they go to
      ({!chosen} when data decides). *)

  type any = Any : _ state -> any  (** A state of any kind: a snapshot. *)

  type sent =
    | Sent : 'from state * ('from, _) event -> sent
        (** The event, with the state whose view or [during] made it. *)

  val kind : 'kind state -> 'kind Kind.t
  (** The kind of the state. Its name is the name of the state in the spec,
      the checker and the traces. *)
end

val make :
  (module Kinds : Kinds) ->
  id:string ->
  init:_ Kinds.state ->
  ?states:string list ->
  ?event_name:(Kinds.sent -> string) ->
  ?during:(Kinds.any -> Kinds.sent Host.t list) ->
  ?entry:(Kinds.any -> Kinds.sent Action.t list) ->
  ?exit:(Kinds.any -> Kinds.sent Action.t list) ->
  ?final:(Kinds.any -> bool) ->
  ?start:Kinds.sent Action.t list ->
  ('from 'to_.
  'from Kinds.state ->
  ('from, 'to_) Kinds.event ->
  (Kinds.any, Kinds.sent, 'from Kinds.state, 'to_ Kinds.state) next) ->
  (unit, Kinds.any, Kinds.sent) t
(** [make (module Kinds) ~id ~init update] is a machine with no props. Write
    the update as
    [let update : type from to_. from state -> (from, to_) event -> (any, sent,
     from state, to_ state) Machine.next = ...].

    [id] names the machine in the spec, in the checker and in the ids of its
    resources. [states] lists the names of all the kinds, so that the checker
    can report the states that no run reached; with no [states], the checker
    says that it cannot report them for this machine.

    [event_name] names an event on the edges of the spec, in the checker and
    in traces, and [Check.event] finds an event by it. With no [event_name],
    the tools label an event by its cause, such as [press button "Save"],
    [after 2000ms] or [ok /api/save] (see {!Transition.cause_label}).

    [during] lists the timers ({!Host.after}), calls ({!Remote.call}) and
    resources that run during a snapshot (see {!Host.key}). [entry] and [exit]
    give the actions of entering and leaving a state. A [final] snapshot
    handles no event. [start] are actions that run once, before the entry of
    [init]. *)

val make_with_props :
  (module Kinds : Kinds) ->
  id:string ->
  init:_ Kinds.state ->
  ?states:string list ->
  ?event_name:(Kinds.sent -> string) ->
  ?during:('p -> Kinds.any -> Kinds.sent Host.t list) ->
  ?entry:('p -> Kinds.any -> Kinds.sent Action.t list) ->
  ?exit:('p -> Kinds.any -> Kinds.sent Action.t list) ->
  ?final:(Kinds.any -> bool) ->
  ?start:Kinds.sent Action.t list ->
  ?on_props:
    ('p option ->
    'p ->
    Kinds.any ->
    (Kinds.any, Kinds.sent, Kinds.any, Kinds.any) next) ->
  ('from 'to_.
  'p ->
  'from Kinds.state ->
  ('from, 'to_) Kinds.event ->
  (Kinds.any, Kinds.sent, 'from Kinds.state, 'to_ Kinds.state) next) ->
  ('p, Kinds.any, Kinds.sent) t
(** Like {!make}, for a component with props: the parent gives them with
    {!Component.node}, and the update, [during], [entry] and [exit] get the
    props of the moment. [on_props previous props state] runs when the
    component starts ([previous = None]) and when the parent gives other
    props; it defaults to [Ignore]. The props decide its target, so its steps
    go to packed states, such as [Go (Any Open)]. After it, the resources are
    compared by key, as after a step, so a resource that depends on the props
    starts again when they change. *)

(** {!Kinds} for states and events with a type parameter ['params], such as the
    content events of a popover or the input of a call. Use a tuple for more
    than one parameter. *)
module type Kinds_generic = sig
  type (_, _) state
  type (_, _, _) event
  type 'params any = Any : ('params, _) state -> 'params any

  type 'params sent =
    | Sent : ('params, 'from) state * ('params, 'from, _) event -> 'params sent

  val kind : ('params, 'kind) state -> 'kind Kind.t
end

val make_generic :
  (module Kinds : Kinds_generic) ->
  id:string ->
  init:('params, _) Kinds.state ->
  ?states:string list ->
  ?event_name:('params Kinds.sent -> string) ->
  ?during:('params Kinds.any -> 'params Kinds.sent Host.t list) ->
  ?entry:('params Kinds.any -> 'params Kinds.sent Action.t list) ->
  ?exit:('params Kinds.any -> 'params Kinds.sent Action.t list) ->
  ?final:('params Kinds.any -> bool) ->
  ?start:'params Kinds.sent Action.t list ->
  ('from 'to_.
  ('params, 'from) Kinds.state ->
  ('params, 'from, 'to_) Kinds.event ->
  ( 'params Kinds.any,
    'params Kinds.sent,
    ('params, 'from) Kinds.state,
    ('params, 'to_) Kinds.state )
  next) ->
  (unit, 'params Kinds.any, 'params Kinds.sent) t
(** {!make} for {!Kinds_generic}. *)

val make_generic_with_props :
  (module Kinds : Kinds_generic) ->
  id:string ->
  init:('params, _) Kinds.state ->
  ?states:string list ->
  ?event_name:('params Kinds.sent -> string) ->
  ?during:('p -> 'params Kinds.any -> 'params Kinds.sent Host.t list) ->
  ?entry:('p -> 'params Kinds.any -> 'params Kinds.sent Action.t list) ->
  ?exit:('p -> 'params Kinds.any -> 'params Kinds.sent Action.t list) ->
  ?final:('params Kinds.any -> bool) ->
  ?start:'params Kinds.sent Action.t list ->
  ?on_props:
    ('p option ->
    'p ->
    'params Kinds.any ->
    ( 'params Kinds.any,
      'params Kinds.sent,
      'params Kinds.any,
      'params Kinds.any )
    next) ->
  ('from 'to_.
  'p ->
  ('params, 'from) Kinds.state ->
  ('params, 'from, 'to_) Kinds.event ->
  ( 'params Kinds.any,
    'params Kinds.sent,
    ('params, 'from) Kinds.state,
    ('params, 'to_) Kinds.state )
  next) ->
  ('p, 'params Kinds.any, 'params Kinds.sent) t
(** {!make_with_props} for {!Kinds_generic}. *)

val receive :
  message:('e -> 'message) ->
  event:('s -> 'message -> 'e) ->
  ?event_name:('message -> string) ->
  ('p, 's, 'e) t ->
  ('p, 's, 'message) t
(** [receive ~message ~event machine] is the machine with the events
    ['message], for a host that sends events and does not see the states, such
    as the URL changes of a router. When a message arrives, [event snapshot
    message] makes the event of [machine] at the current snapshot, so a message
    is never late. [message] changes each event that [machine] makes in its
    actions and its [during] list into a message. *)

val id : ('p, 's, 'e) t -> string

val init : ('p, 's, 'e) t -> 's

val name : ('p, 's, 'e) t -> 's -> string

val states : ('p, 's, 'e) t -> string list option

val event_name : ('p, 's, 'e) t -> 'e -> string option
(** The name of the event by the [event_name] given to {!make}, or
    [None] when the machine has none. *)

val register_codecs :
  ('p, 's, 'e) t ->
  ?props:'p Codec.t ->
  ?state:'s Codec.t ->
  ?event:'e Codec.t ->
  unit ->
  unit
(** [register_codecs machine ?props ?state ?event ()] gives the machine JSON
    codecs of its props, snapshots and events, for traces, replay and
    development tools. A second call for the same machine replaces the first.

    The state codec also lets a machine keep its snapshot across a hot reload
    and a restart of the server under [silica dev]: the old code encodes the
    snapshot and the new code decodes it (see {!Handoff}). A machine with no
    state codec starts again, unless it is at the snapshot it starts in.

    Call it from development entry points (tests, the checker suite, a
    development client), and a release bundle that never calls it carries no
    codec. Leave out a codec when the values hold closures or other data that is
    not plain data. *)

val props_codec : ('p, 's, 'e) t -> ('p Codec.t, string) result
(** The props codec given to {!register_codecs}, or an [Error] as for
    {!state_codec}. *)

val state_codec : ('p, 's, 'e) t -> ('s Codec.t, string) result
(** The state codec given to {!register_codecs}. [Error] names the machine and
    says how to register it. *)

val event_codec : ('p, 's, 'e) t -> ('e Codec.t, string) result
(** The event codec given to {!register_codecs}, or an [Error] as for
    {!state_codec}. *)

val registered_codecs : unit -> string list
(** The ids of the machines with registered codecs, the latest first. A test of
    an app checks with it that the codec module registers every machine whose
    events are plain data. *)

val is_final : ('p, 's, 'e) t -> 's -> bool
(** A final state ignores every event. *)

val default_props : ('p, 's, 'e) t -> 'p option
(** [Some ()] for a machine made by [make], [None] for one made by
    {!make_with_props}. *)

val type_id : ('p, 's, 'e) t -> ('p * 's * 'e) Type.Id.t
(** A type id made by {!make}, one for each machine. Hosts use it to
    know that two machines with the same id have the same types. *)

(** {1 Running a machine}

    Each function that runs a machine has two forms. The plain form, such as
    {!step}, is for a machine made by [make] and takes no props. The form with
    [_with_props], such as {!step_with_props}, takes the props after the
    machine: use it for a machine made by [make_with_props], and in a host that
    runs machines with any props. *)

type resource =
  | Timer of { id : string; ms : int }
  | Call of { id : string; path : string }
  | Subscription of { id : string; topic : string }
  | Held of { id : string; name : string }
      (** A timer, call, subscription or held resource that runs during a
          snapshot. [id] is the id used by the actions [Start_timer],
          [Start_call], [Start_held], [Start_live] and [Stop] of {!Action.host}.
      *)

val active : (unit, 's, 'e) t -> 's -> resource list
(** The resources that run during the snapshot. After [start], [step] or
    [set_props], the actions and this list agree: a resource is running if and
    only if its id was started and not stopped. *)

val active_with_props : ('p, 's, 'e) t -> 'p -> 's -> resource list

val held : (unit, 's, 'e) t -> 's -> 'e Action.held list
(** The held resources (see {!Host.focus_trap}) that run during the snapshot.
    The checker reads them to know which presses can happen. *)

val held_with_props : ('p, 's, 'e) t -> 'p -> 's -> 'e Action.held list

val can : (unit, 's, 'e) t -> 's -> 'e -> bool
(** The machine handles the event in this snapshot: the snapshot is not final,
    the event is not late (it was made in a state of the kind of the snapshot,
    or it came through {!receive}), and the update does not give [Ignore]. The compiler
    already refuses an event that cannot start from a state, so [can] answers
    only for the guards of the update on data and props. A view can disable a
    button with it. *)

val can_with_props : ('p, 's, 'e) t -> 'p -> 's -> 'e -> bool

type how = Unhandled | Kept | Entered

val start : (unit, 's, 'e) t -> 's * 'e Action.host list
(** The initial snapshot after the [start] actions of the machine and the
    actions of entering it. *)

val start_with_props : ('p, 's, 'e) t -> 'p -> 's * 'e Action.host list
(** {!start} with the props, followed by [on_props None props]. *)

val resume : (unit, 's, 'e) t -> 's -> 'e Action.host list
(** [resume machine snapshot] gives the actions that run the machine again at a
    snapshot it reached before, in another process or bundle: the starts of the
    timers, calls, subscriptions and held resources that run during the
    snapshot, in the order of [during], with the ids of {!active}. A timer
    starts with its full delay and a call is sent again.

    It gives no [start] actions, no [entry] and no [on_props]: the snapshot
    entered its state before, when they ran, and their effects (a focus, a
    title, a navigation, a call made by an action) must not happen twice. After
    it, the actions and {!active} agree, as after {!start}. *)

val resume_with_props : ('p, 's, 'e) t -> 'p -> 's -> 'e Action.host list

val step :
  ?finished:string ->
  (unit, 's, 'e) t ->
  's ->
  'e ->
  's * 'e Action.host list * how
(** Run the update. A final state handles nothing; a late event and [Ignore]
    leave the snapshot unchanged ([Unhandled]). On a change of state the actions
    are: [exit] and stops of the old state, the actions of the step, [entry] and
    starts of the new state ([Entered]). A step that keeps the name, or moves to
    another sub-state of the same state, stops the resources whose key went
    away, runs the actions and starts the new resources ([Kept]). [Reenter] is
    [Entered] even when the name stays. Hosts use [Entered] to give each entry
    of a state its own instance (see {!Instance}).

    [finished] is the id of the timer or call that raised the event: it ended
    when it delivered. A handled step that keeps the name and still has a
    resource with that id in [during] starts it again, so a state whose [during]
    gives [Host.after 1000 Tick] and handles [Tick] with [Go] ticks every
    second. Hosts give it for timers and calls; subscriptions and held resources
    do not end when they deliver. *)

val step_with_props :
  ?finished:string ->
  ('p, 's, 'e) t ->
  'p ->
  's ->
  'e ->
  's * 'e Action.host list * how

val set_props :
  ('p, 's, 'e) t -> previous:'p -> 'p -> 's -> 's * 'e Action.host list * how
(** The parent gave new props: run [on_props (Some previous) props], then
    compare the resources by key. [Unhandled] when nothing changed. *)

val exit : (unit, 's, 'e) t -> 's -> 'e Action.host list
(** The actions of leaving the snapshot: [exit], then the stops of its
    resources. *)

val exit_with_props : ('p, 's, 'e) t -> 'p -> 's -> 'e Action.host list
