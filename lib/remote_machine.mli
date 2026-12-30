(** A ready-made machine for one Remote endpoint. Its states hold the input of
    the last {!Load}, so [Retry] can use it, and the data from before. A parent
    reads the state through function props (see {!Component}). *)

type (_, _) state =
  | Idle : ('params, [ `idle ]) state  (** Nothing was asked for. *)
  | Loading : {
      input : 'i;
      last : 'o option;
    }
      -> ('i * 'o * 'x, [ `loading ]) state
      (** The call runs. [last] is the data from before. *)
  | Ready : { input : 'i; data : 'o } -> ('i * 'o * 'x, [ `ready ]) state
  | Rejected : {
      input : 'i;
      reason : 'x;
      last : 'o option;
    }
      -> ('i * 'o * 'x, [ `rejected ]) state
      (** The handler answered with an application error. *)
  | Failed : {
      input : 'i;
      error : Remote.error;
      last : 'o option;
    }
      -> ('i * 'o * 'x, [ `failed ]) state
      (** The states. Their parameter is the input, output and rejection types
          of the endpoint, as a tuple. *)

type (_, _, _) event =
  | Load : 'i -> ('i * 'o * 'x, 'from, [ `loading ]) event
      (** Start a call, or restart the one in flight. A restarted call stops the
          old one, so a host never delivers an old answer. *)
  | Retry : ('params, [< `rejected | `failed ], [ `loading ]) event
      (** In [Rejected] and [Failed]: call again with the same input. *)
  | Settled :
      ('o, 'x) Remote.answer
      -> ('i * 'o * 'x, [ `loading ], Machine.chosen) event  (** The answer. *)
  | Reset : ('params, 'from, [ `idle ]) event
      (** Back to [Idle], with no data. Stops a call in flight. *)

type 'params any =
  | Any : ('params, _) state -> 'params any
      (** A state of any kind: the snapshot. *)

type 'params sent =
  | Sent : ('params, 'from) state * ('params, 'from, _) event -> 'params sent
      (** The event, with the state whose view made it. The view sends
          [Sent (state, Load input)] with the state that it shows. *)

val kind : ('params, 'kind) state -> 'kind Kind.t
(** The kinds ["idle"], ["loading"], ["ready"], ["rejected"] and ["failed"]. *)

val data : ('i * 'o * 'x) any -> 'o option
(** The data of [Ready], or the [last] data of the other states. *)

val state_codec : ('i, 'o, 'x) Remote.endpoint -> ('i * 'o * 'x) any Codec.t
(** The states as [[@@deriving json]] writes them, with the codecs of the
    endpoint, for {!Machine.register_codecs}. *)

val event_codec : ('i, 'o, 'x) Remote.endpoint -> ('i * 'o * 'x) sent Codec.t
(** The events, with the codecs of the endpoint: [["Sent", state, event]]. *)

val make :
  ?timeout_ms:int ->
  id:string ->
  ('i, 'o, 'x) Remote.endpoint ->
  (unit, ('i * 'o * 'x) any, ('i * 'o * 'x) sent) Machine.t
(** A {!Remote.call} on the endpoint runs during [Loading], with [timeout_ms]
    when given. The events are named ["load"], ["retry"], ["settled ok"],
    ["settled rejected"], ["settled error"] and ["reset"]. There is no automatic
    retry: a [Retrying] state with a {!Host.after} timer in [during] that counts
    the attempts is a pattern for the app. *)
