module Kinds = struct
  type (_, _) state =
    | Idle : ('params, [ `idle ]) state
    | Loading : {
        input : 'i;
        last : 'o option;
      }
        -> ('i * 'o * 'x, [ `loading ]) state
    | Ready : { input : 'i; data : 'o } -> ('i * 'o * 'x, [ `ready ]) state
    | Rejected : {
        input : 'i;
        reason : 'x;
        last : 'o option;
      }
        -> ('i * 'o * 'x, [ `rejected ]) state
    | Failed : {
        input : 'i;
        error : Remote.error;
        last : 'o option;
      }
        -> ('i * 'o * 'x, [ `failed ]) state

  type (_, _, _) event =
    | Load : 'i -> ('i * 'o * 'x, 'from, [ `loading ]) event
    | Retry : ('params, [< `rejected | `failed ], [ `loading ]) event
    | Settled :
        ('o, 'x) Remote.answer
        -> ('i * 'o * 'x, [ `loading ], Machine.chosen) event
    | Reset : ('params, 'from, [ `idle ]) event

  type 'params any = Any : ('params, _) state -> 'params any

  type 'params sent =
    | Sent : ('params, 'from) state * ('params, 'from, _) event -> 'params sent

  let idle : [ `idle ] Kind.t = Kind.make "idle"
  let loading : [ `loading ] Kind.t = Kind.make "loading"
  let ready : [ `ready ] Kind.t = Kind.make "ready"
  let rejected : [ `rejected ] Kind.t = Kind.make "rejected"
  let failed : [ `failed ] Kind.t = Kind.make "failed"

  let kind : type params kind. (params, kind) state -> kind Kind.t = function
    | Idle ->
        idle
    | Loading _ ->
        loading
    | Ready _ ->
        ready
    | Rejected _ ->
        rejected
    | Failed _ ->
        failed
end

include Kinds

let data : type i o x. (i * o * x) any -> o option = function
  | Any Idle ->
      None
  | Any (Ready { data; _ }) ->
      Some data
  | Any (Loading { last; _ })
  | Any (Rejected { last; _ })
  | Any (Failed { last; _ }) ->
      last

let label : type params from to_. (params, from, to_) event -> string = function
  | Load _ ->
      "load"
  | Retry ->
      "retry"
  | Settled (Remote.Ok _) ->
      "settled ok"
  | Settled (Remote.Rejected _) ->
      "settled rejected"
  | Settled (Remote.Failed _) ->
      "settled error"
  | Reset ->
      "reset"

let event_name (Sent (_, event)) = label event

let ( let* ) = Result.bind
let unknown name = Error ("unknown constructor " ^ name)
let fields pairs = Silica_json.Json.declassify (`Assoc pairs)

let state_codec (type i o x) (endpoint : (i, o, x) Remote.endpoint) :
    (i * o * x) any Codec.t =
  let input = Remote.input endpoint
  and output = Remote.output endpoint
  and rejected = Remote.rejected endpoint in
  let last = Codec.option output in
  Codec.make
    ~encode:(fun (Any state) ->
      match state with
      | Idle ->
          Codec.constructor "Idle" []
      | Loading { input = value; last = old } ->
          Codec.constructor "Loading"
            [
              fields
                [ ("input", input.encode value); ("last", last.encode old) ];
            ]
      | Ready { input = value; data } ->
          Codec.constructor "Ready"
            [
              fields
                [ ("input", input.encode value); ("data", output.encode data) ];
            ]
      | Rejected { input = value; reason; last = old } ->
          Codec.constructor "Rejected"
            [
              fields
                [
                  ("input", input.encode value);
                  ("reason", rejected.encode reason);
                  ("last", last.encode old);
                ];
            ]
      | Failed { input = value; error; last = old } ->
          Codec.constructor "Failed"
            [
              fields
                [
                  ("input", input.encode value);
                  ("error", Remote.error_codec.encode error);
                  ("last", last.encode old);
                ];
            ]
    )
    ~decode:(fun json ->
      let* name, arguments = Codec.constructor_of json in
      match (name, arguments) with
      | "Idle", [] ->
          Ok (Any Idle)
      | "Loading", [ record ] ->
          let* value = Codec.field "input" input record in
          let* old = Codec.field "last" last record in
          Ok (Any (Loading { input = value; last = old }))
      | "Ready", [ record ] ->
          let* value = Codec.field "input" input record in
          let* data = Codec.field "data" output record in
          Ok (Any (Ready { input = value; data }))
      | "Rejected", [ record ] ->
          let* value = Codec.field "input" input record in
          let* reason = Codec.field "reason" rejected record in
          let* old = Codec.field "last" last record in
          Ok (Any (Rejected { input = value; reason; last = old }))
      | "Failed", [ record ] ->
          let* value = Codec.field "input" input record in
          let* error = Codec.field "error" Remote.error_codec record in
          let* old = Codec.field "last" last record in
          Ok (Any (Failed { input = value; error; last = old }))
      | name, _ ->
          unknown name
    )

let event_codec (type i o x) (endpoint : (i, o, x) Remote.endpoint) :
    (i * o * x) sent Codec.t =
  let input = Remote.input endpoint
  and answer =
    Remote.answer_codec (Remote.output endpoint) (Remote.rejected endpoint)
  and state = state_codec endpoint in
  let encode : type from to_. (i * o * x, from, to_) event -> Silica_json.Json.t
      = function
    | Load value ->
        Codec.constructor "Load" [ input.encode value ]
    | Retry ->
        Codec.constructor "Retry" []
    | Settled value ->
        Codec.constructor "Settled" [ answer.encode value ]
    | Reset ->
        Codec.constructor "Reset" []
  in
  let sent (Any made) json =
    let* name, arguments = Codec.constructor_of json in
    match (name, arguments, made) with
    | "Load", [ value ], (Idle | Loading _ | Ready _ | Rejected _ | Failed _) ->
        let* value = input.decode value in
        Ok (Sent (made, Load value))
    | "Reset", [], (Idle | Loading _ | Ready _ | Rejected _ | Failed _) ->
        Ok (Sent (made, Reset))
    | "Retry", [], Rejected _ ->
        Ok (Sent (made, Retry))
    | "Retry", [], Failed _ ->
        Ok (Sent (made, Retry))
    | "Retry", _, (Idle | Loading _ | Ready _ | Rejected _ | Failed _) ->
        Error "Retry starts from rejected or failed only"
    | "Settled", [ value ], Loading _ ->
        let* value = answer.decode value in
        Ok (Sent (made, Settled value))
    | "Settled", _, (Idle | Loading _ | Ready _ | Rejected _ | Failed _) ->
        Error "Settled starts from loading only"
    | name, _, (Idle | Loading _ | Ready _ | Rejected _ | Failed _) ->
        unknown name
  in
  Codec.make
    ~encode:(fun (Sent (made, event)) ->
      Codec.constructor "Sent" [ state.encode (Any made); encode event ]
    )
    ~decode:(fun json ->
      let* name, arguments = Codec.constructor_of json in
      match (name, arguments) with
      | "Sent", [ made; event ] ->
          let* made = state.decode made in
          sent made event
      | name, _ ->
          unknown name
    )

let update : type i o x from to_.
    (i * o * x, from) state ->
    (i * o * x, from, to_) event ->
    ( (i * o * x) any,
      (i * o * x) sent,
      (i * o * x, from) state,
      (i * o * x, to_) state
    )
    Machine.next =
 fun state event ->
  match (state, event) with
  | _, Load input ->
      Reenter (Loading { input; last = data (Any state) })
  | _, Reset ->
      Go Idle
  | Rejected { input; last; _ }, Retry ->
      Reenter (Loading { input; last })
  | Failed { input; last; _ }, Retry ->
      Reenter (Loading { input; last })
  | Loading { input; _ }, Settled (Remote.Ok data) ->
      Choose (Go (Any (Ready { input; data })))
  | Loading { input; last }, Settled (Remote.Rejected reason) ->
      Choose (Go (Any (Rejected { input; reason; last })))
  | Loading { input; last }, Settled (Remote.Failed error) ->
      Choose (Go (Any (Failed { input; error; last })))

let make ?timeout_ms ~id endpoint =
  Machine.make_generic
    (module Kinds)
    ~id ~init:Idle
    ~states:[ "idle"; "loading"; "ready"; "rejected"; "failed" ]
    ~event_name
    ~during:(fun (Any state) ->
      match state with
      | Loading { input; _ } ->
          [
            Remote.call ?timeout_ms endpoint input (fun answer ->
                Sent (state, Settled answer)
            );
          ]
      | Idle | Ready _ | Rejected _ | Failed _ ->
          []
    )
    update
