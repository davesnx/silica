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
end

open Door
