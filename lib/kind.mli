(** The kind of a state of a machine: a name and a type, such as
    [[ `closed ] Kind.t].

    Each machine gives a [kind] function from a state to its kind (see
    {!Machine.Kinds}). silica takes the name of a state from its kind, and
    compares the kinds of two states to know if an event is late.

    {[
      let closed : [ `closed ] Kind.t = Kind.make "closed"
      let list : [ `list ] Kind.t = Kind.make "list"
      let live = Kind.sub list "live"
      let offline = Kind.sub list "offline"
    ]} *)

type 'kind t
(** A kind. Two kinds are the same kind only when one {!make} gave both. *)

val make : string -> 'kind t
(** [make name] is a new kind. Make each kind once, at the top level of the
    machine, and give it its type with an annotation. Two kinds from two calls
    are different kinds, also when their names start with the same part before a
    dot: use {!sub} for sub-states. *)

val sub : 'kind t -> string -> 'kind t
(** [sub kind name] is a sub-state of [kind]: the same kind, with the name
    ["<name of kind>.<name>"]. Events of one sub-state are not late in another
    sub-state of the same kind. A step from one sub-state to another runs no
    [exit] and no [entry], and keeps the resources whose key did not change; the
    spec, the traces and the golden views show two states. *)

val name : 'kind t -> string
(** The name of the kind, the name of its states in the spec, the checker and
    the traces. *)

val same : 'first t -> 'second t -> ('first, 'second) Type.eq option
(** [Some Equal] when the two kinds are the same kind. *)
