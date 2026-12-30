(** An app: its routes and the page of each route, as a value that tools read
    without rendering.

    {[
      let app =
        App.make routes ~guard (function
          | Home ->
              App.page
                ~children:
                  [
                    App.child Example_todo.component;
                    App.child Example_votes.component;
                    App.child Example_vote_button.component;
                  ]
                Example_home.component
          | Item id ->
              App.page_with_props Example_item.component id
          | Locked ->
              App.static <div>"Locked"</div>
          | Not_found _ ->
              App.page Example_not_found.component
          )
    ]}

    The root component of the app is {!root}: the router of {!Router.make},
    whose [render] shows the page of the route. The checker reads the same
    value: which component each page runs, and which components each page and
    each child may render ([children]).

    [children] is a declaration. The checker renders the reached states and
    reports a component that a view renders and the declaration does not list,
    and a listed child that no reached view renders. *)

type child
(** A component that a page or another child may render. *)

val child : ?children:child list -> ('p, 's, 'e) Component.t -> child
(** [child ~children component]: [component] may be rendered, and it may render
    [children] in turn. *)

type page
(** What the app shows for one route. *)

val page : ?children:child list -> (unit, 's, 'e) Component.t -> page
(** The page runs a component with no props (a machine made by {!Machine.make}).
*)

val page_with_props :
  ?children:child list -> ('p, 's, 'e) Component.t -> 'p -> page
(** The page runs a component with these props, such as the number of an item
    from the data of its route. *)

val static : ?children:child list -> Router.event Node.t -> page
(** A page with no machine of its own. [children] lists the components that its
    nodes render. *)

type 'r t
(** An app whose routes are ['r]. *)

val make :
  'r Router.routes ->
  ?guard:(from:'r option -> target:'r -> 'r Router.decision) ->
  ?exit:('r -> Router.event Action.t list) ->
  ?title:('r -> string) ->
  ?chunks:('r -> Chunk.any list) ->
  ('r -> page) ->
  'r t
(** [make routes pages]: [pages route] is the page of [route]. [guard], [exit],
    [title] and [chunks] are those of {!Router.make}. *)

val routes : 'r t -> 'r Router.routes
(** The routes given to {!make}. *)

val page_of : 'r t -> 'r -> page
(** The page of a route. *)

val root : 'r t -> Url.t -> (unit, 'r, Router.event) Component.t
(** The root component of the app at the URL: {!Router.make} with the [guard],
    [exit], [title] and [chunks] of {!make}, and a [render] that shows the page
    of the route. Raises [Failure] as {!Router.make} does. *)

val node : page -> Router.event Node.t
(** The node of a page: the component node of its component with its props, or
    the nodes of a {!static} page. *)

(** {1 Reading an app} *)

type component =
  | Component : ('p, 's, 'e) Component.t -> component
      (** A component, with its types hidden. Compare two by {!Machine.type_id}
          of their machines. *)

val page_component : page -> component option
(** The component that the page runs; [None] for a {!static} page. *)

val page_children : page -> child list
(** The [children] given to the page. *)

val child_component : child -> component
(** The component of a child. *)

val child_children : child -> child list
(** The [children] given to the child. *)
