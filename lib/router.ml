type event = Url_changed of Url.t | Preload of Url.t
type preload = Intent | Viewport | Never

type 'r route =
  | Route : {
      path : 'data Route.t;
      make : 'data -> 'r;
      data : 'r -> 'data option;
    }
      -> 'r route

let route path make data = Route { path; make; data }

type 'r routes = {
  base : string list;
  listed : 'r route list;
  not_found : 'r -> bool;
  reenter : 'r -> bool;
  preload : 'r -> Remote.request list;
  chunked : 'r -> bool;
}

let rec strip prefix path =
  match (prefix, path) with
  | [], rest ->
      Some rest
  | p :: prefix, s :: path when p = s ->
      strip prefix path
  | _ :: _, _ ->
      None

let parse routes (url : Url.t) =
  match strip routes.base url.path with
  | None ->
      Error
        ("Router: " ^ Url.to_string url ^ " is outside the base /"
        ^ String.concat "/" routes.base
        )
  | Some path -> (
      let inner = { url with path } in
      match
        List.find_map
          (fun (Route route) ->
            Option.map route.make (Route.parse route.path inner)
          )
          routes.listed
      with
      | Some route ->
          Ok route
      | None ->
          Error
            ("Router: no route matches " ^ Url.to_string url
           ^ "; end the list with a Route.rest route"
            )
    )

let parse_exn routes url =
  match parse routes url with
  | Ok route ->
      route
  | Error message ->
      failwith message

let find routes r =
  List.find_map
    (fun (Route route) ->
      Option.map
        (fun data ->
          (Route.describe route.path, fun () -> Route.print route.path data)
        )
        (route.data r)
    )
    routes.listed

let found routes r =
  match find routes r with
  | Some found ->
      found
  | None ->
      failwith "Router: no listed route gives data for this route"

let print routes r =
  let url = (snd (found routes r)) () in
  { url with path = routes.base @ url.path }

let name routes r = fst (found routes r)
let is_not_found routes r = routes.not_found r
let url_of ?hash routes r = { (print routes r) with hash }
let navigate ?hash routes r = Action.Navigate (url_of ?hash routes r)
let replace ?hash routes r = Action.Replace (url_of ?hash routes r)

let current_attrs routes (link : Url.t) = function
  | None ->
      []
  | Some current -> (
      let now = (print routes current).path in
      match strip link.path now with
      | Some [] ->
          [ Attr.string "aria-current" "page"; Attr.bool "data-active" true ]
      | Some (_ :: _) when link.path = routes.base ->
          []
      | Some (_ :: _) ->
          [ Attr.bool "data-active" true ]
      | None ->
          []
    )

let preload_attrs routes r = function
  | Never ->
      []
  | (Intent | Viewport) as mode ->
      if routes.preload r = [] && not (routes.chunked r) then
        []
      else
        [
          Attr.string "data-silica-preload"
            ( match mode with
            | Intent ->
                "intent"
            | Viewport | Never ->
                "viewport"
            );
        ]

let anchor extra ?hash ?(preload = Intent) ?current routes r attrs children =
  let url = url_of ?hash routes r in
  Node.element "a"
    (Attr.string "href" (Url.to_string url)
    :: Attr.bool "data-silica-link" true
    :: (extra
       @ current_attrs routes url current
       @ preload_attrs routes r preload
       @ attrs
       )
    )
    children

let link ?hash ?preload ?current routes r attrs children =
  anchor [] ?hash ?preload ?current routes r attrs children

let link_replace ?hash ?preload ?current routes r attrs children =
  anchor
    [ Attr.bool "data-silica-replace" true ]
    ?hash ?preload ?current routes r attrs children

let never _ = false
let no_calls _ = []

let routes ?(base = "") ?(not_found = never) ?(reenter = never)
    ?(preload = no_calls) ?(chunked = never) listed =
  {
    base = (Url.of_string base).path;
    listed;
    not_found;
    reenter;
    preload;
    chunked;
  }

type 'r decision = Allow | Redirect of 'r | Cancel

let url_codec : Url.t Codec.t =
  {
    encode = (fun url -> Codec.string.encode (Url.to_string url));
    decode = (fun json -> Result.map Url.of_string (Codec.string.decode json));
  }

let event_codec : event Codec.t =
  {
    encode =
      (function
      | Url_changed url ->
          Codec.constructor "Url_changed" [ url_codec.encode url ]
      | Preload url ->
          Codec.constructor "Preload" [ url_codec.encode url ]
      );
    decode =
      (fun json ->
        Result.bind (Codec.constructor_of json) (function
          | "Url_changed", [ url ] ->
              Result.map (fun url -> Url_changed url) (url_codec.decode url)
          | "Preload", [ url ] ->
              Result.map (fun url -> Preload url) (url_codec.decode url)
          | name, _ ->
              Error ("unknown constructor " ^ name)
          )
      );
  }

module Kinds = struct
  type (_, _) state =
    | At : { route : 'r; pattern : string } -> ('r, [ `at ]) state

  type (_, _, _) event =
    | Url_changed : Url.t -> ('r, 'from, Machine.chosen) event
    | Preload : Url.t -> ('r, 'from, Machine.chosen) event

  type 'params any = Any : ('params, _) state -> 'params any

  type 'params sent =
    | Sent : ('params, 'from) state * ('params, 'from, _) event -> 'params sent

  let kinds : (string, [ `at ] Kind.t) Hashtbl.t = Hashtbl.create 16

  let kind : type r kind. (r, kind) state -> kind Kind.t =
   fun (At { pattern; _ }) ->
    match Hashtbl.find_opt kinds pattern with
    | Some kind ->
        kind
    | None ->
        let kind = Kind.make pattern in
        Hashtbl.replace kinds pattern kind;
        kind
end

type 'r snapshot = 'r Kinds.any

let current (Kinds.Any (Kinds.At { route; _ })) = route

let typed : event -> ('r, 'from, Machine.chosen) Kinds.event = function
  | Url_changed url ->
      Kinds.Url_changed url
  | Preload url ->
      Kinds.Preload url

let plain : type r from to_. (r, from, to_) Kinds.event -> event = function
  | Kinds.Url_changed url ->
      Url_changed url
  | Kinds.Preload url ->
      Preload url

let at routes route = Kinds.At { route; pattern = name routes route }

let state_codec routes : 'r snapshot Codec.t =
  {
    encode = (fun state -> url_codec.encode (print routes (current state)));
    decode =
      (fun json ->
        Result.bind (url_codec.decode json) (fun url ->
            Result.map
              (fun route -> Kinds.Any (at routes route))
              (parse routes url)
        )
      );
  }

type made = {
  made : 'r. 'r routes -> (unit, 'r snapshot, event) Machine.t -> unit;
}

let on_make = ref { made = (fun _ _ -> ()) }

let event_name = function
  | Url_changed _ ->
      "url changed"
  | Preload _ ->
      "preload"

let make (type r) (routes : r routes) ?(guard = fun ~from:_ ~target:_ -> Allow)
    ?(exit = fun _ -> ([] : event Action.t list)) ?title
    ?(chunks = fun _ -> ([] : Chunk.any list)) ~render =
  let exit (Kinds.Any (Kinds.At { route; _ } as state) : r snapshot) :
      r Kinds.sent Action.t list =
    List.map
      (Action.map (fun event -> Kinds.Sent (state, typed event)))
      (exit route)
  in
  let titled route (actions : r Kinds.sent Action.t list) =
    match title with
    | Some title ->
        Action.Set_title (title route) :: actions
    | None ->
        actions
  in
  let move ?(actions = []) from target =
    let actions = titled target actions in
    if routes.reenter target && name routes (current from) = name routes target
    then
      Machine.Choose
        (Go_with
           ( Kinds.Any (at routes target),
             exit from @ (Action.Remount :: actions)
           )
        )
    else
      Machine.Choose (Go_with (Kinds.Any (at routes target), actions))
  in
  let same_url first second =
    Url.to_string (print routes first) = Url.to_string (print routes second)
  in
  let update : type from to_.
      (r, from) Kinds.state ->
      (r, from, to_) Kinds.event ->
      ( r Kinds.any,
        r Kinds.sent,
        (r, from) Kinds.state,
        (r, to_) Kinds.state
      )
      Machine.next =
   fun (Kinds.At { route = current; _ } as state) event ->
    match event with
    | Kinds.Preload url -> (
        match parse routes url with
        | Error _ ->
            Choose (Stay [])
        | Ok target ->
            Choose
              (Stay
                 (List.map
                    (fun request -> Action.Preload request)
                    (routes.preload target)
                 @ List.map
                     (fun chunk -> Action.Load_chunk { chunk; on_ready = None })
                     (chunks target)
                 )
              )
      )
    | Kinds.Url_changed url -> (
        match parse routes url with
        | Error _ ->
            Choose (Stay [ Action.Reload ])
        | Ok target when same_url target current ->
            Choose (Stay [])
        | Ok target -> (
            match guard ~from:(Some current) ~target with
            | Allow ->
                move (Kinds.Any state) target
            | Redirect other ->
                move
                  ~actions:[ Action.Replace (print routes other) ]
                  (Kinds.Any state) other
            | Cancel ->
                Choose (Stay [ Action.Revert_navigation ])
          )
      )
  in
  fun url ->
    let target = parse_exn routes url in
    let init, start =
      match guard ~from:None ~target with
      | Allow | Cancel ->
          (target, [])
      | Redirect other ->
          (other, [ Action.Replace (print routes other) ])
    in
    let machine =
      Machine.receive
        ~message:(fun (Kinds.Sent (_, event)) -> plain event)
        ~event:(fun (Kinds.Any state) message ->
          Kinds.Sent (state, typed message)
        )
        ~event_name
        (Machine.make_generic
           (module Kinds)
           ~id:"router" ~init:(at routes init) ~exit ~start:(titled init start)
           update
        )
    in
    !on_make.made routes machine;
    Component.make machine (fun state -> render (current state))
