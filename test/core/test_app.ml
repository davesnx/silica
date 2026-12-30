open Silica
open Silica_test_support

type route = Home | Item of int | Locked | Not_found of string

let routes =
  Router.routes
    ~not_found:(function Not_found _ -> true | _ -> false)
    [
      Router.route Route.root
        (fun () -> Home)
        (function Home -> Some () | _ -> None);
      Router.route
        Route.(s "item" / int)
        (fun id -> Item id)
        (function Item id -> Some id | _ -> None);
      Router.route
        Route.(s "locked")
        (fun () -> Locked)
        (function Locked -> Some () | _ -> None);
      Router.route Route.rest
        (fun path -> Not_found path)
        (function Not_found path -> Some path | _ -> None);
    ]

let u s = Url.of_string s
let strings = Alcotest.(list string)

let named name children =
  let machine =
    Machine.make ~id:name ~init:()
      ~name:(fun () -> name)
      ~entry:(fun () -> [ Action.Set_title name ])
      (fun () () -> Machine.Ignore)
  in
  let view () : unit Node.t =
    Node.element "div" [] (Node.text name :: children)
  in
  Component.make machine view

let icon = named "icon" []
let badge = named "badge" [ Component.node icon ]
let home = named "home" [ Component.node badge ]

let item =
  let machine =
    Machine.make_with_props ~id:"item" ~init:()
      ~name:(fun () -> "item")
      (fun _ () () -> Machine.Ignore)
  in
  let view id () : unit Node.t = Node.text (Printf.sprintf "item %d" id) in
  Component.make_with_props machine view

let locked : Router.event Node.t =
  Node.element "p" [] [ Node.text "locked"; Component.node badge ]

let nothing path : Router.event Node.t = Node.text ("nothing at " ^ path)

let render = function
  | Home ->
      Component.node home
  | Item id ->
      Component.node_with_props ~props:id item
  | Locked ->
      locked
  | Not_found path ->
      nothing path

let pages = function
  | Home ->
      App.page ~children:[ App.child ~children:[ App.child icon ] badge ] home
  | Item id ->
      App.page_with_props item id
  | Locked ->
      App.static ~children:[ App.child badge ] locked
  | Not_found path ->
      App.static (nothing path)

let app = App.make routes pages
let urls = [ "/"; "/item/7"; "/locked"; "/nowhere" ]

let has html needle =
  let n = String.length needle and h = String.length html in
  let rec go i = i + n <= h && (String.sub html i n = needle || go (i + 1)) in
  if not (go 0) then Alcotest.failf "%S not in %s" needle html

let same (App.Component a) (b : (_, _, _) Component.t) =
  match
    Type.Id.provably_equal
      (Machine.type_id a.machine)
      (Machine.type_id b.machine)
  with
  | Some _ ->
      true
  | None ->
      false

let test_root_at_each_url () =
  List.iter
    (fun url ->
      let by_router = Sim.mount (Router.make routes ~render (u url)) in
      let by_app = Sim.mount (App.root app (u url)) in
      Alcotest.(check string) url (Sim.html by_router) (Sim.html by_app);
      Alcotest.check strings (url ^ " actions") (Sim.log by_router)
        (Sim.log by_app)
    )
    urls;
  let html url = Sim.html (Sim.mount (App.root app (u url))) in
  has (html "/") "badge";
  has (html "/") "icon";
  has (html "/item/7") "item 7";
  has (html "/locked") "locked";
  has (html "/nowhere") "nothing at /nowhere"

let test_root_after_navigation () =
  let by_router = Sim.mount (Router.make routes ~render (u "/")) in
  let by_app = Sim.mount (App.root app (u "/")) in
  List.iter
    (fun url ->
      Sim.send by_router (Router.Url_changed (u url));
      Sim.send by_app (Router.Url_changed (u url));
      Alcotest.(check string) url (Sim.html by_router) (Sim.html by_app)
    )
    (urls @ [ "/item/8"; "/" ]);
  Alcotest.check strings "actions" (Sim.log by_router) (Sim.log by_app)

let test_reading () =
  Alcotest.(check bool) "routes" true (App.routes app == routes);
  let page = App.page_of app Home in
  Alcotest.(check bool)
    "the page runs its component" true
    ( match App.page_component page with
    | Some component ->
        same component home && not (same component badge)
    | None ->
        false
    );
  match App.page_children page with
  | [ child ] -> (
      Alcotest.(check bool)
        "the child of the page" true
        (same (App.child_component child) badge);
      match App.child_children child with
      | [ grandchild ] ->
          Alcotest.(check bool)
            "the child of the child" true
            (same (App.child_component grandchild) icon);
          Alcotest.(check int)
            "no children by default" 0
            (List.length (App.child_children grandchild))
      | children ->
          Alcotest.failf "expected one child of the child, got %d"
            (List.length children)
    )
  | children ->
      Alcotest.failf "expected one child of the page, got %d"
        (List.length children)

let test_page_with_props () =
  let page = App.page_of app (Item 7) in
  Alcotest.(check bool)
    "the page runs its component" true
    ( match App.page_component page with
    | Some component ->
        same component item
    | None ->
        false
    );
  Alcotest.(check int)
    "no children by default" 0
    (List.length (App.page_children page));
  ( match App.node page with
  | Node.Component { component; props; _ } -> (
      match
        Type.Id.provably_equal
          (Machine.type_id component.machine)
          (Machine.type_id item.machine)
      with
      | Some Type.Equal ->
          Alcotest.(check int) "the props of the node" 7 props
      | None ->
          Alcotest.fail "the node renders another component"
    )
  | _ ->
      Alcotest.fail "expected a component node"
  );
  has (Sim.html (Sim.mount (App.root app (u "/item/7")))) "item 7"

let test_static () =
  let page = App.page_of app Locked in
  Alcotest.(check bool)
    "a static page runs no component" true
    (Option.is_none (App.page_component page));
  Alcotest.(check bool)
    "the children of a static page" true
    ( match App.page_children page with
    | [ child ] ->
        same (App.child_component child) badge
    | _ ->
        false
    );
  Alcotest.(check string)
    "the nodes of a static page" "nothing at /x"
    (Render.to_string (App.node (App.page_of app (Not_found "/x"))))

let chunk = Chunk.ready ()

let guard ~from ~target =
  match (from, target) with
  | Some _, Locked ->
      Router.Cancel
  | _ ->
      Router.Allow

let exit route =
  [ Action.Focus (Ref.make ("left " ^ Router.name routes route)) ]
let title route = "title of " ^ Router.name routes route
let chunks = function Item _ -> [ Chunk.Any chunk ] | _ -> []

let visit root =
  let sim = Sim.mount (root (u "/")) in
  Sim.send sim (Router.Url_changed (u "/locked"));
  Sim.send sim (Router.Url_changed (u "/item/3"));
  Sim.send sim (Router.Preload (u "/item/4"));
  Sim.log sim

let test_options () =
  let by_router =
    visit (Router.make routes ~guard ~exit ~title ~chunks ~render)
  in
  let by_app =
    visit (App.root (App.make routes ~guard ~exit ~title ~chunks pages))
  in
  Alcotest.check strings "the same actions as the router" by_router by_app;
  List.iter
    (fun line -> Alcotest.(check bool) line true (List.mem line by_app))
    [
      "title title of /";
      "revert";
      "focus left /";
      "title title of /item/:int";
      "load chunk";
    ]

let () =
  let t n f = Alcotest.test_case n `Quick f in
  Alcotest.run "silica app"
    [
      ( "app",
        [
          t "root at each url" test_root_at_each_url;
          t "root after navigation" test_root_after_navigation;
          t "reading an app" test_reading;
          t "page with props" test_page_with_props;
          t "static page" test_static;
          t "guard, exit, title and chunks" test_options;
        ]
      );
    ]
