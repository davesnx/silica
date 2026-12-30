type component = Component : ('p, 's, 'e) Component.t -> component
type child = { component : component; children : child list }

let child ?(children = []) component =
  { component = Component component; children }

type page = {
  runs : component option;
  node : Router.event Node.t;
  children : child list;
}

let page_with_props ?(children = []) component props =
  {
    runs = Some (Component component);
    node = Node.component_with_props ~props component;
    children;
  }

let page ?children component = page_with_props ?children component ()
let static ?(children = []) node = { runs = None; node; children }

type 'r t = {
  routes : 'r Router.routes;
  pages : 'r -> page;
  root : Url.t -> (unit, 'r, Router.event) Component.t;
}

let make routes ?guard ?exit ?title ?chunks pages =
  {
    routes;
    pages;
    root =
      Router.make routes ?guard ?exit ?title ?chunks ~render:(fun route ->
          (pages route).node
      );
  }

let routes t = t.routes
let page_of t route = t.pages route
let root t = t.root
let node page = page.node
let page_component page = page.runs
let page_children (page : page) = page.children
let child_component child = child.component
let child_children (child : child) = child.children
