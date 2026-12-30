open Silica

type segment = Index of int | Key of string

type running = {
  instance : string;
  listed : int;
  world : int;
  final_sent : bool;
}

type 'n joint = { root : 'n; running : running list }

type ('p, 's, 'e) runs = {
  options : ('p, 's, 'e) Check_model.listed;
  host : 'e Check_model.host;
  recorder : Check_model.recorder;
  worlds : ('p, 's, 'e) Check_model.world Check_model.table;
}

type ('p, 's, 'e) contracted = {
  contract : ('p, 's, 'e) Check_contract.t;
  points : 'p Check_contract.point Check_model.table;
}

type ('p, 's, 'e) behaviour =
  | Runs of ('p, 's, 'e) runs
  | Assumed of ('p, 's, 'e) contracted

type ('p, 's, 'e) runtime = {
  index : int;
  machine : ('p, 's, 'e) Machine.t;
  witness : ('p * 's * 'e) Type.Id.t;
  max_instances : int;
  behaviour : ('p, 's, 'e) behaviour;
  mutable drawn : int;
}

type packed = Runtime : ('p, 's, 'e) runtime -> packed

type 'ev binding =
  | Binding : {
      runtime : ('p, 's, 'e) runtime;
      output : 'e -> 's -> 'ev list;
      on_final : 's -> 'ev list;
      subtree : 'ev Node.t;
    }
      -> 'ev binding

type ('ev, 'e) resolution = {
  view : 'ev Node.t;
  own : 'e Node.t;
  running : running list;
  bindings : (string * 'ev binding) list;
}

type ('s, 'ev, 'e) effects = {
  mutable pending : (string option * 'ev) list;
  mutable actions : 'ev Action.host list;
  mutable navigation : 'e Action.host list;
  mutable root_actions : 'e Action.host list;
  mutable remounts : string list;
  mutable delivered : 'ev list;
  mutable log : ('s, 'ev) Check_model.part list option;
}

let effects ?(logged = false) () =
  {
    pending = [];
    actions = [];
    navigation = [];
    remounts = [];
    root_actions = [];
    delivered = [];
    log =
      ( if logged then
          Some []
        else
          None
      );
  }

let logging effects = Option.is_some effects.log
let log effects part = effects.log <- Option.map (List.cons part) effects.log
let logged effects = List.rev (Option.value effects.log ~default:[])

let encoded codec value =
  Result.to_option
    (Result.map (fun (codec : _ Codec.t) -> codec.encode value) codec)

let parent_of instance =
  match String.rindex_opt instance '/' with
  | Some slash ->
      String.sub instance 0 slash
  | None ->
      ""

let rec restrict_attr : type a b.
    (a -> b option) -> a Node.attr -> b Node.attr option =
 fun keep attr ->
  let event make value = Option.map make (keep value) in
  let handler (handler : (_, a) Node.handler) : (_, b) Node.handler =
    {
      handler with
      run = (fun payload -> Option.bind (handler.run payload) keep);
    }
  in
  match attr with
  | Node.String (name, value) ->
      Some (Node.String (name, value))
  | Node.Bool (name, value) ->
      Some (Node.Bool (name, value))
  | Node.Ref reference ->
      Some (Node.Ref reference)
  | Node.On_press value ->
      event (fun value -> Node.On_press value) value
  | Node.On_double_press value ->
      event (fun value -> Node.On_double_press value) value
  | Node.On_submit value ->
      event (fun value -> Node.On_submit value) value
  | Node.On_focus value ->
      event (fun value -> Node.On_focus value) value
  | Node.On_blur value ->
      event (fun value -> Node.On_blur value) value
  | Node.On_input input -> (
      match keep (input "") with
      | Some _ ->
          Some
            (Node.On_input
               (fun text ->
                 match keep (input text) with
                 | Some value ->
                     value
                 | None ->
                     invalid_arg
                       "Check_tree: an input handler changed its owner"
               )
            )
      | None ->
          None
    )
  | Node.On_key_down key ->
      Some (Node.On_key_down (handler key))
  | Node.On_key_up key ->
      Some (Node.On_key_up (handler key))
  | Node.On_pointer_enter pointer ->
      Some (Node.On_pointer_enter (handler pointer))
  | Node.On_pointer_leave pointer ->
      Some (Node.On_pointer_leave (handler pointer))
  | Node.On_reset ->
      Some Node.On_reset
  | Node.Rated (rate, inner) ->
      Option.map
        (fun inner -> Node.Rated (rate, inner))
        (restrict_attr keep inner)

let rec restrict : type a b. (a -> b option) -> a Node.t -> b Node.t =
 fun keep node ->
  match Node.view node with
  | Node.Text text ->
      Node.text text
  | Node.Element (tag, attrs, children) ->
      Node.element tag
        (List.filter_map (restrict_attr keep) attrs)
        (List.map (restrict keep) children)
  | Node.List children ->
      Node.list (List.map (restrict keep) children)
  | Node.Keyed (key, child) ->
      Node.keyed key (restrict keep child)
  | Node.Portal (target, children) ->
      Node.portal ?target (List.map (restrict keep) children)
  | Node.Boundary { fallback; body } ->
      Node.boundary
        ~fallback:(fun error ~reset:_ ->
          restrict keep (fallback error ~reset:Node.On_reset)
        )
        (restrict keep body)
  | Node.Component child ->
      Node.component_with_props ?key:child.key ~props:child.props
        ~output:(fun event snapshot ->
          List.filter_map keep (child.output event snapshot)
        )
        ~on_final:(fun snapshot ->
          List.filter_map keep (child.on_final snapshot)
        )
        child.component
  | Node.Chunk (Node.Chunk_view { chunk; loading; render }) ->
      Node.chunk chunk ~loading:(restrict keep loading) (fun value ->
          restrict keep (render value)
      )

let strip node = restrict (fun _ -> None) node

let percent_encode key =
  let buffer = Buffer.create (String.length key) in
  String.iter
    (function
      | ('%' | '/' | ':' | '#' | '.') as character ->
          Buffer.add_string buffer
            (Printf.sprintf "%%%02X" (Char.code character))
      | character ->
          Buffer.add_char buffer character
      )
    key;
  Buffer.contents buffer

let segment_name = function
  | Index index ->
      string_of_int index
  | Key key ->
      "#" ^ percent_encode key

let instance_name ~owner slot machine =
  owner ^ "/"
  ^ String.concat "." (List.rev_map segment_name slot)
  ^ ":" ^ machine

let descends ~from instance =
  let prefix = from ^ "/" in
  String.length instance > String.length prefix
  && String.sub instance 0 (String.length prefix) = prefix

type expansion = {
  expand :
    'p 's 'e.
    instance:string -> ('p, 's, 'e) Component.t -> 'p -> 'e Node.t option;
}

let expand expansion ~owner node =
  let rec walk : type x. owner:string -> x Node.t -> segment list -> x Node.t =
   fun ~owner node path ->
    let walk_all children =
      List.mapi
        (fun index child -> walk ~owner child (Index index :: path))
        children
    in
    match Node.view node with
    | Node.Text _ ->
        node
    | Node.Element (tag, attrs, children) ->
        Node.element tag attrs (walk_all children)
    | Node.List children ->
        Node.list (walk_all children)
    | Node.Keyed (key, child) ->
        Node.keyed key (walk ~owner child (Key key :: path))
    | Node.Chunk (Node.Chunk_view { chunk; loading; render }) -> (
        match Chunk.get chunk with
        | Some value ->
            walk ~owner (render value) (Index 0 :: path)
        | None ->
            walk ~owner loading (Index 1 :: path)
      )
    | Node.Portal (target, children) ->
        Node.portal ?target (walk_all children)
    | Node.Boundary { fallback; body } ->
        Node.boundary ~fallback (walk ~owner body (Index 0 :: path))
    | Node.Component child -> (
        let slot =
          match (child.key, path) with
          | Some key, _ :: parent ->
              Key key :: parent
          | Some key, [] ->
              [ Key key ]
          | None, _ ->
              path
        in
        let instance =
          instance_name ~owner slot (Machine.id child.component.machine)
        in
        match expansion.expand ~instance child.component child.props with
        | None ->
            node
        | Some view -> (
            let resolved =
              restrict (fun _ -> None) (walk ~owner:instance view [])
            in
            match child.key with
            | Some key ->
                Node.keyed key resolved
            | None ->
                resolved
          )
      )
  in
  walk ~owner node []

let typed_event : type p s e.
    (p, s, e) runtime -> Check_model.child_event -> e option =
 fun runtime (Child_event { witness; event; _ }) ->
  match Type.Id.provably_equal witness runtime.witness with
  | Some Type.Equal ->
      Some event
  | None ->
      None

let in_child ~instance ~machine ~state (finding : Check_rules.finding) =
  let message, hint = Check_rules.render finding ~state in
  {
    finding with
    custom =
      Some
        ( Printf.sprintf "In the child %s at instance %s: %s" machine instance
            message,
          hint
        );
    values = [];
  }

let joint (type n s ev e)
    ~(own_actions : (ev Action.host list -> e Action.host list) ref) ~keys
    ~texts ~arrivals ~(own : e -> ev) ~(own_of : ev -> e option)
    ~(into : Check_model.child_event -> ev)
    ~(out_of : ev -> Check_model.child_event option)
    ?(link : (string -> ev) option) ~(children : Check_model.child list)
    (model : (n, s, ev, e) Check_model.model) :
    (n joint, s, ev, ev) Check_model.model =
  let all_texts =
    texts
    @ List.concat_map
        (function
          | Check_model.Child listed ->
              listed.texts
          | Check_model.Assumed _ ->
              []
          )
        children
  in
  let runtimes =
    Array.of_list
      (List.mapi
         (fun index child ->
           match child with
           | Check_model.Child listed ->
               let machine = listed.component.machine in
               Runtime
                 {
                   index;
                   machine;
                   witness = Machine.type_id machine;
                   max_instances = listed.max_instances;
                   behaviour =
                     Runs
                       {
                         options = listed;
                         host =
                           Check_model.host ~samples:listed.samples ~arrivals;
                         recorder = Check_model.recorder ();
                         worlds = Check_model.table ();
                       };
                   drawn = 0;
                 }
           | Check_model.Assumed assumed ->
               let machine = assumed.component.machine in
               let contract = assumed.contract in
               ( match
                   List.filter
                     (fun key -> not (List.mem key contract.keys))
                     keys
                 with
               | [] ->
                   ()
               | missing ->
                   raise
                     (Check_model.Invalid_check
                        (Printf.sprintf
                           "the contract of %s comes from the check %s, which \
                            did not press %s; give these ~keys to that check"
                           (Machine.id machine) contract.check
                           (String.concat ", " (List.map Key.to_string missing))
                        )
                     )
               );
               if arrivals > contract.arrivals then
                 raise
                   (Check_model.Invalid_check
                      (Printf.sprintf
                         "the contract of %s comes from the check %s, which \
                          delivered %d arrivals, fewer than the %d of this \
                          check; give ~arrivals:%d to that check"
                         (Machine.id machine) contract.check contract.arrivals
                         arrivals arrivals
                      )
                   );
               Runtime
                 {
                   index;
                   machine;
                   witness = Machine.type_id machine;
                   max_instances = assumed.max_instances;
                   behaviour =
                     Assumed { contract; points = Check_model.table () };
                   drawn = 0;
                 }
         )
         children
      )
  in
  let runtime_of : type p r c. (p, r, c) Machine.t -> (p, r, c) runtime option =
   fun machine ->
    let id = Machine.type_id machine in
    Array.fold_left
      (fun (found : (p, r, c) runtime option) (Runtime runtime) ->
        match found with
        | Some _ ->
            found
        | None -> (
            match Type.Id.provably_equal runtime.witness id with
            | Some Type.Equal ->
                Some runtime
            | None ->
                if Machine.id runtime.machine = Machine.id machine then
                  invalid_arg
                    ("Silica.Instance: two machines with the id \""
                   ^ Machine.id machine
                   ^ "\" in one tree. Make each machine once, at the top \
                      level, and give two machines two ids."
                    );
                None
          )
      )
      None runtimes
  in
  let world_of : type p r c.
      (p, r, c) runs -> running -> (p, r, c) Check_model.world =
   fun runs entry -> Dynarray.get runs.worlds.values entry.world
  in
  let point_of : type p r c.
      (p, r, c) contracted -> running -> p Check_contract.point =
   fun contracted entry -> Dynarray.get contracted.points.values entry.world
  in
  let lift_child : type p r c. (p, r, c) runtime -> string -> c -> ev =
   fun runtime instance event ->
    into
      (Child_event
         {
           instance;
           machine = Machine.id runtime.machine;
           witness = runtime.witness;
           event;
         }
      )
  in
  let remounts actions =
    List.exists
      (function Action.Run Action.Remount -> true | _ -> false)
      actions
  in
  let emit_child : type p r c.
      (s, ev, e) effects ->
      (p, r, c) runtime ->
      string ->
      c Action.host list ->
      unit =
   fun effects runtime instance actions ->
    effects.actions <-
      List.rev_append
        (List.map (Action.map_host (lift_child runtime instance)) actions)
        effects.actions;
    effects.navigation <-
      List.rev_append (Check_contract.navigation_of actions) effects.navigation;
    if remounts actions then effects.remounts <- instance :: effects.remounts
  in
  let emit_root effects actions =
    effects.actions <-
      List.rev_append (List.map (Action.map_host own) actions) effects.actions;
    effects.root_actions <- List.rev_append actions effects.root_actions;
    if remounts actions then
      effects.remounts <- model.machine :: effects.remounts
  in
  let child_part : type p r c.
      (p, r, c) runtime ->
      string ->
      Check_model.kind ->
      from:string ->
      target:string ->
      props:p ->
      snapshot:r option ->
      Machine.how ->
      c option ->
      c Action.host list ->
      (s, ev) Check_model.part =
   fun runtime instance kind ~from ~target ~props ~snapshot how event actions ->
    let machine = runtime.machine in
    {
      Check_model.instance;
      machine = Machine.id machine;
      from;
      target;
      how;
      kind;
      event = Option.map (lift_child runtime instance) event;
      root = None;
      props =
        ( match kind with
        | Check_model.Start | Check_model.New_props ->
            encoded (Machine.props_codec machine) props
        | Check_model.Own | Check_model.Reaction _ | Check_model.End ->
            None
        );
      snapshot = Option.bind snapshot (encoded (Machine.state_codec machine));
      actions = List.map Transition.describe actions;
    }
  in
  let world_part : type p r c.
      (p, r, c) runtime ->
      string ->
      Check_model.kind ->
      from:r option ->
      (p, r, c) Check_model.world ->
      Machine.how ->
      c option ->
      c Action.host list ->
      (s, ev) Check_model.part =
   fun runtime instance kind ~from world how event actions ->
    let name = Machine.name runtime.machine in
    child_part runtime instance kind
      ~from:(match from with Some from -> name from | None -> "")
      ~target:(name world.s) ~props:world.props ~snapshot:(Some world.s) how
      event actions
  in
  let contract_part : type p r c.
      (p, r, c) runtime ->
      (p, r, c) Check_contract.t ->
      string ->
      Check_model.kind ->
      from:p Check_contract.point option ->
      next:int ->
      r ->
      Machine.how ->
      c option ->
      c Action.host list ->
      (s, ev) Check_model.part =
   fun runtime contract instance kind ~from ~next target how event actions ->
    child_part runtime instance kind
      ~from:
        ( match from with
        | Some point ->
            Check_contract.name_of contract point
        | None ->
            ""
        )
      ~target:contract.states.(next).name ~props:contract.states.(next).props
      ~snapshot:(Some target) how event actions
  in
  let root_part kind ~from root how event actions : (s, ev) Check_model.part =
    {
      instance = model.machine;
      machine = model.machine;
      from = (match from with Some from -> model.name from | None -> "");
      target = model.name root;
      how;
      kind;
      event;
      root = Some (model.snapshot root);
      props = None;
      snapshot = None;
      actions = List.map Transition.describe actions;
    }
  in
  let end_child : type p r c.
      (s, ev, e) effects -> (p, r, c) runtime -> running -> unit =
   fun effects runtime entry ->
    match runtime.behaviour with
    | Runs runs ->
        let world = world_of runs entry in
        let actions =
          Machine.exit_with_props runtime.machine world.props world.s
        in
        emit_child effects runtime entry.instance actions;
        if logging effects then
          log effects
            (world_part runtime entry.instance Check_model.End
               ~from:(Some world.s) world Machine.Kept None actions
            )
    | Assumed contracted -> (
        match point_of contracted entry with
        | Check_contract.At index ->
            let state = contracted.contract.states.(index) in
            emit_child effects runtime entry.instance state.exit;
            if logging effects then
              log effects
                (child_part runtime entry.instance Check_model.End
                   ~from:state.name ~target:state.name ~props:state.props
                   ~snapshot:None Machine.Kept None state.exit
                )
        | Check_contract.Stuck _ ->
            ()
      )
  in
  let queue effects ~sender events =
    effects.pending <-
      effects.pending @ List.map (fun event -> (sender, event)) events
  in
  let resolve (effects : (s, ev, e) effects) ~order (node : n joint) :
      (ev, e) resolution =
    let rank instance =
      ( Option.value ~default:max_int
          (List.find_index (String.equal instance) order),
        instance
      )
    in
    let removed =
      List.filter
        (fun entry ->
          List.exists
            (fun from -> descends ~from entry.instance)
            effects.remounts
        )
        node.running
    in
    effects.remounts <- [];
    let start =
      List.filter (fun entry -> not (List.memq entry removed)) node.running
    in
    let count = Array.length runtimes in
    let pass old =
      let claimed = ref [] in
      let seen = ref [] in
      let bindings = ref [] in
      let frozen = Array.make count 0 in
      let running index =
        List.length (List.filter (fun entry -> entry.listed = index) !claimed)
      in
      let finish owner =
        let unclaimed (entry : running) =
          not
            (List.exists
               (fun (taken : running) -> taken.instance = entry.instance)
               !claimed
            )
        in
        let rec ended owner =
          List.concat_map
            (fun (entry : running) -> ended entry.instance @ [ entry ])
            (List.sort
               (fun (first : running) (second : running) ->
                 compare (rank first.instance) (rank second.instance)
               )
               (List.filter
                  (fun (entry : running) ->
                    parent_of entry.instance = owner && unclaimed entry
                  )
                  old
               )
            )
        in
        List.iter
          (fun (entry : running) ->
            let (Runtime runtime) = runtimes.(entry.listed) in
            end_child effects runtime entry
          )
          (ended owner)
      in
      let rec walk : type x.
          lift:(x -> ev) ->
          owner:string ->
          frozen:bool ->
          x Node.t ->
          segment list ->
          ev Node.t =
       fun ~lift ~owner ~frozen:inert node path ->
        let walk_all children =
          List.mapi
            (fun index child ->
              walk ~lift ~owner ~frozen:inert child (Index index :: path)
            )
            children
        in
        match Node.view node with
        | Node.Text text ->
            Node.text text
        | Node.Element (tag, attrs, children) ->
            Node.element tag
              (List.map (Node.map_attr lift) attrs)
              (walk_all children)
        | Node.List children ->
            Node.list (walk_all children)
        | Node.Keyed (key, child) ->
            Node.keyed key
              (walk ~lift ~owner ~frozen:inert child (Key key :: path))
        | Node.Chunk (Node.Chunk_view { chunk; loading; render }) -> (
            match Chunk.get chunk with
            | Some value ->
                walk ~lift ~owner ~frozen:inert (render value) (Index 0 :: path)
            | None ->
                walk ~lift ~owner ~frozen:inert loading (Index 1 :: path)
          )
        | Node.Portal (target, children) ->
            Node.portal ?target (walk_all children)
        | Node.Boundary { fallback; body } ->
            Node.boundary
              ~fallback:(fun error ~reset:_ ->
                Node.map lift (fallback error ~reset:Node.On_reset)
              )
              (walk ~lift ~owner ~frozen:inert body (Index 0 :: path))
        | Node.Component child ->
            place ~lift ~owner ~frozen:inert node child path
      and place : type x p r c.
          lift:(x -> ev) ->
          owner:string ->
          frozen:bool ->
          x Node.t ->
          (p, r, c, x) Node.child ->
          segment list ->
          ev Node.t =
       fun ~lift ~owner ~frozen:inert node child path ->
        let slot =
          match (child.key, path) with
          | Some key, _ :: parent ->
              Key key :: parent
          | Some key, [] ->
              [ Key key ]
          | None, _ ->
              path
        in
        let machine = child.component.machine in
        let instance = instance_name ~owner slot (Machine.id machine) in
        if List.mem instance !seen then
          invalid_arg
            "Silica.Instance: two components have the same position and key";
        seen := instance :: !seen;
        let keyed resolved =
          match child.key with
          | Some key ->
              Node.keyed key resolved
          | None ->
              resolved
        in
        match
          if inert then
            None
          else
            runtime_of machine
        with
        | None ->
            Node.map lift node
        | Some runtime ->
            let existing =
              List.find_opt
                (fun entry ->
                  entry.instance = instance && entry.listed = runtime.index
                )
                old
            in
            let waiting =
              List.length
                (List.filter
                   (fun entry ->
                     entry.listed = runtime.index
                     && (not
                           (List.exists
                              (fun (taken : running) ->
                                taken.instance = entry.instance
                              )
                              !claimed
                           )
                        )
                     && entry.instance <> instance
                   )
                   old
                )
            in
            let room =
              runtime.max_instances - running runtime.index - waiting
            in
            if existing = None && room <= 0 then (
              frozen.(runtime.index) <- frozen.(runtime.index) + 1;
              match runtime.behaviour with
              | Runs _ ->
                  let snapshot, _ =
                    Machine.start_with_props machine child.props
                  in
                  keyed
                    (walk
                       ~lift:(lift_child runtime instance)
                       ~owner:instance ~frozen:true
                       (child.component.view child.props snapshot)
                       []
                    )
              | Assumed _ ->
                  Node.list []
            ) else
              let send_final final_sent snapshot =
                if (not final_sent) && Machine.is_final machine snapshot then (
                  queue effects ~sender:(Some instance)
                    (List.map lift (child.on_final snapshot));
                  true
                ) else
                  final_sent
              in
              let claim world final_sent =
                claimed :=
                  { instance; listed = runtime.index; world; final_sent }
                  :: !claimed
              in
              let subtree, placed =
                match runtime.behaviour with
                | Runs runs ->
                    let world, final_sent =
                      match existing with
                      | Some entry ->
                          let world = world_of runs entry in
                          if world.props <> child.props then (
                            let snapshot, actions, how =
                              Check_model.change_props runs.recorder machine
                                world child.props
                            in
                            emit_child effects runtime instance actions;
                            let changed =
                              List.fold_left
                                (Check_model.host_action runs.host)
                                { world with s = snapshot; props = child.props }
                                actions
                            in
                            if logging effects then
                              log effects
                                (world_part runtime instance
                                   Check_model.New_props ~from:(Some world.s)
                                   changed how None actions
                                );
                            (changed, entry.final_sent)
                          ) else
                            (world, entry.final_sent)
                      | None ->
                          let snapshot, actions =
                            Machine.start_with_props machine child.props
                          in
                          Check_model.started runs.recorder machine snapshot;
                          Check_model.see runs.recorder machine child.props
                            snapshot;
                          emit_child effects runtime instance actions;
                          let started =
                            List.fold_left
                              (Check_model.host_action runs.host)
                              (Check_model.empty_world child.props snapshot)
                              actions
                          in
                          if logging effects then
                            log effects
                              (world_part runtime instance Check_model.Start
                                 ~from:None started Machine.Kept None actions
                              );
                          (started, false)
                    in
                    claim
                      (Check_model.intern runs.worlds world)
                      (send_final final_sent world.s);
                    let subtree =
                      walk
                        ~lift:(lift_child runtime instance)
                        ~owner:instance ~frozen:false
                        (child.component.view world.props world.s)
                        []
                    in
                    (subtree, keyed subtree)
                | Assumed contracted ->
                    let contract = contracted.contract in
                    let point, final_sent, entered =
                      match existing with
                      | Some entry ->
                          let point = point_of contracted entry in
                          if
                            Check_contract.props_of contract point
                            <> child.props
                          then
                            let next, change =
                              Check_contract.new_props contract point
                                child.props
                            in
                            ( next,
                              entry.final_sent,
                              Option.map
                                (fun (change : (_, _) Check_contract.change) ->
                                  emit_child effects runtime instance
                                    change.navigation;
                                  if logging effects then
                                    log effects
                                      (contract_part runtime contract instance
                                         Check_model.New_props
                                         ~from:(Some point) ~next:change.next
                                         change.target change.how None
                                         change.navigation
                                      );
                                  change.target
                                )
                                change
                            )
                          else
                            (point, entry.final_sent, None)
                      | None -> (
                          match Check_contract.start contract child.props with
                          | Some start ->
                              emit_child effects runtime instance
                                start.navigation;
                              if logging effects then
                                log effects
                                  (contract_part runtime contract instance
                                     Check_model.Start ~from:None
                                     ~next:start.state start.snapshot
                                     Machine.Kept None start.navigation
                                  );
                              ( Check_contract.At start.state,
                                false,
                                Some start.snapshot
                              )
                          | None ->
                              ( Check_contract.stuck_at_start contract
                                  child.props,
                                false,
                                None
                              )
                        )
                    in
                    claim
                      (Check_model.intern contracted.points point)
                      ( match entered with
                      | Some snapshot ->
                          send_final final_sent snapshot
                      | None ->
                          final_sent
                      );
                    let subtree = Node.list [] in
                    (subtree, subtree)
              in
              finish instance;
              bindings :=
                ( instance,
                  Binding
                    {
                      runtime;
                      output =
                        (fun event snapshot ->
                          List.map lift (child.output event snapshot)
                        );
                      on_final =
                        (fun snapshot -> List.map lift (child.on_final snapshot));
                      subtree;
                    }
                )
                :: !bindings;
              placed
      in
      let own_view = model.view node.root in
      let view =
        walk ~lift:own ~owner:model.machine ~frozen:false own_view []
      in
      finish model.machine;
      (own_view, view, List.rev !claimed, !bindings, frozen)
    in
    let rec settle old round =
      let own, view, claimed, bindings, frozen = pass old in
      let retry =
        Array.exists
          (fun (Runtime runtime) ->
            frozen.(runtime.index) > 0
            && List.length
                 (List.filter
                    (fun (entry : running) -> entry.listed = runtime.index)
                    claimed
                 )
               < runtime.max_instances
          )
          runtimes
      in
      if retry && round < count + 2 then
        settle claimed (round + 1)
      else (
        Array.iter
          (fun (Runtime runtime) ->
            runtime.drawn <-
              max runtime.drawn
                (frozen.(runtime.index)
                + List.length
                    (List.filter
                       (fun (entry : running) -> entry.listed = runtime.index)
                       claimed
                    )
                )
          )
          runtimes;
        List.iter
          (fun (entry : running) ->
            if
              not
                (List.exists
                   (fun (taken : running) -> taken.instance = entry.instance)
                   claimed
                )
            then
              let (Runtime runtime) = runtimes.(entry.listed) in
              end_child effects runtime entry
          )
          removed;
        {
          view;
          own;
          running =
            List.sort
              (fun (first : running) (second : running) ->
                String.compare first.instance second.instance
              )
              claimed;
          bindings;
        }
      )
    in
    settle start 0
  in
  let step_child ~label ~kind effects (node : n joint) bindings child_event via
      =
    let (Check_model.Child_event { instance; _ }) = child_event in
    match
      ( List.find_opt
          (fun (entry : running) -> entry.instance = instance)
          node.running,
        List.assoc_opt instance bindings
      )
    with
    | Some entry, Some (Binding binding) -> (
        match typed_event binding.runtime child_event with
        | None ->
            (node, Machine.Unhandled)
        | Some event -> (
            let runtime = binding.runtime in
            let stepped =
              match (runtime.behaviour, via) with
              | Runs runs, _ ->
                  let from = (world_of runs entry).s in
                  let world = Check_model.consume (world_of runs entry) via in
                  let snapshot, actions, how =
                    Check_model.send ?finished:(Check_model.finished via) ~label
                      runs.recorder runtime.machine world event
                  in
                  let world =
                    List.fold_left
                      (Check_model.host_action runs.host)
                      { world with s = snapshot }
                      actions
                  in
                  emit_child effects runtime instance actions;
                  if logging effects then
                    log effects
                      (world_part runtime instance kind ~from:(Some from) world
                         how (Some event) actions
                      );
                  Some (Check_model.intern runs.worlds world, snapshot, how)
              | Assumed contracted, Check_model.By_contract index -> (
                  let contract = contracted.contract in
                  let step = contract.steps.(index) in
                  let point = point_of contracted entry in
                  match point with
                  | Check_contract.At source when source = step.source ->
                      emit_child effects runtime instance step.navigation;
                      if logging effects then
                        log effects
                          (contract_part runtime contract instance kind
                             ~from:(Some point) ~next:step.next step.target
                             step.how (Some event) step.navigation
                          );
                      Some
                        ( Check_model.intern contracted.points
                            (Check_contract.At step.next),
                          step.target,
                          step.how
                        )
                  | Check_contract.At _ | Check_contract.Stuck _ ->
                      None
                )
              | ( Assumed _,
                  ( Check_model.By_view
                  | Check_model.By_typing
                  | Check_model.By_input
                  | Check_model.By_timer _
                  | Check_model.By_answer _
                  | Check_model.By_feed _
                  | Check_model.By_result _ ) ) ->
                  None
            in
            match stepped with
            | None ->
                (node, Machine.Unhandled)
            | Some (world, snapshot, how) ->
                let final_sent =
                  match how with
                  | Machine.Unhandled ->
                      entry.final_sent
                  | Machine.Kept | Machine.Entered ->
                      queue effects ~sender:(Some instance)
                        (binding.output event snapshot);
                      if
                        (not entry.final_sent)
                        && Machine.is_final runtime.machine snapshot
                      then (
                        queue effects ~sender:(Some instance)
                          (binding.on_final snapshot);
                        true
                      ) else
                        entry.final_sent
                in
                let entry = { entry with world; final_sent } in
                ( {
                    node with
                    running =
                      List.map
                        (fun (other : running) ->
                          if other.instance = instance then
                            entry
                          else
                            other
                        )
                        node.running;
                  },
                  how
                )
          )
      )
    | _ ->
        (node, Machine.Unhandled)
  in
  let deliver effects (node : n joint) bindings (sender, event) =
    let kind =
      match sender with
      | Some sender ->
          Check_model.Reaction { sender }
      | None ->
          Check_model.Own
    in
    match out_of event with
    | Some child_event ->
        fst
          (step_child
             ~label:(fun () -> "message")
             ~kind effects node bindings child_event Check_model.By_input
          )
    | None ->
        effects.delivered <- event :: effects.delivered;
        let root, actions, how =
          model.step node.root { event; via = Check_model.By_input }
        in
        emit_root effects actions;
        if logging effects then
          log effects
            (root_part kind ~from:(Some node.root) root how (Some event) actions);
        { node with root }
  in
  let child_block (node : n joint) bindings =
    List.fold_left
      (fun found (entry : running) ->
        match List.assoc_opt entry.instance bindings with
        | Some (Binding { runtime; _ }) -> (
            match runtime.behaviour with
            | Runs runs -> (
                let world = world_of runs entry in
                match
                  Check_model.newest_block
                    (Machine.held_with_props runtime.machine world.props world.s)
                with
                | Some on_attempt ->
                    Some
                      (fun navigation ->
                        lift_child runtime entry.instance (on_attempt navigation)
                      )
                | None ->
                    found
              )
            | Assumed _ ->
                found
          )
        | None ->
            found
      )
      None node.running
  in
  let settle effects (node : n joint) bindings =
    let rec round count node bindings =
      let rec drain node =
        match effects.pending with
        | [] ->
            node
        | pending :: rest ->
            effects.pending <- rest;
            drain (deliver effects node bindings pending)
      in
      let node = drain node in
      let resolution =
        resolve effects ~order:(List.rev_map fst bindings) node
      in
      let node = { node with running = resolution.running } in
      if effects.pending = [] then
        (node, resolution)
      else if count >= 100 then
        failwith
          "Silica.Instance: components keep raising events for each other"
      else
        round (count + 1) node resolution.bindings
    in
    let rec navigate count (node, resolution) =
      match effects.navigation with
      | [] ->
          (node, resolution)
      | navigation ->
          if count > 50 then failwith "navigation loop: actions keep navigating";
          effects.navigation <- [];
          let passed =
            match child_block node resolution.bindings with
            | None ->
                List.rev navigation
            | Some attempt ->
                List.filter
                  (fun action ->
                    match model.tree.attempt_action node.root action with
                    | Some navigation ->
                        queue effects ~sender:None [ attempt navigation ];
                        false
                    | None ->
                        true
                  )
                  (List.rev navigation)
          in
          let root, actions = model.tree.navigate node.root passed in
          emit_root effects actions;
          navigate (count + 1) (round 0 { node with root } resolution.bindings)
    in
    navigate 0 (round 0 node bindings)
  in
  let cache = ref [] in
  let remember node resolution =
    cache :=
      (node, resolution)
      :: (match !cache with first :: _ -> [ first ] | [] -> [])
  in
  let resolved node =
    match List.find_opt (fun (known, _) -> known == node) !cache with
    | Some (_, resolution) ->
        resolution
    | None ->
        let resolution = resolve (effects ()) ~order:[] node in
        remember node resolution;
        resolution
  in
  let roots = Hashtbl.create 1024 in
  let started_actions = ref [] and stepped_actions = ref [] in
  let returned keep effects =
    let actions = List.rev effects.actions in
    let entry = (actions, List.rev effects.root_actions) in
    ( match keep with
    | `Start ->
        started_actions := entry :: !started_actions
    | `Step ->
        stepped_actions :=
          entry :: List.filteri (fun index _ -> index < 15) !stepped_actions
    );
    actions
  in
  (own_actions :=
     fun actions ->
       match
         List.find_opt
           (fun (known, _) -> known == actions)
           (!stepped_actions @ !started_actions)
       with
       | Some (_, root) ->
           root
       | None ->
           if actions = [] then
             []
           else
             invalid_arg "Check_tree: the actions of a step that is not recent"
  );
  let begin_with effects (root, actions) =
    emit_root effects actions;
    if logging effects then
      log effects
        (root_part Check_model.Start ~from:None root Machine.Kept None actions);
    settle effects { root; running = [] } []
  in
  let start () =
    List.map
      (fun started ->
        let effects = effects () in
        let node, resolution = begin_with effects started in
        remember node resolution;
        (node, returned `Start effects)
      )
      (model.start ())
  in
  let start_parts () =
    List.map
      (fun started ->
        let effects = effects ~logged:true () in
        ignore (begin_with effects started);
        logged effects
      )
      (model.start ())
  in
  let entry_of (node : n joint) instance =
    List.find_opt
      (fun (entry : running) -> entry.instance = instance)
      node.running
  in
  let child_moves (node : n joint) (resolution : (ev, e) resolution) view =
    let running instance = List.mem_assoc instance resolution.bindings in
    List.filter_map
      (fun event ->
        match out_of event with
        | Some (Child_event { instance; _ }) when running instance ->
            Some { Check_model.event; via = Check_model.By_view }
        | Some _ | None ->
            None
      )
      (Check_rules.handlers ~keys view)
    @ List.concat_map
        (fun (Runtime runtime) ->
          match runtime.behaviour with
          | Runs runs ->
              let machine = Machine.id runtime.machine in
              List.filter_map
                (fun event ->
                  match out_of event with
                  | Some (Child_event { instance; machine = owner; _ })
                    when owner = machine && running instance ->
                      Some { Check_model.event; via = Check_model.By_typing }
                  | Some _ | None ->
                      None
                )
                (Check_rules.typed ~texts:runs.options.texts view)
          | Assumed _ ->
              []
        )
        (Array.to_list runtimes)
    @ List.concat_map
        (fun (entry : running) ->
          match List.assoc_opt entry.instance resolution.bindings with
          | None ->
              []
          | Some (Binding { runtime; _ }) -> (
              let lift = lift_child runtime entry.instance in
              match runtime.behaviour with
              | Runs runs ->
                  let world = world_of runs entry in
                  List.map
                    (fun event ->
                      {
                        Check_model.event = lift event;
                        via = Check_model.By_input;
                      }
                    )
                    (Check_model.source_events
                       (Machine.held_with_props runtime.machine world.props
                          world.s
                       )
                    @ runs.options.inputs world.s
                    )
                  @ List.map
                      (fun (move : _ Check_model.move) ->
                        { move with event = lift move.event }
                      )
                      (Check_model.resource_moves runs.host world)
              | Assumed contracted -> (
                  match point_of contracted entry with
                  | Check_contract.At index ->
                      List.map
                        (fun step ->
                          {
                            Check_model.event =
                              lift contracted.contract.steps.(step).event;
                            via = Check_model.By_contract step;
                          }
                        )
                        contracted.contract.states.(index).steps
                  | Check_contract.Stuck _ ->
                      []
                )
            )
        )
        node.running
  in
  let contract_links (node : n joint) =
    List.concat_map
      (fun (entry : running) ->
        let (Runtime runtime) = runtimes.(entry.listed) in
        match runtime.behaviour with
        | Runs _ ->
            []
        | Assumed contracted -> (
            match point_of contracted entry with
            | Check_contract.At index ->
                contracted.contract.states.(index).links
            | Check_contract.Stuck _ ->
                []
          )
      )
      node.running
  in
  let enabled node view =
    let resolution = resolved node in
    Hashtbl.replace roots node.root ();
    Check_rules.dedup
      (model.enabled node.root (restrict own_of view)
      @ ( match link with
        | Some link ->
            List.map
              (fun href ->
                { Check_model.event = link href; via = Check_model.By_view }
              )
              (Check_rules.reachable_links view @ contract_links node)
        | None ->
            []
        )
      @ child_moves node resolution view
      )
  in
  let binding_of node instance =
    match
      (entry_of node instance, List.assoc_opt instance (resolved node).bindings)
    with
    | Some entry, Some binding ->
        Some (entry, binding)
    | _ ->
        None
  in
  let cause node view (move : ev Check_model.move) =
    match out_of move.event with
    | Some (Child_event { instance; machine; _ } as child_event) -> (
        match move.via with
        | Check_model.By_view | Check_model.By_typing ->
            Check_model.view_cause ~keys ~texts:all_texts view move.event
        | Check_model.By_contract _ ->
            Check_model.Contract machine
        | ( Check_model.By_input
          | Check_model.By_timer _
          | Check_model.By_answer _
          | Check_model.By_feed _
          | Check_model.By_result _ ) as via -> (
            match binding_of node instance with
            | Some (entry, Binding { runtime; _ }) -> (
                match (runtime.behaviour, typed_event runtime child_event) with
                | Runs runs, Some event ->
                    Check_model.resource_cause runtime.machine
                      (world_of runs entry) via event
                | Runs _, None | Assumed _, _ ->
                    Check_model.Input
              )
            | None ->
                Check_model.Input
          )
      )
    | None -> (
        match (move.via, own_of move.event) with
        | (Check_model.By_view | Check_model.By_typing), Some _ ->
            Check_model.view_cause ~keys ~texts:all_texts view move.event
        | _ ->
            model.cause node.root (strip view) move
      )
  in
  let answer node (move : ev Check_model.move) =
    match out_of move.event with
    | Some (Child_event { instance; _ } as child_event) -> (
        match binding_of node instance with
        | Some (entry, Binding { runtime; _ }) -> (
            match runtime.behaviour with
            | Runs runs ->
                Option.bind (typed_event runtime child_event) (fun event ->
                    Check_model.answer_json runs.host (world_of runs entry)
                      move.via event
                )
            | Assumed _ ->
                None
          )
        | None ->
            None
      )
    | None ->
        model.answer node.root move
  in
  let run_step effects node (move : ev Check_model.move) =
    let bindings = (resolved node).bindings in
    let node, how =
      match out_of move.event with
      | Some child_event ->
          step_child
            ~label:(fun () ->
              Check_model.cause_label ~answer:(answer node move)
                (cause node (resolved node).view move)
            )
            ~kind:Check_model.Own effects node bindings child_event move.via
      | None -> (
          match
            (model.tree.attempt node.root move.event, child_block node bindings)
          with
          | Some navigation, Some attempt -> (
              match out_of (attempt navigation) with
              | Some child_event ->
                  step_child
                    ~label:(fun () ->
                      Check_model.cause_label ~answer:None
                        (cause node (resolved node).view move)
                    )
                    ~kind:Check_model.Own effects node bindings child_event
                    Check_model.By_input
              | None ->
                  (node, Machine.Unhandled)
            )
          | _ ->
              let root, actions, how = model.step node.root move in
              emit_root effects actions;
              if logging effects then
                log effects
                  (root_part Check_model.Own ~from:(Some node.root) root how
                     (Some move.event) actions
                  );
              ({ node with root }, how)
        )
    in
    let node, resolution = settle effects node bindings in
    remember node resolution;
    (node, how)
  in
  let step node move =
    let effects = effects () in
    let node, how = run_step effects node move in
    (node, returned `Step effects, how)
  in
  let delivered node move =
    let effects = effects () in
    ignore (run_step effects node move);
    List.rev effects.delivered
  in
  let parts node move =
    let effects = effects ~logged:true () in
    ignore (run_step effects node move);
    logged effects
  in
  let states (node : n joint) =
    let bindings = (resolved node).bindings in
    List.filter_map
      (fun (entry : running) ->
        match List.assoc_opt entry.instance bindings with
        | Some (Binding { runtime; _ }) ->
            Some
              {
                Check_model.instance = entry.instance;
                machine = Machine.id runtime.machine;
                state =
                  ( match runtime.behaviour with
                  | Runs runs ->
                      Machine.name runtime.machine (world_of runs entry).s
                  | Assumed contracted ->
                      Check_contract.name_of contracted.contract
                        (point_of contracted entry)
                  );
              }
        | None ->
            None
      )
      node.running
  in
  let owner (node : n joint) =
    let table =
      lazy
        (let resolution = resolved node in
         let rec tag owner (node : ev Node.t) =
           let owner =
             match
               List.find_opt
                 (fun (_, Binding { subtree; _ }) -> subtree == node)
                 resolution.bindings
             with
             | Some (instance, _) ->
                 Some instance
             | None ->
                 owner
           in
           match Node.view node with
           | Node.Element (name, attrs, children) ->
               Node.element name
                 ( match owner with
                 | Some instance ->
                     Node.String ("data-silica-owner", instance) :: attrs
                 | None ->
                     attrs
                 )
                 (List.map (tag owner) children)
           | Node.List children ->
               Node.list (List.map (tag owner) children)
           | Node.Keyed (key, child) ->
               Node.keyed key (tag owner child)
           | Node.Portal (target, children) ->
               Node.portal ?target (List.map (tag owner) children)
           | Node.Boundary { fallback; body } ->
               Node.boundary ~fallback (tag owner body)
           | Node.Text _ | Node.Chunk _ | Node.Component _ ->
               node
         in
         List.filter_map
           (fun element ->
             Option.map
               (fun instance -> (Accessibility.path element, instance))
               (Accessibility.attribute element "data-silica-owner")
           )
           (Accessibility.elements (tag None resolution.view))
        )
    in
    fun path ->
      Option.bind
        (List.assoc_opt path (Lazy.force table))
        (fun instance ->
          List.find_opt
            (fun (running : Check_model.running_state) ->
              running.instance = instance
            )
            (states node)
        )
  in
  let child_rules (node : n joint) _ event =
    let resolution = resolved node in
    List.concat_map
      (fun (entry : running) ->
        match List.assoc_opt entry.instance resolution.bindings with
        | None ->
            []
        | Some (Binding { runtime; subtree; _ }) -> (
            let machine = Machine.id runtime.machine in
            match runtime.behaviour with
            | Runs runs ->
                let world = world_of runs entry in
                let state = Machine.name runtime.machine world.s in
                let mine event =
                  match out_of event with
                  | Some (Child_event { instance; _ } as child_event)
                    when instance = entry.instance ->
                      typed_event runtime child_event
                  | Some _ | None ->
                      None
                in
                List.map
                  (in_child ~instance:entry.instance ~machine ~state)
                  (Check_model.owner_rules runtime.machine world
                  @ runs.options.check ~snapshot:world.s
                      ~view:(restrict mine subtree)
                      ~event:(Option.bind event mine) ~name:state
                  )
            | Assumed contracted -> (
                match point_of contracted entry with
                | Check_contract.At _ ->
                    []
                | Check_contract.Stuck { name; reason; _ } ->
                    [
                      in_child ~instance:entry.instance ~machine ~state:name
                        (Check_rules.finding "contract-props"
                           ~values:[ ("machine", machine); ("reason", reason) ]
                        );
                    ]
              )
          )
      )
      node.running
  in
  let event_name event =
    match out_of event with
    | Some (Child_event { witness; event; _ }) ->
        Array.fold_left
          (fun name (Runtime runtime) ->
            match name with
            | Some _ ->
                name
            | None -> (
                match Type.Id.provably_equal witness runtime.witness with
                | Some Type.Equal ->
                    Some (Machine.event_name runtime.machine event)
                | None ->
                    None
              )
          )
          None runtimes
        |> Option.join
    | None ->
        model.event_name event
  in
  let started runs = runs.recorder.first <> None in
  {
    Check_model.machine = model.machine;
    initial = model.initial;
    initial_name = model.initial_name;
    start;
    view = (fun node -> (resolved node).view);
    enabled;
    step;
    final = (fun node -> model.final node.root);
    name = (fun node -> model.name node.root);
    snapshot = (fun node -> model.snapshot node.root);
    event_name;
    event_of = (fun event -> Some event);
    delivered;
    parts;
    start_parts;
    cause;
    state_rules =
      (fun node view ->
        let children_held =
          List.concat_map
            (fun (entry : running) ->
              let (Runtime runtime) = runtimes.(entry.listed) in
              match runtime.behaviour with
              | Runs runs ->
                  let world = world_of runs entry in
                  List.map
                    (Action.map_held (lift_child runtime entry.instance))
                    (Machine.held_with_props runtime.machine world.props world.s)
              | Assumed _ ->
                  []
            )
            node.running
        in
        let untrapped =
          Check_accessibility.dialog_focus ~held:children_held view
        in
        List.filter
          (fun (finding : Check_rules.finding) ->
            finding.rule <> "dialog-focus" || List.mem finding untrapped
          )
          (model.state_rules node.root (strip view))
      );
    action_rules =
      (fun ~values view actions -> Check_rules.focus_target ~values view actions);
    setup_findings = model.setup_findings;
    specs =
      (fun () ->
        model.specs ()
        @ List.concat_map
            (fun (Runtime runtime) ->
              match runtime.behaviour with
              | Runs runs when started runs ->
                  [ Check_model.spec_of runs.recorder runtime.machine ]
              | Runs _ | Assumed _ ->
                  []
            )
            (Array.to_list runtimes)
      );
    unreached =
      (fun () ->
        model.unreached ()
        @ List.concat_map
            (fun (Runtime runtime) ->
              match runtime.behaviour with
              | Runs runs when started runs ->
                  List.map
                    (fun state -> Machine.id runtime.machine ^ ": " ^ state)
                    (Check_model.unreached_of runs.recorder runtime.machine)
              | Runs _ | Assumed _ ->
                  []
            )
            (Array.to_list runtimes)
      );
    unlisted =
      (fun () ->
        model.unlisted ()
        @ List.concat_map
            (fun (Runtime runtime) ->
              match runtime.behaviour with
              | Runs runs when started runs ->
                  Check_model.unlisted_of runtime.machine
              | Runs _ | Assumed _ ->
                  []
            )
            (Array.to_list runtimes)
      );
    answer;
    props_json = (fun node -> model.props_json node.root);
    tree =
      {
        actor =
          (fun event ->
            match out_of event with
            | Some (Child_event { instance; machine; _ }) ->
                Some (instance, machine)
            | None ->
                None
          );
        states;
        owner;
        rules = child_rules;
        inside =
          (fun node ->
            List.for_all
              (fun (entry : running) ->
                let (Runtime runtime) = runtimes.(entry.listed) in
                match runtime.behaviour with
                | Runs runs ->
                    runs.options.within (world_of runs entry).s
                | Assumed _ ->
                    true
              )
              node.running
          );
        not_run =
          (fun () ->
            List.concat_map
              (fun (Runtime runtime) ->
                let machine = Machine.id runtime.machine in
                match runtime.behaviour with
                | Runs _ ->
                    if runtime.drawn > runtime.max_instances then
                      [
                        Printf.sprintf
                          "component %s (up to %d instances were shown at \
                           once, and only the first %d ran, as \
                           ~max_instances:%d of its Check.child says; the \
                           others showed their start view and took no step. \
                           Raise ~max_instances to %d to run them all; the \
                           ~within of the parent bounds its own state, not how \
                           many children run)"
                          machine runtime.drawn runtime.max_instances
                          runtime.max_instances runtime.drawn;
                      ]
                    else
                      []
                | Assumed { contract; _ } ->
                    if runtime.drawn = 0 then
                      []
                    else
                      Printf.sprintf
                        "contract %s (from the check %s: its view, properties \
                         and rules are checked there, not here)"
                        machine contract.check
                      :: List.map
                           (fun entry ->
                             Printf.sprintf "contract %s: %s" machine entry
                           )
                           contract.not_explored
                      @
                      if runtime.drawn > runtime.max_instances then
                        [
                          Printf.sprintf
                            "contract %s (up to %d instances were shown at \
                             once, and only the first %d took steps, as \
                             ~max_instances:%d of its Check.contract says; the \
                             others showed nothing and took no step. Raise \
                             ~max_instances to %d to run them all)"
                            machine runtime.drawn runtime.max_instances
                            runtime.max_instances runtime.drawn;
                        ]
                      else
                        []
              )
              (Array.to_list runtimes)
          );
        counts =
          (fun () ->
            (model.machine, Hashtbl.length roots)
            :: List.map
                 (fun (Runtime runtime) ->
                   ( Machine.id runtime.machine,
                     match runtime.behaviour with
                     | Runs runs ->
                         Dynarray.length runs.worlds.values
                     | Assumed contracted ->
                         Dynarray.length contracted.points.values
                   )
                 )
                 (Array.to_list runtimes)
          );
        navigate = (fun node _ -> (node, []));
        attempt = (fun _ _ -> None);
        attempt_action = (fun _ _ -> None);
      };
    contract =
      (fun ~within:_ ~check:_ ~not_explored:_ ->
        Check_contract.Refused
          "its check runs children, and a contract does not keep their \
           navigation, blocks and steps"
      );
  }
