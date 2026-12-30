type target = { role : string option; name : string; position : int option }

type action =
  | Press of target
  | Double_press of target
  | Submit of target
  | Focus of target
  | Blur
  | Hover of target
  | Input of target * string
  | Key_down of target * string
  | Key_up of target * string
  | Advance of int
  | Reply of { path : string; answer : Silica_json.Json.t }
  | Set_props of Silica_json.Json.t
  | Back
  | Forward

type mount = Plain | With_props of Silica_json.Json.t | Routed of string

type ending =
  | Handled of action
  | No_error
  | View_rule of { state : string }
  | Not_this_view of string

type t = {
  component : string;
  mount : mount;
  actions : action list;
  rule : string;
  message : string;
  hint : string;
  ending : ending;
}

let module_of_id id =
  String.capitalize_ascii
    (String.map
       (fun character ->
         match character with
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' ->
             character
         | _ ->
             '_'
       )
       id
    )

let contains text part =
  let length = String.length part in
  let rec go index =
    index + length <= String.length text
    && (String.sub text index length = part || go (index + 1))
  in
  go 0

let quoted text =
  if String.contains text '\n' || String.contains text '"' then
    let rec delimiter candidate =
      if contains text ("|" ^ candidate ^ "}") then
        delimiter (candidate ^ "x")
      else
        candidate
    in
    let name = delimiter "" in
    "{" ^ name ^ "|" ^ text ^ "|" ^ name ^ "}"
  else
    Printf.sprintf "%S" text

let role_constructor role = "Accessibility." ^ String.capitalize_ascii role

let element target =
  match (target.role, target.position) with
  | Some role, None when target.name = "" ->
      Printf.sprintf "Memory.by_role page %s" (role_constructor role)
  | Some role, None ->
      Printf.sprintf "Memory.by_role page %s ~name:%s" (role_constructor role)
        (quoted target.name)
  | Some role, Some position ->
      Printf.sprintf "List.nth (Memory.all_by_role page %s ~name:%s) %d"
        (role_constructor role) (quoted target.name) position
  | None, _ ->
      Printf.sprintf "Memory.by_text page %s" (quoted target.name)

let reply path answer =
  let call = Printf.sprintf "(call page %S)" path in
  let text json = quoted (Silica_json.Json.to_string json) in
  match Silica.Codec.constructor_of answer with
  | Ok ("Ok", [ value ]) ->
      Printf.sprintf "Memory.reply %s %s" call (text value)
  | Ok ("Rejected", [ value ]) ->
      Printf.sprintf "Memory.reply ~status:422 %s %s" call (text value)
  | Ok ("Failed", [ error ]) -> (
      match Silica.Codec.constructor_of error with
      | Ok ("Http", [ status ]) ->
          Printf.sprintf "Memory.reply ~status:%s %s \"\""
            (Silica_json.Json.to_string status)
            call
      | Ok ("Network", [ reason ]) ->
          Printf.sprintf "Memory.network_error %s %s" call (text reason)
      | _ ->
          Printf.sprintf "Memory.reply %s \"not json\"" call
    )
  | _ ->
      Printf.sprintf "Memory.reply %s %s" call (text answer)

let action_lines = function
  | Press target ->
      [ Printf.sprintf "Memory.press (%s)" (element target) ]
  | Double_press target ->
      [ Printf.sprintf "Memory.double_press (%s)" (element target) ]
  | Submit target ->
      [ Printf.sprintf "Memory.submit (%s)" (element target) ]
  | Focus target ->
      [ Printf.sprintf "Memory.focus (%s)" (element target) ]
  | Blur ->
      [ "Memory.blur page" ]
  | Hover target ->
      [ Printf.sprintf "Memory.hover (%s)" (element target) ]
  | Input (target, text) ->
      [ Printf.sprintf "Memory.input (%s) %s" (element target) (quoted text) ]
  | Key_down (target, key) ->
      [
        Printf.sprintf "Memory.focus (%s)" (element target);
        Printf.sprintf "Memory.key page (Key.make %S)" key;
      ]
  | Key_up (target, key) ->
      [
        Printf.sprintf "Memory.focus (%s)" (element target);
        Printf.sprintf "Memory.key_up page (Key.make %S)" key;
      ]
  | Advance ms ->
      [ Printf.sprintf "Memory.advance page %d" ms ]
  | Reply { path; answer } ->
      [ reply path answer ]
  | Set_props json ->
      [
        Printf.sprintf "Memory.set_props page (props %s)"
          (quoted (Silica_json.Json.to_string json));
      ]
  | Back ->
      [ "Memory.back page" ]
  | Forward ->
      [ "Memory.forward page" ]

let uses_reply actions =
  List.exists (function Reply _ -> true | _ -> false) actions

let uses_props script =
  (match script.mount with With_props _ -> true | Plain | Routed _ -> false)
  || List.exists (function Set_props _ -> true | _ -> false) script.actions

let indent lines = List.map (fun line -> "  " ^ line) lines

let target_of = function
  | Press target
  | Double_press target
  | Submit target
  | Focus target
  | Hover target
  | Input (target, _)
  | Key_down (target, _)
  | Key_up (target, _) ->
      Some target
  | Blur | Advance _ | Reply _ | Set_props _ | Back | Forward ->
      None

let with_element action element =
  match action with
  | Press _ ->
      [ "Memory.press " ^ element ]
  | Double_press _ ->
      [ "Memory.double_press " ^ element ]
  | Submit _ ->
      [ "Memory.submit " ^ element ]
  | Focus _ ->
      [ "Memory.focus " ^ element ]
  | Hover _ ->
      [ "Memory.hover " ^ element ]
  | Input (_, text) ->
      [ Printf.sprintf "Memory.input %s %s" element (quoted text) ]
  | Key_down (_, key) ->
      [
        "Memory.focus " ^ element;
        Printf.sprintf "Memory.key page (Key.make %S)" key;
      ]
  | Key_up (_, key) ->
      [
        "Memory.focus " ^ element;
        Printf.sprintf "Memory.key_up page (Key.make %S)" key;
      ]
  | Blur | Advance _ | Reply _ | Set_props _ | Back | Forward ->
      action_lines action

let literal text =
  let wrap line =
    List.fold_left
      (fun lines word ->
        match lines with
        | current :: rest when String.length current + String.length word < 72
          ->
            (current ^ " " ^ word) :: rest
        | lines ->
            word :: lines
      )
      []
      (String.split_on_char ' ' (String.escaped line))
    |> List.rev
  in
  let paragraphs = String.split_on_char '\n' text in
  let last = List.length paragraphs - 1 in
  List.concat
    (List.mapi
       (fun index paragraph ->
         let lines =
           match wrap paragraph with [] -> [ "" ] | lines -> lines
         in
         List.mapi
           (fun position line ->
             if position < List.length lines - 1 then
               line ^ " \\"
             else if index < last then
               line ^ "\\n\\"
             else
               line ^ "\""
           )
           lines
       )
       paragraphs
    )
  |> List.mapi (fun index line ->
      if index = 0 then
        "\"" ^ line
      else
        " " ^ line
  )

let definition name text =
  match literal text with
  | [ line ] when String.length name + String.length line <= 72 ->
      [ Printf.sprintf "let %s = %s" name line; "" ]
  | lines ->
      Printf.sprintf "let %s =" name
      :: List.map (fun line -> "  " ^ line) lines
      @ [ "" ]

let to_string script =
  let failure = "broken" in
  let header =
    [ "open Silica"; "module Memory = Silica_memory"; "" ]
    @ [ "let fail message ="; "  prerr_endline message;"; "  exit 1"; "" ]
    @ ( match script.ending with
      | Handled _ ->
          [
            "let last_change page =";
            "  match List.rev (Memory.trace page).transitions with";
            "  | (last : Transition.t) :: _ ->";
            "      last.change";
            "  | [] ->";
            "      Transition.Started";
            "";
          ]
      | No_error | View_rule _ | Not_this_view _ ->
          []
      )
    @ ( if
          uses_reply script.actions
          ||
          match script.ending with
          | Handled action ->
              uses_reply [ action ]
          | _ ->
              false
        then
          [
            "let call page path =";
            "  List.find";
            "    (fun request -> Memory.path request = path)";
            "    (Memory.pending page)";
            "";
          ]
        else
          []
      )
    @
    if uses_props script then
      [
        "let props json =";
        "  match";
        "    Result.bind";
        Printf.sprintf "      (Machine.props_codec %s.machine)" script.component;
        "      (fun codec -> Codec.of_string codec json)";
        "  with";
        "  | Ok props ->";
        "      props";
        "  | Error error ->";
        "      fail (\"the props do not decode: \" ^ error)";
        "";
      ]
    else
      []
  in
  let header =
    header
    @
    match script.ending with
    | View_rule _ ->
        definition "hint" script.hint
    | Not_this_view view ->
        [ "let broken_view = " ^ quoted view; "" ]
        @ definition failure
            (script.rule ^ ": " ^ script.message ^ "\nhint: " ^ script.hint)
    | Handled _ | No_error ->
        definition failure
          (script.rule ^ ": " ^ script.message ^ "\nhint: " ^ script.hint)
  in
  let on_error =
    match script.ending with
    | No_error ->
        " ~on_error"
    | Handled _ | View_rule _ | Not_this_view _ ->
        ""
  in
  let mount =
    match script.mount with
    | Plain ->
        Printf.sprintf "let page = Memory.mount%s %s in" on_error
          script.component
    | With_props json ->
        Printf.sprintf
          "let page = Memory.mount_with_props%s ~props:(props %s) %s in"
          on_error
          (quoted (Silica_json.Json.to_string json))
          script.component
    | Routed url ->
        Printf.sprintf "let page = Memory.mount_app%s ~url:%S %s in" on_error
          url script.component
  in
  let setup =
    ( match script.ending with
      | No_error ->
          [
            "let errors = ref [] in";
            "let on_error error _ = errors := Printexc.to_string error :: \
             !errors in";
          ]
      | Handled _ | View_rule _ | Not_this_view _ ->
          []
      )
    @ [ mount ]
  in
  let steps =
    List.concat_map
      (fun action -> List.map (fun line -> line ^ ";") (action_lines action))
      script.actions
  in
  let ending =
    match script.ending with
    | Handled action -> (
        match target_of action with
        | Some target ->
            let all =
              match target.role with
              | Some role when target.name = "" ->
                  Printf.sprintf "Memory.all_by_role page %s"
                    (role_constructor role)
              | Some role ->
                  Printf.sprintf "Memory.all_by_role page %s ~name:%s"
                    (role_constructor role) (quoted target.name)
              | None ->
                  Printf.sprintf "[ %s ]" (element target)
            in
            let name =
              match target.role with
              | Some role
                when String.for_all
                       (fun character -> 'a' <= character && character <= 'z')
                       role ->
                  role
              | _ ->
                  "element"
            in
            let enabled =
              Printf.sprintf " when Memory.attribute %s \"disabled\" = None ->"
                name
            in
            ( match target.position with
              | None | Some 0 ->
                  [
                    Printf.sprintf "match %s with" all;
                    Printf.sprintf "| %s :: _%s" name enabled;
                  ]
              | Some position ->
                  [
                    Printf.sprintf "match List.nth_opt (%s) %d with" all
                      position;
                    Printf.sprintf "| Some %s%s" name enabled;
                  ]
              )
            @ List.map
                (fun line -> "    " ^ line ^ ";")
                (with_element action name)
            @ [
                "    if last_change page = Transition.Unhandled then";
                "      fail " ^ failure;
                "| _ ->";
                "    ()";
              ]
        | None ->
            List.map (fun line -> line ^ ";") (action_lines action)
            @ [
                "if last_change page = Transition.Unhandled then";
                "  fail " ^ failure;
              ]
      )
    | No_error ->
        [
          "match !errors with";
          "| [] ->";
          "    ()";
          "| error :: _ ->";
          "    fail (" ^ failure ^ " ^ \"\\nraised: \" ^ error)";
        ]
    | View_rule { state } ->
        [
          "match";
          Printf.sprintf "  Check.view_violations ~rule:%S ~state:%S"
            script.rule state;
          "    (Memory.view page)";
          "with";
          "| [] ->";
          "    ()";
          "| messages ->";
          "    fail (String.concat \"\\n\" messages ^ \"\\nhint: \" ^ hint)";
        ]
    | Not_this_view _ ->
        [ "if Memory.view_text page = broken_view then"; "  fail " ^ failure ]
  in
  String.concat "\n" (header @ [ "let () =" ] @ indent (setup @ steps @ ending))
  ^ "\n"
