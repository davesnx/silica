open Silica

type state = Idle | Saving | Saved of string | Not_found of { path : string }
[@@deriving state_shape]

type t = Open | Closed [@state_name "shut"] [@@deriving state_shape]

let () =
  let name = Machine.shape_name state_shape in
  assert (name Idle = "idle");
  assert (name Saving = "saving");
  assert (name (Saved "noon") = "saved");
  assert (name (Not_found { path = "/" }) = "not_found");
  assert (
    Machine.shape_names state_shape = [ "idle"; "saving"; "saved"; "not_found" ]
  );
  assert (Machine.shape_name shape Open = "open");
  assert (Machine.shape_name shape Closed = "shut");
  assert (Machine.shape_names shape = [ "open"; "shut" ])

type event = Save | Answer of (string, string) Remote.answer | Go_back
[@@deriving event_shape]

module Door = struct
  type t = Push | Pull [@event_name "tug"] [@@deriving event_shape]
end

let () =
  let name = Machine.shape_name event_shape in
  assert (name Save = "save");
  assert (name (Answer (Ok "noon")) = "answer");
  assert (name Go_back = "go_back");
  assert (Machine.shape_names event_shape = [ "save"; "answer"; "go_back" ]);
  assert (Machine.shape_codec event_shape = None);
  assert (Machine.shape_name Door.shape Door.Push = "push");
  assert (Machine.shape_name Door.shape Door.Pull = "tug");
  assert (Machine.shape_names Door.shape = [ "push"; "tug" ])
