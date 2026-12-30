A script reproduces a counterexample of the checker in Silica_memory. The
Save button stays in the saved state, and the update ignores it there:

  $ cat save_script.ml
  open Silica
  module Memory = Silica_memory
  
  let fail message =
    prerr_endline message;
    exit 1
  
  let last_change page =
    match List.rev (Memory.trace page).transitions with
    | (last : Transition.t) :: _ ->
        last.change
    | [] ->
        Transition.Started
  
  let broken =
    "ignored-event: In state saved, the view offers press on button \"Save\" \
     at div > button gives the event save, and the update returns Ignore.\n\
     hint: Handle save in state saved, or do not offer it there: disable the \
     element with Machine.can, or leave its timer or call out of owns of \
     saved."
  
  let () =
    let page = Memory.mount Save.component in
    Memory.press (Memory.by_role page Accessibility.Button ~name:"Save");
    match Memory.all_by_role page Accessibility.Button ~name:"Save" with
    | button :: _ when Memory.attribute button "disabled" = None ->
        Memory.press button;
        if last_change page = Transition.Unhandled then
          fail broken
    | _ ->
        ()

The script fails while the bug is there, with the rule and its hint:

  $ ./save_script.exe
  ignored-event: In state saved, the view offers press on button "Save" at div > button gives the event save, and the update returns Ignore.
  hint: Handle save in state saved, or do not offer it there: disable the element with Machine.can, or leave its timer or call out of owns of saved.
  [1]

It passes on the fixed component, which handles the second press:

  $ ./save_fixed_script.exe

A rule of the view: the script checks the rule on the view of Silica_memory.

  $ ./nameless_script.exe
  In state editing, the button at button has no accessible name, so a screen reader cannot say what it does.
  hint: Give the button at button visible text, an aria-label, or an aria-labelledby that points to an element with text.
  [1]
  $ ./nameless_fixed_script.exe

An exception in the update reaches on_error:

  $ ./crash_script.exe
  raised: The update raised Division_by_zero in state ready.
  hint: Fix the exception in the update; the trace reproduces it. Keep an expected failure in the state, not in an exception.
  raised: Division_by_zero
  [1]

An answer of a call, then a press that the update ignores:

  $ cat upload_retry_script.ml
  open Silica
  module Memory = Silica_memory
  
  let fail message =
    prerr_endline message;
    exit 1
  
  let last_change page =
    match List.rev (Memory.trace page).transitions with
    | (last : Transition.t) :: _ ->
        last.change
    | [] ->
        Transition.Started
  
  let call page path =
    List.find
      (fun request -> Memory.path request = path)
      (Memory.pending page)
  
  let broken =
    "ignored-event: In state failed, the view offers press on button \
     \"Retry\" at div > button gives the event retry, and the update returns \
     Ignore.\n\
     hint: Handle retry in state failed, or do not offer it there: disable \
     the element with Machine.can, or leave its timer or call out of owns of \
     failed."
  
  let () =
    let page = Memory.mount Upload.component in
    Memory.press (Memory.by_role page Accessibility.Button ~name:"Save");
    Memory.reply ~status:422 (call page "/api/save") {|"too many"|};
    match Memory.all_by_role page Accessibility.Button ~name:"Retry" with
    | button :: _ when Memory.attribute button "disabled" = None ->
        Memory.press button;
        if last_change page = Transition.Unhandled then
          fail broken
    | _ ->
        ()
  $ ./upload_retry_script.exe
  ignored-event: In state failed, the view offers press on button "Retry" at div > button gives the event retry, and the update returns Ignore.
  hint: Handle retry in state failed, or do not offer it there: disable the element with Machine.can, or leave its timer or call out of owns of failed.
  [1]

A property: the view must not be the view that broke it.

  $ ./upload_error_script.exe
  short-error: The property "short-error" does not hold in state failed.
  hint: Keep the error under five letters.
  [1]

A timer that fires first in real time: the script moves the clock to it.

  $ ./clock_script.exe
  ignored-event: In state ready, the view offers press on button "Again" at div > button gives the event again, and the update returns Ignore.
  hint: Handle again in state ready, or do not offer it there: disable the element with Machine.can, or leave its timer or call out of owns of ready.
  [1]

A component with props mounts with the props of the start, decoded by its
props codec:

  $ grep -A 13 'let props' labelled_script.ml
  let props json =
    match
      Result.bind
        (Machine.props_codec Labelled.component.machine)
        (fun codec -> Codec.of_string codec json)
    with
    | Ok props ->
        props
    | Error error ->
        fail ("the props do not decode: " ^ error)
  
  let hint =
    "Give the button at button visible text, an aria-label, or an \
     aria-labelledby that points to an element with text."
  $ ./labelled_script.exe
  In state shown, the button at button has no accessible name, so a screen reader cannot say what it does.
  hint: Give the button at button visible text, an aria-label, or an aria-labelledby that points to an element with text.
  [1]

A timer that real time fires second has no script; the command says why.

  $ ./gen_script.exe clock accessible-name
  step 2 fires the timer clock/waiting/after 2000ms (2000 ms) before the timer clock/waiting/after 300ms, which is due 1700 ms earlier in real time. The checker lets running timers fire in any order; Silica_memory keeps real time, so it cannot replay this order
  [1]
