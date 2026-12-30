let update : type from to_.
    from state ->
    (from, to_) event ->
    (any, sent, from state, to_ state) Machine.next =
 fun state event ->
  match (state, event) with
  | Closed, Push ->
      Go (Opening 1)
  | Closed, Arrived ->
      Choose (Go (Any Closed))
  | Opening count, Arrived ->
      if count > 0 then
        Choose (Go (Any (Open "fresh")))
      else
        Choose (Go (Any Closed))
  | Open _, Note text ->
      Go (Open text)
  | (Opening _ | Open _), Shut ->
      Go Closed
  | _, Reset ->
      Go Closed

let view (Any state) =
  match state with
  | Closed ->
      [ Sent (state, Push); Sent (state, Reset) ]
  | Opening _ ->
      [ Sent (state, Shut); Sent (state, Reset) ]
  | Open _ ->
      [ Sent (state, Note "x"); Sent (state, Shut) ]

let machine = Machine.make (module Door) ~id:"door" ~init:Closed update
