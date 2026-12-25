(* [peer] for every constructor that has one and lists no fields of its own. *)
type sync_action =
  | Lost of { peer : int }
  | Received of { peer : int; blocks : int list }
      [@fields peer, count = (List.length blocks : int), version = 2]
      (** How many blocks came, rather than all of them. *)
  | Ping of { peer : int } [@fields ()]  (** None at all. *)
  | Tick
[@@deriving message ~name:"sync.action" ~fields:peer]

let () =
  let fields = sync_action_message.fields in
  assert (fields (Lost { peer = 7 }) = [ ("peer", "7") ]);
  assert (
    fields (Received { peer = 7; blocks = [ 1; 2 ] })
    = [ ("peer", "7"); ("count", "2"); ("version", "2") ]);
  assert (fields (Ping { peer = 7 }) = []);
  assert (fields Tick = [])
