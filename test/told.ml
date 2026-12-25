(* The tree of the Rust port's conformance_facts example: a worker with a
   part of its own, and its siblings. Every component below the root is told
   facts, and says so in [lines], between the observers' lines, so the trace
   says when the facts were computed, not only what they were. *)

open Causet

let lines = Buffer.create 4096

let line fmt =
  Printf.ksprintf
    (fun s ->
      Buffer.add_string lines s;
      Buffer.add_char lines '\n')
    fmt

(* A number its parent keeps, what the Action asked, and the time the slot
   was given. *)
type told = { parent : int; asked : int; at : int }

let pp_told f { parent; asked; at } =
  Format.fprintf f "Told { parent: %d, asked: %d, at: %d }" parent asked at

let told : told Facts.t = Facts.declare ~pp:pp_told "told"

let tell slot parent asked at =
  line "compute %s asked %d" slot asked;
  { parent; asked; at }

(* What a reducer read. *)
let reduced component asked facts (meta : Meta.t) =
  assert (facts.asked = asked && facts.at = meta.time);
  line "reduce %s asked %d told %d" component asked facts.parent

(* Keeps numbers. The worker's child, and the worker's siblings. *)
type keep = Keep of int [@kind "keeper.keep"] [@@deriving message ~name:"keeper.action"]
type kept = Kept of int [@kind "keeper.kept"] [@@deriving message ~name:"keeper.output"]

let keeper : (int list, unit, keep, never, kept) Component.t =
  Component.make ~name:"keeper" ~actions:keep_message ~effects:Message.never
    ~outputs:kept_message ~reads:told
    ~reduce:(fun ctx (Keep n) meta ->
      reduced "keeper" n (Ctx.facts ctx told) meta;
      Ctx.update ctx (fun kept -> kept @ [ n ]);
      Ctx.emit_output ctx (Kept n))
    ()

(* Emits on every route, and holds a keeper of its own. *)
type worker_state = { taken : int list; part : int list }

type worker_action =
  | Take of int  (** Refused for 13. *)
  | Spread of int  (** Queues a [Take] before and after its Output, then an Effect. *)
  | Call_part of int  (** Takes, then calls its part inline. *)
[@@deriving message ~name:"worker.action"]

type ask = Ask of int [@kind "worker.ask"] [@@deriving message ~name:"worker.effect"]

type answered = Answered of int [@kind "worker.answered"]
[@@deriving message ~name:"worker.event"]

type done_ = Done of int [@kind "worker.done"]
[@@deriving message ~name:"worker.output"]

let part_slot = Child.make "part" keeper
let asked = function Take n | Spread n | Call_part n -> n

let worker : (worker_state, unit, worker_action, ask, done_) Component.t =
  let take n ctx = Ctx.update ctx (fun s -> { s with taken = s.taken @ [ n ] }) in
  Component.make ~name:"worker" ~actions:worker_action_message ~effects:ask_message
    ~outputs:done_message ~reads:told
    ~is_enabled:(fun _ action _ -> action <> Take 13)
    ~reduce:(fun ctx action meta ->
      reduced "worker" (asked action) (Ctx.facts ctx told) meta;
      match action with
      | Take n -> take n ctx
      | Spread n ->
          Ctx.emit_action ctx (Take (n + 1));
          Ctx.emit_output ctx (Done n);
          Ctx.emit_action ctx (Take (n + 2));
          Ctx.emit_effect ctx (Ask (n + 3))
      | Call_part n ->
          take n ctx;
          ignore (Ctx.reduce_child ctx part_slot (Keep (n + 1))))
    ~handle:(fun ctx (Ask n) _ ->
      ignore (Effect_ctx.dispatch ctx (Take n));
      match Reply.try_send (Effect_ctx.reply ctx answered_message) (Answered (n + 1)) with
      | Ok () -> ()
      | Error _ -> failwith "the answer was not sent")
    ~register:(fun r ->
      Registrar.child r part_slot
        ~lens:(Lens.field ~get:(fun s -> s.part) ~set:(fun s part -> { s with part }))
        ~facts:
          (Facts.bind told (fun s (Keep n) now -> tell "part" (List.length s.taken) n now))
        ~on_output:(fun _ (Kept n) port -> Port.emit_action port (Take n))
        ();
      Registrar.event r answered_message (fun (Answered n) port ->
          Port.to_child port part_slot (Keep n);
          Port.emit_action port (Take (n + 1));
          Port.to_child port part_slot (Keep (n + 2))))
    ()

type app_state = {
  limit : int;
  worker : worker_state;
  history : int list;
  spare : int list option;  (** Never created. *)
}

let empty = { limit = 0; worker = { taken = []; part = [] }; history = []; spare = None }

type app_action =
  | Raise
  | Send of int  (** Queues for its children, with the limit raised in between. *)
  | Call of int  (** Calls the worker inline, the limit raised before each call. *)
[@@deriving message ~name:"app.action"]

let worker_slot = Child.make "worker" worker
let history_slot = Child.make "history" keeper
let spare_slot = Child.make "spare" keeper

let app : (app_state, unit, app_action, never, never) Component.t =
  Component.make ~name:"app" ~actions:app_action_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun ctx action _ ->
      let raise_limit () = Ctx.update ctx (fun s -> { s with limit = s.limit + 1 }) in
      match action with
      | Raise -> raise_limit ()
      | Send n ->
          Ctx.to_child ctx worker_slot (Take n);
          Ctx.emit_action ctx Raise;
          Ctx.to_child ctx worker_slot (Take (n + 1));
          Ctx.to_child ctx worker_slot (Take 13);
          Ctx.to_child ctx history_slot (Keep 14);
          Ctx.to_child ctx history_slot (Keep 15);
          Ctx.to_child ctx spare_slot (Keep (n + 2))
      | Call n ->
          raise_limit ();
          ignore (Ctx.reduce_child ctx worker_slot (Spread n));
          raise_limit ();
          ignore (Ctx.reduce_child ctx worker_slot (Call_part (n + 10)));
          ignore (Ctx.reduce_child ctx worker_slot (Take 13)))
    ~register:(fun r ->
      Registrar.child r worker_slot
        ~lens:
          (Lens.field ~get:(fun s -> s.worker) ~set:(fun s worker -> { s with worker }))
        ~service:Fun.id
        ~facts:
          (Facts.bind told (fun s action now -> tell "worker" s.limit (asked action) now))
          (* To the worker's sibling, before and after the limit is raised. *)
        ~on_output:(fun _ (Done n) port ->
          Port.to_child port history_slot (Keep n);
          Port.emit_action port Raise;
          Port.to_child port history_slot (Keep (n + 1));
          Port.to_child port history_slot (Keep 14))
        ();
      Registrar.child r history_slot
        ~lens:
          (Lens.field
             ~get:(fun s -> s.history)
             ~set:(fun s history -> { s with history }))
        ~guard:(fun _ (Keep n) _ -> n <> 14)
        ~facts:(Facts.bind told (fun s (Keep n) now -> tell "history" s.limit n now))
        ~on_output:(fun _ (Kept _) _ -> ())
        ();
      Registrar.child r spare_slot
        ~lens:
          (Lens.opt ~get:(fun s -> s.spare) ~set:(fun s k -> { s with spare = Some k }))
        ~facts:(Facts.bind told (fun s (Keep n) now -> tell "spare" s.limit n now))
        ~on_output:(fun _ (Kept _) _ -> ())
        ())
    ()
