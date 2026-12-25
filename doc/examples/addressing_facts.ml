type worker_state = { waiting : int list; running : int list }

type worker_action = Add of int | Finish of int
[@@deriving message ~name:"worker.action"]

type done_ = Done of int [@@deriving message ~name:"worker.output"]

(* What the worker is told: a setting its parent keeps. *)
type limit = { limit : int } [@@deriving debug]

let limit = Facts.declare ~pp:pp_limit "worker.limit"

(* Runs jobs, as many at once as the application allows. *)
let worker : (worker_state, unit, worker_action, never, done_) Component.t =
  let rec start limit s =
    match s.waiting with
    | job :: waiting when List.length s.running < limit ->
        start limit { waiting; running = s.running @ [ job ] }
    | _ -> s
  in
  Component.make ~name:"worker" ~actions:worker_action_message ~effects:Message.never
    ~outputs:done_message ~reads:limit (* so freezing checks that every slot binds them *)
    ~reduce:(fun ctx action _ ->
      let { limit } = Ctx.facts ctx limit in
      (* The limit is the parent's; how many run now, only the worker knows. *)
      match action with
      | Add job ->
          Ctx.update ctx (fun s -> start limit { s with waiting = s.waiting @ [ job ] })
      | Finish job ->
          Ctx.update ctx (fun s ->
              start limit { s with running = List.filter (( <> ) job) s.running });
          Ctx.emit_output ctx (Done job))
    ()

type record = Record of int [@@deriving message ~name:"history.action"]

(* Keeps the jobs done. It knows nothing of the worker. *)
let history : (int list, unit, record, never, never) Component.t =
  Component.make ~name:"history" ~actions:record_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun ctx (Record job) _ -> Ctx.update ctx (fun jobs -> jobs @ [ job ]))
    ()

let worker_slot = Child.make "worker" worker
let history_slot = Child.make "history" history

type jobs_state = { max_running : int; worker : worker_state; history : int list }
type jobs_action = Set_limit of int [@@deriving message ~name:"app.action"]

let jobs : (jobs_state, unit, jobs_action, never, never) Component.t =
  Component.make ~name:"app" ~actions:jobs_action_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun ctx (Set_limit max_running) _ ->
      Ctx.update ctx (fun s -> { s with max_running }))
    ~register:(fun r ->
      Registrar.child r worker_slot
        ~lens:
          (Lens.field ~get:(fun s -> s.worker) ~set:(fun s worker -> { s with worker }))
        ~facts:(Facts.bind limit (fun s _ _ -> { limit = s.max_running }))
          (* The history acts on it, and the parent has nothing to decide. *)
        ~on_output:(fun _ (Done job) port -> Port.to_child port history_slot (Record job))
        ();
      Registrar.child r history_slot
        ~lens:
          (Lens.field
             ~get:(fun s -> s.history)
             ~set:(fun s history -> { s with history }))
        ())
    ()
