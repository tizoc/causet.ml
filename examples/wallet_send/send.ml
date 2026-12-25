(* The wallet-send component.

   Its decisions depend on the rest of the node: whether the RPC is still
   pending, whether the chain and mempool still match an attempt's pins,
   which commitments the mempool already spends. A component sees its own
   State only, so it is told that as facts ([facts]), which the parent
   computes as each reducer runs ([Node.send_facts]). It owns its whole
   lifecycle otherwise: the pages and proofs it asks for, their deadlines,
   its retries. What it asks of the rest of the node leaves as an Output,
   which the parent lowers. *)

open Causet
open Domain
open Mempool
open State

(* What [Start] found when it read the node. *)
type start_plan =
  | Noop
  | Reject of { req : send_request; error : string }
  | Collect_plan of {
      anchor_root : root;
      timestamp_ms : int;
      req : send_request;
      mempool_cursor : owned_outputs_cursor;
    } [@debug_name "Collect"]
[@@deriving debug]

(* Whether a collection may go on, given the node's RPC, chain and mempool. *)
type collection_guard =
  | Guard_continue [@debug_name "Continue"]  (** Everything still matches. *)
  | Retry  (** A pin went stale: start the attempt again. *)
  | Guard_noop [@debug_name "Noop"]  (** The RPC is gone or changed: drop the attempt. *)
[@@deriving debug]

(* The answer to a send that waited too long. *)
let timed_out = "timed out waiting for an answer"

(* What a transition is told of the rest of the node, by Action: computed by
   the parent, which can read it, just before the reducer runs. A plan or a
   guard here also reads wallet send's own State, as it was before the
   reducer: the reducer acts on it before it changes what it was read from. *)
type facts =
  | Nothing  (** The Action depends on wallet send's own State only. *)
  | Start_facts of start_plan [@debug_name "Start"]
  | Page_facts of {
      guard : collection_guard;
      spent : Commitment_set.t;  (** The page's commitments the mempool already spends. *)
    } [@debug_name "Page"]
  | Mempool_facts of {
      guard : collection_guard;
      chunk : (owned_outputs_chunk, owned_outputs_read_error) result option;
          (** The page, read when the guard says to continue. *)
    } [@debug_name "Mempool_page"]
  | Proved_facts of { rpc_pending : bool } [@debug_name "Proved"]
[@@deriving debug]

let facts = Facts.declare ~pp:pp_facts "wallet_send.facts"

(* How long a send waits for any one answer (a page, a proof, a hydration)
   before it gives up. *)
let answer_timeout = 30_000_000_000

(* ------------------------------------------------------------------------ *)
(* Its I/O: the UTXO database and the prover, each answering through the
   Event it is given a Reply for. *)

type collected = {
  request : collect_request;
  result : (owned_utxos_chunk, string) result;
}
[@@deriving message ~name:"wallet_send.collected"]

type proved = {
  request_id : Request_id.t;
  rpc_id : rpc_id;
  result : (submitted_tx, string) result;
}
[@@deriving message ~name:"wallet_send.proved"]

type services = {
  collect : collect_request -> collected reply -> unit;
  prove : prove_request -> proved reply -> unit;
  timer : Timer.t;
}

type effect_ =
  | Collect of collect_request  (** Read one persisted page. *)
  | Prove of prove_request  (** Build, sign and prove the transaction. *)
  | Arm of { deadline : Request_id.t }
[@@deriving message ~name:"wallet_send.effect"]

type action =
  | Cancel of { rpc_id : rpc_id }
  | Start of { rpc_id : rpc_id }
  | Continue_scans  (** The heartbeat: at most one mempool page continues, round robin. *)
  | Scan_mempool of { request : mempool_request }
  | Persisted_page of {
      request : collect_request;
      result : (owned_utxos_chunk, string) result;
    }
  | Proved of {
      request_id : Request_id.t;
      rpc_id : rpc_id;
      result : (submitted_tx, string) result;
    }
  | Expired of { deadline : Request_id.t }
      (** A deadline fired: if its send still waits on that answer, the send gives up. *)
  | Rejected of { rpc_id : rpc_id; error : string }
[@@deriving message ~name:"wallet_send.action"]

(* What wallet send asks of the rest of the node, in order. *)
type output =
  | Hydration_query of { rpc_id : rpc_id; anchor_root : root; selection_error : string }
  | Hydration_forget of { rpc_id : rpc_id }
  | Submit of submitted_tx
  | Respond of { rpc_id : rpc_id; response : send_response }
[@@deriving message ~name:"wallet_send.output"]

(* The checks on wallet send's own State; those that read the rest of the
   node are the parent's, on the slot. *)
let is_enabled state action _ =
  match action with
  | Cancel { rpc_id } -> has_work state rpc_id
  | Start { rpc_id } | Rejected { rpc_id; _ } -> can_start state rpc_id
  | Persisted_page { request; _ } -> is_collecting_persisted state request
  | Scan_mempool { request } -> is_collecting_mempool state request
  | Proved { request_id; rpc_id; _ } -> is_proving state rpc_id request_id
  | Continue_scans | Expired _ -> true

type ctx = (State.t, services, action, effect_, output) Ctx.t

(* Ends the send with an error: hydration is forgotten, the RPC answered. *)
let terminal_rejection (ctx : ctx) rpc_id error =
  Ctx.emit_output ctx (Hydration_forget { rpc_id });
  Ctx.emit_output ctx (Respond { rpc_id; response = rejected error })

(* A deadline for an answer [rpc_id] now waits for, still to be armed. *)
let await (ctx : ctx) rpc_id answer =
  let deadline = Ctx.new_request ctx in
  Ctx.update ctx (fun state -> await_answer state deadline rpc_id answer);
  deadline

(* Asks for a persisted page, and waits for it. *)
let collect (ctx : ctx) (request : collect_request) =
  let deadline = await ctx request.rpc_id (Page request.request_id) in
  Ctx.emit_effect ctx (Collect request);
  Ctx.emit_effect ctx (Arm { deadline })

(* What a [Noop] or [Retry] guard does to the attempt: [true] when the
   reducer goes on. *)
let pass (ctx : ctx) rpc_id request_id guard =
  let state = Ctx.state ctx in
  match guard with
  | Guard_continue -> true
  | Guard_noop ->
      (match finish_collecting state rpc_id request_id with
      | Some state -> Ctx.set_state ctx (release_owner state rpc_id)
      | None -> ());
      false
  | Retry ->
      (match finish_collecting state rpc_id request_id with
      | Some state ->
          Ctx.set_state ctx state;
          Ctx.emit_action ctx (Start { rpc_id })
      | None -> ());
      false

(* The parent supplied another Action's facts. *)
let mistold pos action =
  Bug.condition pos "wallet send was told another Action's facts for %s" action

let start (ctx : ctx) rpc_id = function
  | Noop -> ()
  | Reject { error; _ } ->
      Ctx.set_state ctx (release_owner (Ctx.state ctx) rpc_id);
      terminal_rejection ctx rpc_id error
  | Collect_plan { anchor_root; timestamp_ms; req; mempool_cursor } -> (
      match reserve_owner (Ctx.state ctx) rpc_id req.from with
      | None ->
          Bug.condition ~fields:(rpc_field rpc_id) __POS__
            "wallet-send owner reservation changed during reduction"
      | Some state -> (
          Ctx.set_state ctx state;
          let request_id = Ctx.new_request ctx in
          match
            begin_collecting state request_id rpc_id anchor_root timestamp_ms req
              mempool_cursor
          with
          | Ok (state, request) ->
              Ctx.set_state ctx state;
              collect ctx request
          | Error error ->
              Ctx.set_state ctx (release_owner (not_ready state rpc_id) rpc_id);
              terminal_rejection ctx rpc_id error))

let persisted_page (ctx : ctx) (request : collect_request) result guard spent =
  let rpc_id = request.rpc_id in
  Ctx.set_state ctx (answered (Ctx.state ctx) (Page request.request_id));
  if pass ctx rpc_id request.request_id guard then
    match apply_persisted_chunk (Ctx.state ctx) request result spent with
    | None ->
        Bug.condition ~fields:(rpc_field rpc_id) __POS__
          "wallet-send persisted chunk correlation changed during reduction"
    | Some (state, transition) -> (
        Ctx.set_state ctx state;
        match transition with
        | Collect next -> collect ctx next
        | Scan_mempool request -> Ctx.emit_action ctx (Scan_mempool { request })
        | Hydrate { anchor_root; selection_error } ->
            Ctx.emit_output ctx (Hydration_query { rpc_id; anchor_root; selection_error })
        )

let mempool_page (ctx : ctx) (request : mempool_request) guard chunk =
  let rpc_id = request.rpc_id in
  (* Ends the attempt, then goes on with [action]. *)
  let finish_with action =
    match finish_collecting (Ctx.state ctx) rpc_id request.request_id with
    | Some state ->
        Ctx.set_state ctx state;
        Ctx.emit_action ctx action
    | None -> ()
  in
  if pass ctx rpc_id request.request_id guard then
    match chunk with
    | None ->
        Bug.condition ~fields:(rpc_field rpc_id) __POS__
          "missing wallet-send mempool chunk context"
    | Some (Error Stale) -> finish_with (Start { rpc_id })
    | Some (Error error) ->
        let shown = Debug.to_string pp_owned_outputs_read_error error in
        Bug.condition
          ~fields:(rpc_field rpc_id @ [ ("error", shown) ])
          __POS__ "wallet-send mempool owner scan failed";
        finish_with
          (Rejected { rpc_id; error = "wallet-send mempool owner scan failed: " ^ shown })
    | Some (Ok chunk) -> (
        match apply_mempool_chunk (Ctx.state ctx) request chunk with
        | None ->
            Bug.condition ~fields:(rpc_field rpc_id) __POS__
              "wallet-send mempool chunk correlation changed during reduction"
        | Some (state, transition) -> (
            Ctx.set_state ctx state;
            match transition with
            | Continue -> ()
            | Prove prove ->
                let deadline = await ctx prove.rpc_id (Proof prove.request_id) in
                Ctx.emit_effect ctx (Prove prove);
                Ctx.emit_effect ctx (Arm { deadline })
            | Mempool_hydrate { anchor_root; selection_error } ->
                Ctx.emit_output ctx
                  (Hydration_query { rpc_id; anchor_root; selection_error })))

let proved (ctx : ctx) request_id rpc_id result rpc_pending =
  Ctx.set_state ctx (answered (Ctx.state ctx) (Proof request_id));
  match finish_proving (Ctx.state ctx) rpc_id request_id with
  | None -> ()
  | Some state -> (
      (* A deliberate limitation: the owner is released once the work is
         queued, before the mempool admits it. *)
      Ctx.set_state ctx (release_owner state rpc_id);
      match result with
      | _ when not rpc_pending -> ()
      | Error error -> terminal_rejection ctx rpc_id error
      | Ok tx ->
          Ctx.emit_output ctx (Hydration_forget { rpc_id });
          Ctx.emit_output ctx (Submit tx);
          let response = { queued = true; error = None; tx_id = Some tx.hash } in
          Ctx.emit_output ctx (Respond { rpc_id; response }))

let reduce (ctx : ctx) action _ =
  match (action, Ctx.facts ctx facts) with
  | Cancel { rpc_id }, _ ->
      let state, had = cancel (Ctx.state ctx) rpc_id in
      Ctx.set_state ctx state;
      if had then Ctx.emit_output ctx (Hydration_forget { rpc_id })
  | Start { rpc_id }, Start_facts plan -> start ctx rpc_id plan
  | Start _, _ -> mistold __POS__ "Start"
  | Continue_scans, _ -> (
      match next_mempool_scan_request (Ctx.state ctx) with
      | Ok (Some request) -> Ctx.emit_action ctx (Scan_mempool { request })
      | Ok None -> ()
      | Error rpc_id ->
          Bug.condition ~fields:(rpc_field rpc_id) __POS__
            "wallet-send mempool scan readiness is inconsistent")
  | Persisted_page { request; result }, Page_facts { guard; spent } ->
      persisted_page ctx request result guard spent
  | Persisted_page _, _ -> mistold __POS__ "Persisted_page"
  | Scan_mempool { request }, Mempool_facts { guard; chunk } ->
      mempool_page ctx request guard chunk
  | Scan_mempool _, _ -> mistold __POS__ "Scan_mempool"
  | Proved { request_id; rpc_id; result }, Proved_facts { rpc_pending } ->
      proved ctx request_id rpc_id result rpc_pending
  | Proved _, _ -> mistold __POS__ "Proved"
  | Expired { deadline }, _ -> (
      let state, waiting = expired (Ctx.state ctx) deadline in
      Ctx.set_state ctx state;
      match waiting with
      | None -> ()
      | Some rpc_id ->
          Ctx.set_state ctx (fst (cancel state rpc_id));
          terminal_rejection ctx rpc_id timed_out)
  | Rejected { rpc_id; error }, _ ->
      Ctx.set_state ctx (release_owner (Ctx.state ctx) rpc_id);
      terminal_rejection ctx rpc_id error

let handle ctx (eff : effect_) _ =
  let service : services = Effect_ctx.service ctx in
  match eff with
  | Collect request -> service.collect request (Effect_ctx.reply ctx collected_message)
  | Prove request -> service.prove request (Effect_ctx.reply ctx proved_message)
  | Arm { deadline } ->
      let reply = Effect_ctx.reply ctx Timer.fired in
      Timer.after service.timer ~delay:answer_timeout reply deadline

let component : (State.t, services, action, effect_, output) Component.t =
  Component.make ~name:"wallet_send" ~actions:action_message ~effects:effect_message
    ~outputs:output_message ~reads:facts ~is_enabled ~reduce ~handle
    ~register:(fun r ->
      Registrar.event r collected_message (fun { request; result } port ->
          Port.emit_action port (Persisted_page { request; result }));
      Registrar.event r proved_message (fun { request_id; rpc_id; result } port ->
          Port.emit_action port (Proved { request_id; rpc_id; result }));
      Registrar.event r Timer.fired (fun (fired : Timer.fired) port ->
          Port.emit_action port (Expired { deadline = fired.request })))
    ()
