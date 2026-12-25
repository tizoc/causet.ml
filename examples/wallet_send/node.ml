(* The light node around wallet send: the root component, which holds the
   rest of the node (the RPC requests, the chain's UTXO root, the mempool),
   reads it to tell its children what they need of it ([send_facts], a
   hydration's peers and mempool spends), answers RPCs, and lowers its
   children's Outputs: into its own Actions where it has something to decide
   or record, straight to a sibling where it does not. Its children are
   wallet send, partial-ledger sync (which hydrates a send that lacks data)
   and the network layer, [Peers]. *)

open Causet
open Domain
open State
module W = Send
module L = Partial_ledger
module P = Peers

(* An RPC's progress, as far as wallet send is concerned. *)
type rpc_status = Pending | Syncing  (** Waiting for wallet-spend hydration. *)
[@@deriving debug]

type rpc_request = { req : send_request; status : rpc_status } [@@deriving debug]

(* A hydration a send waits for, by its query. *)
type awaited_hydration = { rpc_id : rpc_id; query : Request_id.t } [@@deriving debug]

type state = {
  rpc : rpc_request Rpc_map.t;
      (** Pending wallet-send RPCs; answered ones are removed. *)
  chain_root : root;  (** The best tip's UTXO root. *)
  mempool : Mempool.t;
  wallet_send : State.t;
  ledger : L.state;  (** Partial-ledger sync: probes, the wallet cache, hydrations. *)
  peers : P.state;
  deadlines : awaited_hydration Pending.t;
      (** A deadline for every hydration a send waits for, by the deadline's own ID: armed
          as it begins, cleared as it ends. Wallet send keeps its own for pages and
          proofs, and can be waiting for one of those too (a hydration query still out
          while a restarted collection reads pages). *)
}

let create tip root =
  {
    rpc = Rpc_map.empty;
    chain_root = root;
    mempool = Mempool.create tip root;
    wallet_send = State.empty;
    ledger = L.empty;
    peers = P.empty;
    deadlines = Pending.empty;
  }

(* Whether the send's hydration is probing or storing. *)
let hydrating state rpc_id =
  match Rpc_map.find_opt rpc_id state.ledger.hydrations with
  | Some { stage = Probing _ | Storing _; _ } -> true
  | _ -> false

(* Whether the RPC is still waiting for its answer. *)
let rpc_pending state rpc_id = Rpc_map.mem rpc_id state.rpc

(* The children's invariants; that every hydration deadline is for one a send
   still waits for; that no send works while its hydration probes or stores;
   and that every probe out is a request the network has outstanding. *)
let invariants state =
  let ( let* ) = Result.bind in
  let* () = State.invariants state.wallet_send in
  let* () = L.invariants state.ledger in
  let* () = P.invariants state.peers in
  let* () =
    let ended { rpc_id; query } = L.hydration_query state.ledger rpc_id <> Some query in
    match List.find_opt ended (Pending.values state.deadlines) with
    | Some awaited ->
        Error
          (Format.asprintf "a deadline outlived its hydration: %a" pp_awaited_hydration
             awaited)
    | None -> Ok ()
  in
  let* () =
    match List.find_opt (hydrating state) (working state.wallet_send) with
    | Some rpc_id ->
        Error (Format.asprintf "%a works while its hydration is out" pp_rpc_id rpc_id)
    | None -> Ok ()
  in
  List.fold_left
    (fun result (job, (probe : L.job)) ->
      let* () = result in
      match probe.phase with
      | L.Pending { request_id } ->
          let (L.Job_id j) = job in
          let outstanding =
            Option.map
              (fun (o : P.outstanding) -> (o.peer, o.correlation))
              (Request_map.find_opt request_id state.peers.outstanding)
          in
          if outstanding = Some (probe.peer, P.Correlation j) then Ok ()
          else
            Error
              (Format.asprintf "%a waits on %a, which the network does not have out"
                 L.pp_job_id job Request_id.pp request_id)
      | _ -> Ok ())
    (Ok ())
    (L.Job_map.bindings state.ledger.jobs)

(* ------------------------------------------------------------------------ *)
(* The node's Services: the RPC transport, and its children's: wallet send's
   UTXO database and prover, partial-ledger sync's network, verifier and
   stores. Each answers through the Event it is given a Reply for. *)

(* The Services of every component of the node. Its children each see the
   part that is theirs. *)
type services = {
  collect : collect_request -> W.collected reply -> unit;
      (** The UTXO database: reads the proved UTXOs partial-ledger sync stored. *)
  prove : prove_request -> W.proved reply -> unit;
  respond : rpc_id -> send_response -> unit;
  send : P.peer_id -> Request_id.t -> Ledger.probe_request -> P.wire_answer reply -> unit;
  verify :
    L.job_id ->
    P.peer_id ->
    Request_id.t ->
    Ledger.probe_request ->
    Ledger.probe_response ->
    L.verify_done reply ->
    unit;
  store_cache :
    rpc_id -> Request_id.t -> root -> int list -> int list -> L.stored reply -> unit;
  store_partial :
    rpc_id -> Request_id.t -> root -> (int * utxo) list -> L.stored reply -> unit;
  timer : Timer.t;
      (** The answer deadlines, the network's timeouts, hydration's retries. *)
}

let send_services (s : services) : W.services =
  { collect = s.collect; prove = s.prove; timer = s.timer }

let peers_services (s : services) : P.services = { send = s.send; timer = s.timer }

let ledger_services (s : services) : L.services =
  {
    verify = s.verify;
    store_cache = s.store_cache;
    store_partial = s.store_partial;
    timer = s.timer;
  }

(* ------------------------------------------------------------------------ *)
(* The root *)

type action =
  | Send of { rpc_id : rpc_id; req : send_request }
      (** A wallet-send RPC arrives, and wallet send starts on it. *)
  | Cancel of { rpc_id : rpc_id }
  | Check_timeouts  (** The heartbeat. *)
  | Expired of { deadline : Request_id.t }
      (** A hydration's deadline fired: if its send still waits on it, the send gives up.
      *)
  | Hydration_query of { rpc_id : rpc_id; anchor_root : root; selection_error : string }
      (** Lowered from wallet send, as [Submit] and [Respond] are. *)
  | Hydration_began of { rpc_id : rpc_id; query : Request_id.t }
      (** Lowered from partial-ledger sync: a hydration began, or ended. *)
  | Hydration_ended of {
      rpc_id : rpc_id;
      error : string option;  (** Why it cannot be tried again, if it cannot. *)
    }
  | Submit of submitted_tx
  | Respond of { rpc_id : rpc_id; response : send_response }
  | Mempool_tx of { inputs : commitment list; outputs : utxo list }
      (** The world: a transaction enters the mempool, a new tip, the mempool alone moving
          to a new tip, an RPC whose client went away unanswered. *)
  | New_tip of { tip : block_hash; root : root }
  | Mempool_tip of { tip : block_hash }
  | Rpc_gone of { rpc_id : rpc_id }
      (** Test only: drops an RPC without answering it, which the node itself never does.
      *)
[@@deriving message ~name:"node.action"]

type effect_ =
  | Respond of { rpc_id : rpc_id; response : send_response }
  | Arm of { deadline : Request_id.t }
[@@deriving message ~name:"node.effect"]

let wallet_send_slot = Child.make "wallet_send" W.component
let ledger_slot = Child.make "ledger" L.component
let peers_slot = Child.make "peers" P.component

type ctx = (state, services, action, effect_, never) Ctx.t

(* What [Start] will do, read from the node. *)
let plan_start state rpc_id time : W.start_plan =
  match Rpc_map.find_opt rpc_id state.rpc with
  | None ->
      Bug.condition ~fields:(rpc_field rpc_id) __POS__
        "rpc not found in wallet-send start";
      Noop
  | Some rpc ->
      let req = rpc.req in
      (* One send per owner: a concurrent send is rejected rather than given
         its own inputs. *)
      if not (owner_is_available state.wallet_send rpc_id req.from) then
        Reject
          {
            error =
              Format.asprintf "wallet send already pending for owner %a" pp_owner req.from;
            req;
          }
      else if req.amount = 0 then
        Reject { req; error = "amount must be greater than zero" }
      else if checked_add req.amount (Option.value req.fee ~default:0) = None then
        Reject { req; error = "amount+fee overflow" }
      else
        Collect_plan
          {
            anchor_root = state.chain_root;
            timestamp_ms = time / 1_000_000;
            mempool_cursor = Mempool.begin_owned_scan state.mempool req.from;
            req;
          }

(* Whether a collection may go on, read from the node. *)
let collection_guard state rpc_id request_id : W.collection_guard =
  match Rpc_map.find_opt rpc_id state.rpc with
  | None -> Guard_noop
  | Some rpc -> (
      if not (collection_matches_rpc_request state.wallet_send rpc_id request_id rpc.req)
      then Guard_noop
      else
        match collection_pins state.wallet_send rpc_id request_id with
        | None -> Guard_noop
        | Some (anchor_root, cursor) ->
            if
              state.chain_root <> anchor_root
              || Mempool.tip_root state.mempool <> anchor_root
              || Result.is_error (Mempool.validate_cursor state.mempool cursor)
            then Retry
            else Guard_continue)

(* A hydration query, with what partial-ledger sync cannot read itself: the
   send's owner and amount, whether it is pending, the peers serving its
   anchor root, and which of the owner's known UTXOs the mempool spends. *)
let hydration_query state rpc_id anchor_root selection_error : L.action =
  let rpc = Rpc_map.find_opt rpc_id state.rpc in
  let owner, required =
    match rpc with
    | None -> (Owner 0, 0)
    | Some rpc ->
        let fee = Option.value rpc.req.fee ~default:0 in
        (rpc.req.from, saturating_add rpc.req.amount fee)
  in
  let spent =
    match Owner_map.find_opt owner state.ledger.cache with
    | None -> Commitment_set.empty
    | Some entries ->
        Int_map.fold
          (fun _ (entry : L.cache_entry) s ->
            if Mempool.has_spend state.mempool entry.commitment then
              Commitment_set.add entry.commitment s
            else s)
          entries Commitment_set.empty
  in
  Query
    {
      rpc_id;
      anchor_root;
      selection_error;
      owner;
      required;
      rpc_pending = rpc <> None;
      serving = P.serving state.peers anchor_root;
      spent;
    }

(* What wallet send's own State cannot say of a start. Not while the send's
   probe is out or its results are being stored: a collection started then
   would outlive the hydration, whose own retry would then be refused. *)
let may_send state (action : W.action) _ =
  match action with
  | Start { rpc_id } -> rpc_pending state rpc_id && not (hydrating state rpc_id)
  | _ -> true

(* What wallet send is told of the rest of the node. *)
let send_facts state (action : W.action) now : W.facts =
  match action with
  | Start { rpc_id } -> Start_facts (plan_start state rpc_id now)
  | Persisted_page { request; result } ->
      let guard = collection_guard state request.rpc_id request.request_id in
      let spent =
        match result with
        | Ok chunk
          when guard = Guard_continue
               && Result.is_ok (validate_persisted_chunk request chunk) ->
            List.fold_left
              (fun s (c, _) ->
                if Mempool.has_spend state.mempool c then Commitment_set.add c s else s)
              Commitment_set.empty chunk.utxos
        | _ -> Commitment_set.empty
      in
      Page_facts { guard; spent }
  | Scan_mempool { request } ->
      let guard = collection_guard state request.rpc_id request.request_id in
      let chunk =
        if guard = Guard_continue then
          Some
            (Mempool.owned_outputs_chunk state.mempool request.cursor
               request.max_scan_positions request.max_matches)
        else None
      in
      Mempool_facts { guard; chunk }
  | Proved { rpc_id; _ } -> Proved_facts { rpc_pending = rpc_pending state rpc_id }
  | Cancel _ | Continue_scans | Expired _ | Rejected _ -> Nothing

(* A send's hydration ended: its deadline goes. *)
let hydration_ended state rpc_id =
  {
    state with
    deadlines = Pending.retain (fun _ awaited -> awaited.rpc_id <> rpc_id) state.deadlines;
  }

let is_enabled state (action : action) _ =
  match action with
  | Send { rpc_id; _ } -> not (Rpc_map.mem rpc_id state.rpc)
  | Cancel { rpc_id } -> has_work state.wallet_send rpc_id
  | _ -> true

let reduce (ctx : ctx) (action : action) _ =
  let state = Ctx.state ctx in
  match action with
  | Send { rpc_id; req } ->
      Ctx.set_state ctx
        { state with rpc = Rpc_map.add rpc_id { req; status = Pending } state.rpc };
      Ctx.to_child ctx wallet_send_slot (Start { rpc_id })
  | Cancel { rpc_id } ->
      (* Nothing of the cancelled work is awaited any more. *)
      Ctx.set_state ctx (hydration_ended state rpc_id);
      ignore (Ctx.reduce_child ctx wallet_send_slot (Cancel { rpc_id }))
  | Check_timeouts -> Ctx.to_child ctx wallet_send_slot Continue_scans
  | Expired { deadline } -> (
      match Pending.take deadline state.deadlines with
      (* A hydration that ended in time cleared its deadline: stale. *)
      | None -> ()
      | Some ({ rpc_id; query }, deadlines) ->
          Ctx.set_state ctx { state with deadlines };
          if L.hydration_query state.ledger rpc_id = Some query then (
            ignore (Ctx.reduce_child ctx wallet_send_slot (Cancel { rpc_id }));
            Ctx.emit_action ctx (Respond { rpc_id; response = rejected W.timed_out })))
  | Hydration_query { rpc_id; anchor_root; selection_error } ->
      let query = hydration_query state rpc_id anchor_root selection_error in
      ignore (Ctx.reduce_child ctx ledger_slot query)
  (* The send is syncing, and waits for the hydration at most
     [W.answer_timeout]. *)
  | Hydration_began { rpc_id; query } ->
      let deadline = Ctx.new_request ctx in
      let syncing = Option.map (fun rpc -> { rpc with status = Syncing }) in
      Ctx.set_state ctx
        {
          state with
          rpc = Rpc_map.update rpc_id syncing state.rpc;
          deadlines = Pending.add deadline { rpc_id; query } state.deadlines;
        };
      Ctx.emit_effect ctx (Arm { deadline })
  | Hydration_ended { rpc_id; error } ->
      Ctx.set_state ctx (hydration_ended state rpc_id);
      if rpc_pending state rpc_id then
        Ctx.to_child ctx wallet_send_slot
          (match error with
          | None -> Start { rpc_id }
          | Some error -> Rejected { rpc_id; error })
  | Submit tx ->
      Ctx.set_state ctx { state with mempool = Mempool.submit state.mempool tx }
  (* The answer finishes the RPC: the request goes, and wallet send is told
     to cancel whatever it still holds for it. *)
  | Respond { rpc_id; response } ->
      let state = hydration_ended state rpc_id in
      if Rpc_map.mem rpc_id state.rpc then (
        Ctx.set_state ctx { state with rpc = Rpc_map.remove rpc_id state.rpc };
        Ctx.emit_effect ctx (Respond { rpc_id; response });
        Ctx.emit_action ctx (Cancel { rpc_id }))
      else Ctx.set_state ctx state
  | Mempool_tx { inputs; outputs } ->
      Ctx.set_state ctx
        { state with mempool = Mempool.accept state.mempool inputs outputs }
  | New_tip { tip; root } ->
      let mempool = Mempool.with_tip_root (Mempool.set_tip state.mempool tip) root in
      Ctx.set_state ctx { state with chain_root = root; mempool }
  | Mempool_tip { tip } ->
      Ctx.set_state ctx { state with mempool = Mempool.set_tip state.mempool tip }
  | Rpc_gone { rpc_id } ->
      Ctx.set_state ctx { state with rpc = Rpc_map.remove rpc_id state.rpc }

let handle ctx (eff : effect_) _ =
  let service : services = Effect_ctx.service ctx in
  match eff with
  | Respond { rpc_id; response } -> service.respond rpc_id response
  | Arm { deadline } ->
      let reply = Effect_ctx.reply ctx Timer.fired in
      Timer.after service.timer ~delay:W.answer_timeout reply deadline

let lower_wallet_send _ (output : W.output) port =
  match output with
  | Hydration_query { rpc_id; anchor_root; selection_error } ->
      Port.emit_action port (Hydration_query { rpc_id; anchor_root; selection_error })
  | Hydration_forget { rpc_id } -> Port.to_child port ledger_slot (Forget { rpc_id })
  | Submit tx -> Port.emit_action port (Submit tx)
  | Respond { rpc_id; response } -> Port.emit_action port (Respond { rpc_id; response })

let lower_ledger _ (output : L.output) port =
  match output with
  | Request { job = Job_id j; peer; request } ->
      Port.to_child port peers_slot
        (Request { peer; correlation = Correlation j; request })
  | Syncing { rpc_id; query } -> Port.emit_action port (Hydration_began { rpc_id; query })
  | Retry { rpc_id } -> Port.emit_action port (Hydration_ended { rpc_id; error = None })
  | Rejected { rpc_id; error } ->
      Port.emit_action port (Hydration_ended { rpc_id; error = Some error })

(* The network's answers are partial-ledger sync's. *)
let lower_peers _ (output : P.output) port =
  Port.to_child port ledger_slot
    (match output with
    | Started { correlation = Correlation c; peer; request_id; request } ->
        L.Started { job = Job_id c; peer; request_id; request }
    | Answered { correlation = Correlation c; peer; request_id; answer } ->
        Answered { job = Job_id c; peer; request_id; answer }
    | Failed { correlation = Correlation c; peer; request_id; error } ->
        Failed { job = Job_id c; peer; request_id; error }
    | Refused { correlation = Correlation c; peer } -> Refused { job = Job_id c; peer }
    | Gone { peer } -> Peer_gone { peer })

let component : (state, services, action, effect_, never) Component.t =
  Component.make ~name:"node" ~actions:action_message ~effects:effect_message
    ~outputs:Message.never ~is_enabled ~reduce ~handle
    ~register:(fun r ->
      Registrar.child r wallet_send_slot
        ~lens:
          (Lens.field
             ~get:(fun s -> s.wallet_send)
             ~set:(fun s wallet_send -> { s with wallet_send }))
        ~service:send_services ~guard:may_send
        ~facts:(Facts.bind W.facts send_facts)
        ~on_output:lower_wallet_send ();
      Registrar.child r ledger_slot
        ~lens:
          (Lens.field ~get:(fun s -> s.ledger) ~set:(fun s ledger -> { s with ledger }))
        ~service:ledger_services ~on_output:lower_ledger ();
      Registrar.child r peers_slot
        ~lens:(Lens.field ~get:(fun s -> s.peers) ~set:(fun s peers -> { s with peers }))
        ~service:peers_services ~on_output:lower_peers ();
      Registrar.event r Timer.fired (fun (fired : Timer.fired) port ->
          Port.emit_action port (Expired { deadline = fired.request })))
    ()
