(* Facts: what a component is told about the rest of the application. Its
   parent's slot computes them from its own State, for each Action, just
   before the reducer runs, whatever route the Action took. The Rust port's
   tests/facts.rs. *)

open Causet

(* What the worker is told: the application's limit, and what the slot saw
   of the Action. *)
type limits = { limit : int; asked : int } [@@deriving debug]

let limits : limits Facts.t = Facts.declare ~pp:pp_limits "worker.limits"
let other_limits : limits Facts.t = Facts.declare ~pp:pp_limits "worker.limits"

type worker_action =
  | Take of int
  | Take_after_raise of int
      (** Reports an Output, then queues [Take]: the limit is raised in between. *)
  | Take_from_effect of int
  | Refused
  | Bad_facts  (** The slot's function reports a bug. *)
  | Panicking_facts  (** The slot's function raises. *)
  | Wrong_key  (** The reducer reads facts under a key of its own. *)
[@@deriving message ~name:"worker.action"]

type take_effect = Take_effect of int [@@deriving message ~name:"worker.effect"]
type raise_output = Raise_limit [@@deriving message ~name:"worker.raise"]
type asked = Asked of int [@@deriving message ~name:"worker.asked"]

type worker_state = limits list
(** The facts each reducer read, oldest first. *)

let worker : (worker_state, unit, worker_action, take_effect, raise_output) Component.t =
  Component.make ~name:"worker" ~actions:worker_action_message
    ~effects:take_effect_message ~outputs:raise_output_message ~reads:limits
    ~is_enabled:(fun _ action _ -> action <> Refused)
    ~reduce:(fun ctx action _ ->
      let facts = Ctx.facts ctx limits in
      if action = Wrong_key then ignore (Ctx.facts ctx other_limits);
      Ctx.update ctx (fun seen -> seen @ [ facts ]);
      match action with
      | Take_after_raise n ->
          Ctx.emit_output ctx Raise_limit;
          Ctx.emit_action ctx (Take n)
      | Take_from_effect n -> Ctx.emit_effect ctx (Take_effect n)
      | _ -> ())
    ~handle:(fun ctx (Take_effect n) _ -> ignore (Effect_ctx.dispatch ctx (Take n)))
    ~register:(fun r ->
      Registrar.event r asked_message (fun (Asked n) port ->
          Port.emit_action port (Take n)))
    ()

type app_state = {
  limit : int;
  worker : worker_state;
  spare : worker_state option;  (** Absent until created. *)
  caught : bool;  (** An inline call the reducer caught an exception of. *)
}

let empty = { limit = 0; worker = []; spare = None; caught = false }

type app_action =
  | Raise
  | Raise_and_call of int  (** Raises the limit, then calls the worker inline. *)
  | Send of int  (** Queues a call to the worker, with the limit raised in between. *)
  | Call_bad  (** Calls the worker inline with an Action whose facts go wrong. *)
  | Call_panicking
  | Catch_panicking  (** As [Call_panicking], and carries on. *)
[@@deriving message ~name:"app.action"]

let worker_slot = Child.make "worker" worker
let spare_slot = Child.make "spare" worker

let limits_of (app : app_state) action _ =
  let asked =
    match action with
    | Take n | Take_after_raise n | Take_from_effect n -> n
    | Refused -> failwith "facts computed for a refused Action"
    | Bad_facts ->
        Bug.condition __POS__ "odd facts";
        0
    | Panicking_facts -> failwith "no facts"
    | Wrong_key -> 0
  in
  { limit = app.limit; asked }

let app : (app_state, unit, app_action, never, never) Component.t =
  Component.make ~name:"app" ~actions:app_action_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun ctx action _ ->
      let raise_limit () = Ctx.update ctx (fun s -> { s with limit = s.limit + 1 }) in
      match action with
      | Raise -> raise_limit ()
      | Raise_and_call n ->
          raise_limit ();
          assert (Ctx.reduce_child ctx worker_slot (Take n) = Reduced);
          assert (Ctx.reduce_child ctx worker_slot Refused = (Refused : outcome))
      | Send n ->
          Ctx.emit_action ctx Raise;
          Ctx.to_child ctx worker_slot (Take n)
      | Call_bad -> ignore (Ctx.reduce_child ctx worker_slot Bad_facts)
      | Call_panicking -> ignore (Ctx.reduce_child ctx worker_slot Panicking_facts)
      | Catch_panicking ->
          let caught =
            match Ctx.reduce_child ctx worker_slot Panicking_facts with
            | _ -> false
            | exception Failure _ -> true
          in
          Ctx.update ctx (fun s -> { s with caught }))
    ~register:(fun r ->
      let raised _ Raise_limit port = Port.emit_action port Raise in
      Registrar.child r worker_slot
        ~lens:
          (Lens.field ~get:(fun s -> s.worker) ~set:(fun s worker -> { s with worker }))
        ~service:Fun.id ~facts:(Facts.bind limits limits_of) ~on_output:raised ();
      Registrar.child r spare_slot
        ~lens:
          (Lens.opt ~get:(fun s -> s.spare) ~set:(fun s w -> { s with spare = Some w }))
        ~service:Fun.id ~facts:(Facts.bind limits limits_of) ~on_output:raised ())
    ()

let start ?(state = empty) () =
  Store.start_exn
    ~clock:(Clock.Manual.clock (Clock.Manual.create 1_000))
    app ~state ~services:()

let app_mount store = Store.mount_exn store (Path.root app)
let worker_mount store = Store.mount_exn store (Path.child (Path.root app) worker_slot)

let dispatched =
  Alcotest.testable
    (fun f -> function
      | Ok Executed -> Format.pp_print_string f "executed"
      | Ok Disabled -> Format.pp_print_string f "disabled"
      | Ok Faulted -> Format.pp_print_string f "faulted"
      | Error (Faulted m) -> Format.fprintf f "fault: %s" m
      | Error _ -> Format.pp_print_string f "foreign")
    ( = )

let expect what expected actual = Alcotest.check dispatched what expected actual

let to_app store action =
  expect "app" (Ok Executed) (Store.dispatch_to store (app_mount store) action)

let to_worker store action = Store.dispatch_to store (worker_mount store) action

(* The [(limit, asked)] each of the worker's reducers read. *)
let seen store =
  List.map (fun (l : limits) -> (l.limit, l.asked)) (Store.state store).worker

let pairs = Alcotest.(list (pair int int))

let every_route_reads_facts_computed_as_its_reducer_runs () =
  let store, sink = start () in
  expect "outside" (Ok Executed) (to_worker store (Take 1));
  to_app store (Send 2) (* queued by the parent, the limit raised since *);
  to_app store (Raise_and_call 3) (* inline, after the parent's own change *);
  assert (Sink.try_send_to sink (worker_mount store) asked_message (Asked 4) = Ok ());
  assert (Store.drain_events store 8 = Ok 1) (* adapted from an Event *);
  expect "effect" (Ok Executed) (to_worker store (Take_from_effect 5));
  Alcotest.check pairs "seen"
    [ (0, 1); (1, 2); (2, 3); (2, 4); (2, 5); (2, 5) ]
    (seen store)

let a_component's_own_queued_action_reads_fresh_facts () =
  let store, _ = start () in
  expect "raise" (Ok Executed) (to_worker store (Take_after_raise 7));
  (* The Output raised the limit before the queued Action ran. *)
  Alcotest.check pairs "seen" [ (0, 7); (1, 7) ] (seen store)

let no_facts_are_computed_for_a_refused_action () =
  let store, _ = start () in
  (* [limits_of] raises on it. *)
  expect "refused" (Ok Disabled) (to_worker store Refused)

let no_facts_are_computed_for_an_absent_child () =
  let store, _ = start () in
  let spare = Store.mount_exn store (Path.child (Path.root app) spare_slot) in
  expect "absent" (Ok Disabled) (Store.dispatch_to store spare Panicking_facts)

let a_root_guard_runs_before_the_facts () =
  let registry = Registry.create () in
  Registry.root registry app;
  Registry.admit registry
    (Path.child (Path.root app) worker_slot)
    (fun (app : app_state) _ _ _ -> app.limit > 0);
  let store, _ =
    Store.open_protocol
      (Result.get_ok (Registry.freeze registry))
      ~state:empty ~services:()
  in
  let log = Observe.Trace_log.create () in
  Store.add_observer store (Observe.Trace_log.observer log);
  expect "guarded" (Ok Disabled) (to_worker store Panicking_facts);
  Alcotest.(check bool)
    "by the root guard" true
    (List.map (fun (r : Observe.Refusal_entry.t) -> r.by) (Observe.Trace_log.refusals log)
    = [ Root_guard ]);
  to_app store Raise;
  expect "admitted" (Ok Executed) (to_worker store (Take 4));
  Alcotest.check pairs "told" [ (1, 4) ] (seen store)

let phase_name = function
  | Observe.Facts -> "Facts"
  | Reducer -> "Reducer"
  | Observer Start -> "Observer(Start)"
  | Observer Inline -> "Observer(Inline)"
  | _ -> "another"

(* What observers are told, in order. *)
let told store =
  let lines = ref [] in
  let push line = lines := line :: !lines in
  Store.add_observer store
    {
      Observe.none with
      action_start = (fun e _ -> push (Printf.sprintf "%d %s starts" e.meta.id e.kind));
      inline_action = (fun i _ -> push (Printf.sprintf "%d %s inline" i.within i.kind));
      facts = (fun i -> push (Format.asprintf "%d %s %t" i.at i.path i.pp));
      fault =
        (fun i ->
          push
            (Printf.sprintf "fault %d %s %s" (Option.get i.at) (phase_name i.phase)
               i.message));
    };
  fun () -> List.rev !lines

let lines = Alcotest.(list string)

let observers_are_told_the_facts_after_the_action_and_before_the_reducer () =
  let store, _ = start () in
  let told = told store in
  expect "take" (Ok Executed) (to_worker store (Take 1));
  to_app store (Raise_and_call 2);
  Alcotest.check lines "told"
    [
      "1 worker.take starts";
      "1 /worker Limits { limit: 0, asked: 1 }";
      "2 app.raise_and_call starts";
      "2 worker.take inline";
      "2 /worker Limits { limit: 1, asked: 2 }";
    ]
    (told ())

let a_raise_in_the_facts_callback_is_that_boundary's () =
  let raising () =
    let store, _ = start () in
    Store.add_observer store { Observe.none with facts = (fun _ -> failwith "observer") };
    (store, told store)
  in
  let store, told_ = raising () in
  expect "queued" (Error (Faulted "observer")) (to_worker store (Take 1));
  Alcotest.(check string)
    "start" "fault 1 Observer(Start) observer"
    (List.hd (List.rev (told_ ())));
  let store, told_ = raising () in
  expect "inline" (Error (Faulted "observer"))
    (Store.dispatch_to store (app_mount store) (Raise_and_call 1));
  Alcotest.(check string)
    "inline" "fault 1 Observer(Inline) observer"
    (List.hd (List.rev (told_ ())))

let a_bug_report_in_a_facts_function_is_placed_at_the_parent () =
  let store, _ = start () in
  let log = Observe.Bug_log.create () in
  Store.add_observer store (Observe.Bug_log.observer log);
  expect "queued" (Ok Executed) (to_worker store Bad_facts);
  to_app store Call_bad (* the same inline *);
  let places =
    List.map
      (fun (r : Observe.Bug_report.t) ->
        let p = Option.get r.place in
        Printf.sprintf "%s %s %d" (phase_name p.phase) p.path (Option.get p.at))
      (Observe.Bug_log.reports log)
  in
  Alcotest.check lines "places" [ "Facts / 1"; "Facts / 2" ] places

let an_exception_in_a_facts_function_faults_an_execution_observers_saw_start () =
  let store, _ = start () in
  let told = told store in
  expect "faults" (Error (Faulted "no facts")) (to_worker store Panicking_facts);
  Alcotest.check lines "told"
    [ "1 worker.panicking_facts starts"; "fault 1 Facts no facts" ]
    (told ());
  Alcotest.check pairs "the reducer never ran" [] (seen store)

let an_exception_in_an_inline_child's_facts_is_its_caller's () =
  let store, _ = start () in
  to_app store Catch_panicking;
  Alcotest.(check bool) "caught" true (Store.state store).caught;
  Alcotest.check pairs "the reducer never ran" [] (seen store);
  let told = told store in
  expect "faults" (Error (Faulted "no facts"))
    (Store.dispatch_to store (app_mount store) Call_panicking);
  Alcotest.(check string)
    "the caller's" "fault 2 Reducer no facts"
    (List.hd (List.rev (told ())))

let facts_are_read_under_their_own_key () =
  let store, _ = start () in
  expect "another key"
    (Error (Faulted "causet: facts read under worker.limits, another key than supplied"))
    (to_worker store Wrong_key)

(* ------------------------------------------------------------------------ *)
(* Registration *)

(* A root of the State of [app] with one slot, bound by [bind]. *)
let host bind : (app_state, unit, app_action, never, never) Component.t =
  Component.make ~name:"host" ~actions:app_action_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun _ _ _ -> ())
    ~register:bind ()

let problems comp =
  let registry = Registry.create () in
  Registry.root registry comp;
  match Registry.freeze registry with Ok _ -> [] | Error problems -> problems

let check_problem comp problem message =
  Alcotest.(check bool) "the problem" true (problems comp = [ problem ]);
  Alcotest.(check string) "in words" message (problem_message problem)

let worker_lens =
  Lens.field ~get:(fun s -> s.worker) ~set:(fun s worker -> { s with worker })

let freeze_reports_a_slot_that_binds_no_facts () =
  let comp =
    host (fun r ->
        Registrar.child r (Child.make "worker" worker) ~lens:worker_lens ~service:Fun.id
          ~on_output:(fun _ _ _ -> ())
          ())
  in
  check_problem comp (No_facts "/worker") "/worker reads facts but no slot binds them"

let freeze_reports_facts_bound_under_another_key () =
  let comp =
    host (fun r ->
        Registrar.child r (Child.make "worker" worker) ~lens:worker_lens ~service:Fun.id
          ~facts:(Facts.bind other_limits limits_of)
          ~on_output:(fun _ _ _ -> ())
          ())
  in
  check_problem comp
    (Other_facts { path = "/worker"; reads = "worker.limits"; bound = "worker.limits" })
    "/worker reads the facts worker.limits but its slot binds worker.limits"

(* Reads facts and does not say so. *)
let silent : (worker_state, unit, app_action, never, never) Component.t =
  Component.make ~name:"silent" ~actions:app_action_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun ctx _ _ -> Ctx.set_state ctx [ Ctx.facts ctx limits ])
    ()

let silent_slot () = Child.make "silent" silent

let freeze_reports_facts_bound_for_a_component_that_does_not_declare_them () =
  let comp =
    host (fun r ->
        Registrar.child r (silent_slot ()) ~lens:worker_lens
          ~facts:(Facts.bind limits (fun _ _ _ -> { limit = 1; asked = 1 }))
          ())
  in
  check_problem comp (Undeclared_facts "/silent")
    "/silent is given facts but does not declare that it reads them (~reads)"

let facts_neither_declared_nor_bound_fault_at_the_first_read () =
  let comp = host (fun r -> Registrar.child r (silent_slot ()) ~lens:worker_lens ()) in
  let store, _ = Store.start_exn comp ~state:empty ~services:() in
  let mount = Store.mount_exn store (Path.child (Path.root comp) (silent_slot ())) in
  match Store.dispatch_to store mount Raise with
  | Error (Faulted message) ->
      Alcotest.(check string)
        "message"
        "causet: no facts worker.limits to read: never supplied (~reads and ~facts, or \
         Harness.facts)"
        message
  | _ -> Alcotest.fail "read facts from nowhere"

let freeze_reports_a_root_that_reads_facts () =
  let rootless : (unit, unit, app_action, never, never) Component.t =
    Component.make ~name:"rootless" ~actions:app_action_message ~effects:Message.never
      ~outputs:Message.never ~reads:limits
      ~reduce:(fun _ _ _ -> ())
      ()
  in
  check_problem rootless (No_facts "/") "/ reads facts but no slot binds them"

(* ------------------------------------------------------------------------ *)
(* The harness *)

let a_harness_supplies_each_reducer's_facts () =
  let h = Harness.create () in
  let facts limit = { limit; asked = 0 } in
  Harness.facts h limits (facts 8);
  let state, _ = Harness.reduce h worker [] (Take 1) in
  (* A refusal runs no reducer: the facts wait for the next. *)
  Harness.facts h limits (facts 9);
  assert (Harness.dispatch h worker state Refused = Error `Disabled);
  let state, _ = Result.get_ok (Harness.dispatch h worker state (Take 1)) in
  Alcotest.(check bool) "seen" true (state = [ facts 8; facts 9 ]);
  match Harness.reduce h worker state (Take 1) with
  | _ -> Alcotest.fail "facts used twice"
  | exception Invalid_argument _ -> ()

let () =
  let t name f = Alcotest.test_case name `Quick f in
  Alcotest.run "facts"
    [
      ( "facts",
        [
          t "every route reads facts computed as its reducer runs"
            every_route_reads_facts_computed_as_its_reducer_runs;
          t "a component's own queued Action reads fresh facts"
            a_component's_own_queued_action_reads_fresh_facts;
          t "no facts are computed for a refused Action"
            no_facts_are_computed_for_a_refused_action;
          t "no facts are computed for an absent child"
            no_facts_are_computed_for_an_absent_child;
          t "a root guard runs before the facts" a_root_guard_runs_before_the_facts;
          t "facts are read under their own key" facts_are_read_under_their_own_key;
        ] );
      ( "observers",
        [
          t "observers are told the facts after the Action and before the reducer"
            observers_are_told_the_facts_after_the_action_and_before_the_reducer;
          t "a raise in the facts callback is that boundary's"
            a_raise_in_the_facts_callback_is_that_boundary's;
          t "a bug report in a facts function is placed at the parent"
            a_bug_report_in_a_facts_function_is_placed_at_the_parent;
          t "an exception in a facts function faults an execution observers saw start"
            an_exception_in_a_facts_function_faults_an_execution_observers_saw_start;
          t "an exception in an inline child's facts is its caller's"
            an_exception_in_an_inline_child's_facts_is_its_caller's;
        ] );
      ( "registration",
        [
          t "freeze reports a slot that binds no facts"
            freeze_reports_a_slot_that_binds_no_facts;
          t "freeze reports facts bound under another key"
            freeze_reports_facts_bound_under_another_key;
          t "freeze reports facts bound for a component that does not declare them"
            freeze_reports_facts_bound_for_a_component_that_does_not_declare_them;
          t "facts neither declared nor bound fault at the first read"
            facts_neither_declared_nor_bound_fault_at_the_first_read;
          t "freeze reports a root that reads facts"
            freeze_reports_a_root_that_reads_facts;
        ] );
      ( "harness",
        [
          t "a harness supplies each reducer's facts"
            a_harness_supplies_each_reducer's_facts;
        ] );
    ]
