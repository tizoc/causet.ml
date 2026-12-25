(* [Port.to_child]: a lowerer or an Event adapter sends an Action straight
   to a child of the port's component. It takes its place in the queue,
   carries the Output's or Event's origin, and passes the child's checks as
   any queued Action does. The Rust port's tests/port_to_child.rs. *)

open Causet

type kid_action =
  | Tell of int  (** Emits its Action, an Output, then another Action. *)
  | Note of int
[@@deriving message ~name:"kid.action"]

type told = Told of int [@@deriving message ~name:"kid.output"]

let kid : (int list, unit, kid_action, never, told) Component.t =
  Component.make ~name:"kid" ~actions:kid_action_message ~effects:Message.never
    ~outputs:told_message
    ~is_enabled:(fun _ action _ -> action <> Note 13)
    ~reduce:(fun ctx action _ ->
      match action with
      | Tell n ->
          Ctx.emit_action ctx (Note 100);
          Ctx.emit_output ctx (Told n);
          Ctx.emit_action ctx (Note 200)
      | Note n -> Ctx.update ctx (fun s -> s @ [ n ]))
    ()

type counted = Counted of int [@@deriving message ~name:"app.action"]
type heard = Heard of int [@@deriving message ~name:"app.heard"]

(* Never mounted. *)
let other : (int, unit, counted, never, never) Component.t =
  Component.make ~name:"other" ~actions:counted_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun _ _ _ -> ())
    ()

type app_state = {
  closed : bool;
  counted : int list;
  a : int list;
  b : int list;
  c : int list option;  (** Absent until created. *)
}

let empty = { closed = false; counted = []; a = []; b = []; c = None }

(* Counted, it calls [a] inline. *)
let inline = 99
let a_slot = Child.make "a" kid
let b_slot = Child.make "b" kid
let c_slot = Child.make "c" kid

(* [c]'s name, for a component [c] does not hold. *)
let mistyped = Child.make "c" other

(* Never bound. *)
let lost = Child.make "lost" kid

let app : (app_state, unit, counted, never, never) Component.t =
  Component.make ~name:"app" ~actions:counted_message ~effects:Message.never
    ~outputs:Message.never
    ~reduce:(fun ctx (Counted n) _ ->
      Ctx.update ctx (fun s -> { s with counted = s.counted @ [ n ] });
      (* Its Output is lowered inside this call. *)
      if n = inline then ignore (Ctx.reduce_child ctx a_slot (Tell 1)))
    ~register:(fun r ->
      (* What [a] tells goes to its sibling, before and after the parent. *)
      Registrar.child r a_slot
        ~lens:(Lens.field ~get:(fun s -> s.a) ~set:(fun s a -> { s with a }))
        ~on_output:(fun _ (Told n) port ->
          Port.to_child port b_slot (Note n);
          Port.emit_action port (Counted n);
          Port.to_child port b_slot (Note (n + 1)))
        ();
      Registrar.child r b_slot
        ~lens:(Lens.field ~get:(fun s -> s.b) ~set:(fun s b -> { s with b }))
        ~guard:(fun app _ _ -> not app.closed)
        ~on_output:(fun _ _ _ -> ())
        ();
      Registrar.child r c_slot
        ~lens:(Lens.opt ~get:(fun s -> s.c) ~set:(fun s c -> { s with c = Some c }))
        ~on_output:(fun _ _ _ -> ())
        ();
      Registrar.event r heard_message (fun (Heard n) port ->
          match n with
          | 0 -> Port.to_child port lost (Note n)
          | 1 -> Port.to_child port mistyped (Counted n)
          | 2 -> Port.to_child port c_slot (Note n)
          | _ -> Port.to_child port b_slot (Note n)))
    ()

type fixture = {
  store : (app_state, unit) Store.t;
  sink : sink;
  log : Observe.Trace_log.log;
}

let fixture state =
  let store, sink =
    Store.start_exn
      ~clock:(Clock.Manual.clock (Clock.Manual.create 1_000))
      app ~state ~services:()
  in
  let log = Observe.Trace_log.create () in
  Store.add_observer store (Observe.Trace_log.observer log);
  { store; sink; log }

let tell f n =
  let a = Store.mount_exn f.store (Path.child (Path.root app) a_slot) in
  ignore (Store.dispatch_exn f.store a (Tell n))

let hear f n =
  let mount = Store.mount_exn f.store (Path.root app) in
  assert (Sink.try_send_to f.sink mount heard_message (Heard n) = Ok ());
  Store.drain_events f.store 8

let trace f = Observe.Trace_log.entries f.log
let ints = Alcotest.(list int)

let a_lowered_action_reaches_a_sibling_in_queue_order () =
  let f = fixture empty in
  tell f 7;
  Alcotest.check ints "a" [ 100; 200 ] (Store.state f.store).a;
  Alcotest.check ints "b" [ 7; 8 ] (Store.state f.store).b;
  Alcotest.(check (list string))
    "order"
    [
      "/a kid.tell";
      "/a kid.note";
      "/b kid.note";
      "/ app.counted";
      "/b kid.note";
      "/a kid.note";
    ]
    (List.map (fun (e : Observe.Trace_entry.t) -> e.path ^ " " ^ e.kind) (trace f))

let everything_one_output_lowers_to_shares_its_origin () =
  let f = fixture empty in
  tell f 7;
  let trace = trace f in
  let a =
    Protocol.instance_of (Store.mount_exn f.store (Path.child (Path.root app) a_slot))
  in
  List.iteri
    (fun i entry ->
      let origin = Option.get (List.nth trace entry).Observe.Trace_entry.origin in
      Alcotest.(check int) "causal" (List.hd trace).id origin.causal;
      Alcotest.(check int64) "the child that reported the Output" a origin.component;
      Alcotest.(check int) "emission" 1 origin.emission_ordinal;
      Alcotest.(check int) "lowering" i origin.lowering_ordinal)
    [ 2; 3; 4 ]

let an_adapter_reaches_a_child () =
  let f = fixture empty in
  assert (hear f 5 = Ok 1);
  Alcotest.check ints "b" [ 5 ] (Store.state f.store).b;
  Alcotest.check ints "nothing forwarded it" [] (Store.state f.store).counted;
  match trace f with
  | [ event; note ] ->
      Alcotest.(check string) "path" "/b" note.path;
      Alcotest.(check int) "causal" event.id note.causal
  | _ -> Alcotest.fail "expected two executions"

let check_refusal f path by =
  match Observe.Trace_log.refusals f.log with
  | [ { path = p; by = b; sent = Queued _; _ } ] ->
      Alcotest.(check string) "path" path p;
      Alcotest.(check bool) "by" true (b = by)
  | _ -> Alcotest.fail "expected one queued Action refused"

let the_child's_checks_still_run () =
  let f = fixture empty in
  assert (hear f 13 = Ok 1);
  check_refusal f "/b" Component;
  let f = fixture { empty with closed = true } in
  assert (hear f 5 = Ok 1);
  check_refusal f "/b" Guard;
  Alcotest.check ints "b" [] (Store.state f.store).b

let an_absent_child_refuses () =
  let f = fixture empty in
  assert (hear f 2 = Ok 1);
  check_refusal f "/c" Absent;
  let f = fixture { empty with c = Some [] } in
  assert (hear f 2 = Ok 1);
  Alcotest.(check (option ints)) "c" (Some [ 2 ]) (Store.state f.store).c

let an_inline_child's_output_is_lowered_to_a_sibling () =
  let f = fixture empty in
  let mount = Store.mount_exn f.store (Path.root app) in
  ignore (Store.dispatch_exn f.store mount (Counted inline));
  Alcotest.check ints "a" [ 100; 200 ] (Store.state f.store).a;
  Alcotest.check ints "b" [ 1; 2 ] (Store.state f.store).b;
  let trace = trace f in
  let to_b = List.filter (fun (e : Observe.Trace_entry.t) -> e.path = "/b") trace in
  Alcotest.check
    Alcotest.(list (pair int int))
    "origins"
    (List.map (fun lowering -> ((List.hd trace).id, lowering)) [ 0; 2 ])
    (List.map
       (fun (e : Observe.Trace_entry.t) ->
         let o = Option.get e.origin in
         (o.causal, o.lowering_ordinal))
       to_b)

let check_fault f n message =
  match hear f n with
  | Error (Faulted m) -> Alcotest.(check string) "fault" message m
  | _ -> Alcotest.fail "expected a fault"

let a_slot_of_another_type_faults_the_store () =
  check_fault (fixture empty) 1 "slot c holds another type"

let an_unbound_slot_faults_the_store_as_a_reducer's_does () =
  check_fault (fixture empty) 0 "slot lost is not bound under /"

let () =
  let t name f = Alcotest.test_case name `Quick f in
  Alcotest.run "port to child"
    [
      ( "port",
        [
          t "a lowered Action reaches a sibling in queue order"
            a_lowered_action_reaches_a_sibling_in_queue_order;
          t "everything one Output lowers to shares its origin"
            everything_one_output_lowers_to_shares_its_origin;
          t "an adapter reaches a child" an_adapter_reaches_a_child;
          t "the child's checks still run" the_child's_checks_still_run;
          t "an absent child refuses" an_absent_child_refuses;
          t "an inline child's Output is lowered to a sibling"
            an_inline_child's_output_is_lowered_to_a_sibling;
          t "a slot of another type faults the Store"
            a_slot_of_another_type_faults_the_store;
          t "an unbound slot faults the Store as a reducer's does"
            an_unbound_slot_faults_the_store_as_a_reducer's_does;
        ] );
    ]
