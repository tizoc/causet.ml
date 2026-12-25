(* A host uses and changes its Services between root inputs, through the
   value [Store.services] returns. The Rust port's tests/store_services.rs,
   whose [services_mut] this port needs no form of. *)

open Causet

type action = Add of int | Send | Boom [@@deriving message ~name:"app.action"]
type effect_ = Send_effect [@@deriving message ~name:"app.effect"]

type outbox = {
  mutable ready : bool;
  mutable sent : int;
  mutable requests : int list option;  (** What the host takes out once. *)
}

let app : (int, outbox, action, effect_, never) Component.t =
  Component.make ~name:"app" ~actions:action_message ~effects:effect_message
    ~outputs:Message.never
    ~reduce:(fun ctx action _ ->
      match action with
      | Add n -> Ctx.update ctx (( + ) n)
      | Send -> Ctx.emit_effect ctx Send_effect
      | Boom -> failwith "boom")
    ~handle:(fun ctx Send_effect _ ->
      let outbox = Effect_ctx.service ctx in
      if outbox.ready then outbox.sent <- outbox.sent + 1)
    ()

let store () =
  let services = { ready = false; sent = 0; requests = Some [ 1; 2 ] } in
  let store, _ = Store.start_exn app ~state:0 ~services in
  (store, Store.mount_exn store (Path.root app))

let take_requests store =
  let outbox = Store.services store in
  let requests = outbox.requests in
  outbox.requests <- None;
  requests

let a_host_changes_its_services_between_root_inputs () =
  let store, app = store () in
  List.iter
    (fun n -> ignore (Store.dispatch_exn store app (Add n)))
    (Option.get (take_requests store));
  Alcotest.(check int) "state" 3 (Store.state store);
  ignore (Store.dispatch_exn store app Send);
  Alcotest.(check int) "not ready" 0 (Store.services store).sent;
  (Store.services store).ready <- true;
  ignore (Store.dispatch_exn store app Send);
  Alcotest.(check int) "the handler sees the change" 1 (Store.services store).sent

let a_faulted_store's_services_can_still_be_shut_down () =
  let store, app = store () in
  assert (Result.is_error (Store.dispatch_to store app Boom));
  Alcotest.(check (option (list int))) "taken" (Some [ 1; 2 ]) (take_requests store)

let () =
  let t name f = Alcotest.test_case name `Quick f in
  Alcotest.run "store services"
    [
      ( "services",
        [
          t "a host changes its Services between root inputs"
            a_host_changes_its_services_between_root_inputs;
          t "a faulted Store's Services can still be shut down"
            a_faulted_store's_services_can_still_be_shut_down;
        ] );
    ]
