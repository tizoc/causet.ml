(* What a component is told about the rest of the application: a typed key,
   made once beside the component that reads it. The component declares it
   ([~reads]), its reducer asks for it ([Ctx.facts]), and the slot that holds
   the component computes it ([bind], for [Registrar.child]'s [~facts]). *)

open Ids

type 'f t = { name : string; id : 'f Type.Id.t; pp : Format.formatter -> 'f -> unit }

let declare ?(pp = fun f _ -> Format.pp_print_string f "_") name =
  { name; id = Type.Id.make (); pp }

let name key = key.name

type any = Any : 'f t -> any

(* A slot's side: which facts it computes, from the parent's State ['s], the
   child's Action ['a] and the time. *)
type ('s, 'a) binding =
  | Binding : 'f t * ('s -> 'a -> timestamp -> 'f) -> ('s, 'a) binding

let bind key compute = Binding (key, compute)

(* Facts computed for one reducer. *)
type told = Told : 'f t * 'f -> told

let told key v = Told (key, v)

let get (type f) (key : f t) (Told (key', v)) : f option =
  match Type.Id.provably_equal key.id key'.id with
  | Some Type.Equal -> Some v
  | None -> None

let pp_told f (Told (key, v)) = key.pp f v
