type 'a t = { m : Mutex.t; v : 'a ref; level : int; mutable poisoned : bool } [@@warning "-69"]

exception Lock_order of string

let held : int list Domain.DLS.key = Domain.DLS.new_key (fun () -> [])

let poisons : (exn -> bool) ref = ref (fun _ -> false)

let on_poisoned : (string -> unit) ref = ref (fun _ -> ())

let create ?(level = 0) (init : unit -> 'a) : 'a t = { m = Mutex.create (); v = ref (init ()); level; poisoned = false }

let enter g =
  if g.level > 0 then begin
    (match Domain.DLS.get held with
     | h :: _ when g.level <= h ->
         raise
           (Lock_order
              (Printf.sprintf "nl: lock order: level %d taken inside a level %d section (levels must strictly increase)" g.level h))
     | _ -> ());
    Domain.DLS.set held (g.level :: Domain.DLS.get held)
  end

let leave g = if g.level > 0 then match Domain.DLS.get held with _ :: rest -> Domain.DLS.set held rest | [] -> ()

let with_level g f =
  enter g;
  Fun.protect ~finally:(fun () -> leave g) f

let poisoned_message = "nl: Mutex: guard poisoned by an earlier abort"

let locked g f =
  if g.poisoned then (
    !on_poisoned poisoned_message;
    failwith poisoned_message);
  try f () with e ->
    if !poisons e then g.poisoned <- true;
    raise e

let with_lock g f = with_level g (fun () -> Mutex.protect g.m (fun () -> locked g (fun () -> f !(g.v))))

let swap_lock g f =
  with_level g (fun () ->
      Mutex.protect g.m (fun () ->
          locked g (fun () ->
              let v', r = f !(g.v) in
              g.v := v';
              r)))
