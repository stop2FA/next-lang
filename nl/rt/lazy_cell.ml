type 'a t = { m : Mutex.t; mutable v : 'a option; f : unit -> 'a } [@@warning "-69"]

let cell (f : unit -> 'a) : 'a t = { m = Mutex.create (); v = None; f }

let force c =
  Mutex.protect c.m (fun () ->
      match c.v with
      | Some v -> v
      | None ->
          let v = c.f () in
          c.v <- Some v;
          v)
