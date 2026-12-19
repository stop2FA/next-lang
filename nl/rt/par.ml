module Task = Domainslib.Task

type pool = Task.pool
type 'a promise = 'a Task.promise

let with_pool (_env : 'env) (n : int) (f : pool -> 'a) : 'a =
  let pool = Task.setup_pool ~num_domains:(n - 1) () in
  Fun.protect
    ~finally:(fun () -> Task.teardown_pool pool)
    (fun () -> Task.run pool (fun () -> f pool))

let map (pool : pool) (f : 'a -> 'b) (xs : 'a list) : 'b list =
  let src = Array.of_list xs in
  let n = Array.length src in
  let dst = Array.make n None in
  Task.parallel_for ~start:0 ~finish:(n - 1)
    ~body:(fun i -> dst.(i) <- Some (f src.(i)))
    pool;
  Array.fold_right
    (fun o acc -> match o with Some v -> v :: acc | None -> assert false)
    dst []

(* no iteration when lo >= hi (07 §6), decided before hi - 1, which wraps at hi = min_int *)
let for_ (pool : pool) (lo : int) (hi : int) (f : int -> unit) : unit =
  if lo < hi then Task.parallel_for ~start:lo ~finish:(hi - 1) ~body:f pool

let grain = 256

let reduce (pool : pool) (f : 'a -> 'a -> 'a) (z : 'a) (xs : 'a list) : 'a =
  let a = Array.of_list xs in
  let rec go lo hi =
    if hi - lo <= grain then begin
      let acc = ref a.(lo) in
      for i = lo + 1 to hi - 1 do acc := f !acc a.(i) done;
      !acc
    end
    else
      let mid = lo + ((hi - lo) / 2) in
      let r = Task.async pool (fun () -> go mid hi) in
      let l = go lo mid in
      f l (Task.await pool r)
  in
  if Array.length a = 0 then z else go 0 (Array.length a)

let async pool f = Task.async pool f
let await pool p = Task.await pool p
let spawn pool f = Task.async pool f
let join pool p = Task.await pool p

module Dls = struct
  let new_ f = Domain.DLS.new_key f
  let get = Domain.DLS.get
  let set = Domain.DLS.set
end
