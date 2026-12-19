(* Nl_rt.Par and Nl_rt.Guard (M6; spec 11 §4). *)
module P = Nl_rt.Par
module G = Nl_rt.Guard

let with_pool n f = P.with_pool () n f

let init () =
  Run.register "par rt: map of [] and a singleton, order kept" (fun () ->
      with_pool 4 (fun p ->
          Run.eq (P.map p (fun x -> x * 2) []) [];
          Run.eq (P.map p (fun x -> x * 2) [ 3 ]) [ 6 ];
          Run.eq (P.map p (fun x -> x * 2) (List.init 1000 Fun.id)) (List.init 1000 (fun i -> 2 * i))));
  Run.register "par rt: for_ runs no iteration on an empty range" (fun () ->
      with_pool 4 (fun p ->
          let c = Atomic.make 0 in
          let f i = ignore (Atomic.fetch_and_add c (i + 1)) in
          P.for_ p 5 5 f;
          P.for_ p 6 5 f;
          Run.eq (Atomic.get c) 0;
          P.for_ p 0 100 (fun i -> ignore (Atomic.fetch_and_add c i));
          Run.eq (Atomic.get c) 4950));
  (* hi - 1 wrapped at hi = min_int; f raises so a wrapped range fails at once *)
  Run.register "par rt: for_ runs no iteration when hi = min_int" (fun () ->
      with_pool 2 (fun p ->
          let f i = failwith (Printf.sprintf "for_ ran f %d" i) in
          P.for_ p 0 min_int f;
          P.for_ p max_int min_int f;
          P.for_ p min_int min_int f));
  Run.register "par rt: reduce is the same for pool sizes 1, 2 and 4" (fun () ->
      let f a b = (2 * a) - b in
      let xs = List.init 1000 Fun.id in
      let r n = with_pool n (fun p -> P.reduce p f 0 xs) in
      let r1 = r 1 in
      Run.eq (r 2) r1;
      Run.eq (r 4) r1;
      with_pool 2 (fun p ->
          Run.eq (P.reduce p f 7 []) 7;
          Run.eq (P.reduce p ( + ) 0 xs) (List.fold_left ( + ) 0 xs)));
  Run.register "par rt: spawn/join and async/await" (fun () ->
      with_pool 2 (fun p ->
          Run.eq (P.join p (P.spawn p (fun () -> 41 + 1))) 42;
          let a = P.async p (fun () -> 1) in
          let b = P.async p (fun () -> 2) in
          let x = P.await p a in
          let y = P.await p b in
          Run.eq (x, y) (1, 2)));
  Run.register "par rt: guard swap_lock then with_lock" (fun () ->
      let g = G.create (fun () -> 1) in
      Run.eq (G.swap_lock g (fun v -> (v + 1, v))) 1;
      Run.eq (G.with_lock g Fun.id) 2);
  Run.register "par rt: Dls new_/get/set" (fun () ->
      let k = P.Dls.new_ (fun () -> 5) in
      Run.eq (P.Dls.get k) 5;
      P.Dls.set k 6;
      Run.eq (P.Dls.get k) 6);
  Run.register "par rt: nested map inside a task" (fun () ->
      with_pool 4 (fun p ->
          Run.eq
            (P.map p
               (fun i -> List.fold_left ( + ) 0 (P.map p (fun j -> i * j) [ 1; 2; 3 ]))
               [ 1; 2 ])
            [ 6; 12 ]))
