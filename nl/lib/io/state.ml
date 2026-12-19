(* Process-global state: [init] forces the prelude-derived lazies and snapshots
   every ref a run mutates, [reset] restores the snapshot, so a second run of the same input in one
   process reproduces the first byte for byte. Also the per-request [uncacheable] flag:
   the solver sets it exactly where the proof cache declines to store a verdict, never by message text. *)

(* the ref itself lives in [Source], which also sets it (a conflicting re-observation) *)
let uncacheable = Source.uncacheable

(* One [ref] as a (save, restore) pair: [save] captures the current value and gives the restore. *)
let cell r () = let v = !r in fun () -> r := v

let cells : (unit -> unit -> unit) list =
  [ cell Ty.counter; cell Ty.equations; cell Mode.counter; cell Total.outer_cache; cell Total.vars_cache;
    cell Core_parse.acc; cell Core_parse.idpaths; cell Infer.probe; cell Vc.probe; cell Env.prelude_refined;
    cell Env.prelude_poly; cell Target.current ]

let snapshot : (unit -> unit) list option ref = ref None

let init () =
  match !snapshot with
  | Some _ -> ()
  | None ->
      (* the prelude and everything derived from it, so the snapshot is of the post-prelude state
         (Grade's declarations draw Ty ids; the others are memos of the prelude) *)
      ignore (Env.prelude ());
      ignore (Lazy.force Emit.all_prelude_values);
      ignore (Lazy.force Emit.shadow);
      ignore (Lazy.force Boundary.prelude_checks);
      ignore (Lazy.force Tydefs.prelude_defs);
      ignore (Lazy.force Mode.prelude_names);
      Grade.warm_prelude ();
      ignore (Expand.prelude ());
      snapshot := Some (List.map (fun save -> save ()) cells)

let reset () =
  init ();
  List.iter (fun restore -> restore ()) (Option.get !snapshot);
  uncacheable := false
