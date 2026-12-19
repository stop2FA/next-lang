(* the refused fixtures of nl/tests/unit/state/, one test each. Every fixture is checked through the
   default pipeline (refinement on) and must give exactly its code list. *)

let show = String.concat ","

let diags_of ?target path =
  let src = Run.read ("nl/tests/unit/state/" ^ path) in
  let a, _ = Nl.Driver.check_and_emit ~refine:true ?target ~file:path src in
  List.map Nl.Diag.code a.diags

let refused =
  [ ("unbounded-table.nl", [ "lint/unbounded-global-table" ]);
    (* Int.max_int is also not provably positive for load-max's ~max, so the precondition fires beside the lint *)
    ("max-int-read.nl", [ "lint/unbounded-read"; "refine/precondition" ]);
    ("request-keyed-table.nl", [ "lint/request-keyed-table" ]);
    ("par-in-lock.nl", [ "send/par-in-lock" ]);
    ("nested-lock.nl", [ "lint/nested-lock" ]);
    ("split-section.nl", [ "lint/split-critical-section" ]);
    ("semaphore-zero.nl", [ "refine/precondition" ]);
    ("cache-cap-zero.nl", [ "refine/precondition" ]) ]

let init () =
  List.iter
    (fun (f, codes) ->
      Run.register ("state: refused " ^ f) (fun () -> Run.eq ~show:(fun l -> f ^ ": " ^ show l) (List.sort compare (diags_of f)) codes))
    refused;
  Run.register "state: Cache.find? with an Eio stamp is refused under melange" (fun () ->
    Run.eq ~show (diags_of ~target:Nl.Target.Melange "melange-mono.nl") [ "emit/target-unsupported" ]);
  Run.register "state: the refused fixtures are all run" (fun () ->
    let dir = Filename.concat (Run.repo_root ()) "nl/tests/unit/state" in
    let files = Sys.readdir dir |> Array.to_list |> List.filter (fun f -> Filename.check_suffix f ".nl") |> List.sort compare in
    Run.eq ~show files (List.sort compare ("melange-mono.nl" :: List.map fst refused)))
