(* The test harness: temp dirs/files registered in Testlib and removed at the end of the run. *)

let init () =
  (* under [Testlib.with_registry]: the cleanups below touch only this test's entries, never the
     temp entries other tests registered earlier in the run *)
  Run.register "harness: temp dirs are registered and cleanup removes them" (fun () ->
      Testlib.with_registry @@ fun () ->
      let d = Testlib.temp_dir "nl-harness" "" and f = Testlib.temp_file "nl-harness" ".txt" in
      Out_channel.with_open_bin (Filename.concat d "x") (fun oc -> output_string oc "x");
      Run.eq (List.mem d (Testlib.registered ()) && List.mem f (Testlib.registered ())) true;
      Testlib.cleanup ();
      Run.eq (Sys.file_exists d || Sys.file_exists f) false;
      Run.eq (Testlib.registered ()) [];
      (* an entry recorded by another pid (a forked child's view of the parent's) must survive cleanup.
         A real Unix.fork is unavailable here: once an earlier test has spawned a domain, fork is refused. *)
      let d2 = Testlib.temp_dir "nl-harness" "" in
      Testlib.registered_all := List.map (fun (p, d) -> if d = d2 then (p + 1, d) else (p, d)) !Testlib.registered_all;
      Run.eq (Testlib.registered ()) [];
      Testlib.cleanup ();
      Run.eq (Sys.file_exists d2) true;
      (* back under this pid, cleanup removes it *)
      Testlib.registered_all := List.map (fun (_, d) -> (Unix.getpid (), d)) !Testlib.registered_all;
      Testlib.cleanup ();
      Run.eq (Sys.file_exists d2) false);
  Run.register "harness: with_registry keeps the entries registered before it" (fun () ->
      let outside = Testlib.temp_dir "nl-harness" "" in
      let inside = Testlib.with_registry (fun () -> let d = Testlib.temp_dir "nl-harness" "" in Testlib.cleanup (); d) in
      Run.eq (Sys.file_exists inside) false;
      Run.eq (Sys.file_exists outside && List.mem outside (Testlib.registered ())) true)
