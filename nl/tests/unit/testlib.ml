(* In-process pipeline helpers shared by the checker tests. *)

(* the warnings most unit tests ignore (10 §4) *)
let gate_codes = [ "total/todo" ]
let run ?strict ?send ?target ~file src = Nl.Driver.check_source ?strict ?send ?target ~file src
let diags_all ?strict ?target src = Nl.Diag.sort (snd (run ?strict ?target ~file:"test.nl" src))
let diags ?strict ?target src = List.filter (fun (d : Nl.Diag.t) -> not (List.mem d.code gate_codes)) (diags_all ?strict ?target src)
let codes ?strict ?target src = List.map Nl.Diag.code (diags ?strict ?target src)

let check src =
  let t, ds = run ~file:"test.nl" src in
  let codes =
    List.filter_map (fun (d : Nl.Diag.t) -> if List.mem d.code gate_codes then None else Some d.code) (Nl.Diag.sort ds)
  in
  ((match t with Some f -> f.Nl.Tast.tops | None -> []), codes)

(* The typed tree, without the send pass: passes after typing (emission, Mode) read it
   whether or not the program is sendable. *)
let tast_file ~name src =
  match run ~send:false ~file:(name ^ ".nl") src with
  | Some f, _ -> f
  | None, ds ->
      failwith
        ("tast_file: "
        ^ String.concat "; "
            (List.filter_map
               (fun (d : Nl.Diag.t) -> if Nl.Diag.is_error d then Some (d.code ^ ": " ^ d.message) else None)
               ds))

(* Check, then emit: the emit-phase diagnostics, sorted. *)
let emit_diags src =
  match Nl.Emit_file.file (tast_file ~name:"test" src) with
  | Ok _ -> []
  | Error ds -> List.filter (fun d -> Nl.Diag.phase d = "emit") (Nl.Diag.sort ds)

(* The termination diagnostics the Driver reports on a clean typed file (the pass runs inside [analyse]), sorted. *)
let total_diags src =
  List.filter
    (fun (d : Nl.Diag.t) -> String.length d.code > 6 && String.sub d.code 0 6 = "total/" && not (List.mem d.code gate_codes))
    (diags_all src)

let total_codes src = List.map Nl.Diag.code (total_diags src)
let total_messages src = List.map (fun (d : Nl.Diag.t) -> d.message) (total_diags src)

(* The refinement checker's diagnostics: the file through [Driver.analyse ~refine:true]
   (one z3 per call), only the refine/* codes that are not gate warnings, sorted. *)
let refine_diags ?(file = "test.nl") ?target src =
  List.filter
    (fun (d : Nl.Diag.t) -> Nl.Diag.phase d = "refine" && not (List.mem d.code gate_codes))
    (Nl.Diag.sort (snd (Nl.Driver.check_source ~refine:true ?target ~file src)))

let refine_codes ?file ?target src = List.map Nl.Diag.code (refine_diags ?file ?target src)

(* Temp entries made by the tests, removed by [cleanup] at the end of the run. Each is recorded with the
   creating pid so a forked child (which may call [exit]) never removes the parent's entries. *)
let registered_all : (int * string) list ref = ref []

let forks_done = ref false

let record p =
  registered_all := (Unix.getpid (), p) :: !registered_all;
  p

let temp_dir prefix suffix = record (Filename.temp_dir prefix suffix)
let temp_file prefix suffix = record (Filename.temp_file prefix suffix)
(* [f ()] with an empty registry, then the entries saved before it put back after whatever [f] left:
   a test of the registry itself sees and cleans only its own entries *)
let with_registry f =
  let saved = !registered_all in
  registered_all := [];
  Fun.protect ~finally:(fun () -> registered_all := !registered_all @ saved) f

let registered () = let me = Unix.getpid () in List.filter_map (fun (p, d) -> if p = me then Some d else None) !registered_all

let rec rm_rf p =
  match (Unix.lstat p).st_kind with
  | Unix.S_DIR ->
    Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
    Unix.rmdir p
  | _ -> Sys.remove p
  | exception Unix.Unix_error _ -> ()

let cleanup () =
  let me = Unix.getpid () in
  List.iter (fun (p, d) -> if p = me then try rm_rf d with _ -> ()) !registered_all;
  registered_all := List.filter (fun (p, _) -> p <> me) !registered_all

(* [f ()]'s abort message, or "no abort": the serving hook makes Nl_rt.abort raise Nl_rt.Aborted (as inside a Web
   handler) instead of exiting the runner *)
let abort_of f =
  let saved = !Nl_rt.serving in
  Nl_rt.serving := (fun () -> true);
  Fun.protect ~finally:(fun () -> Nl_rt.serving := saved) (fun () -> match f () with _ -> "no abort" | exception Nl_rt.Aborted m -> m)

(* [body backend env] under eio_posix, then under eio_linux (skipped, with a line naming [label], where io_uring is
   unavailable); a failure names the backend it came from. Shared by the stream and process groups: a runtime shim reached through Eio_main runs on either backend, so its tests run on both. *)
let on_both ?(label = "eio") body =
  let named b env = try body b env with Failure m -> failwith (b ^ ": " ^ m) in
  Eio_posix.run (fun env -> named "posix" (env :> Eio_unix.Stdenv.base));
  match
    Eio_linux.run
      ~fallback:(fun (`Msg m) -> print_endline (label ^ ": eio_linux row skipped: " ^ m); None)
      (fun env -> Some (named "linux" (env :> Eio_unix.Stdenv.base)))
  with
  | None | Some () -> ()

(* [f ()], or, when it has not returned after [secs] seconds, a FAIL line naming [name] and the end of the runner
   with exit code 3: a hang is a failure, not a stuck suite. The watchdog is a domain that only sleeps and reads a
   flag. *)
let within ~secs name f =
  let finished = Atomic.make false in
  let dog =
    Domain.spawn (fun () ->
        let deadline = Unix.gettimeofday () +. secs in
        while (not (Atomic.get finished)) && Unix.gettimeofday () < deadline do Unix.sleepf 0.05 done;
        if not (Atomic.get finished) then (
          Printf.printf "FAIL %s: still running after %.0f s (a hang)\n%!" name secs;
          Unix._exit 3))
  in
  Fun.protect ~finally:(fun () -> Atomic.set finished true; Domain.join dog) f
