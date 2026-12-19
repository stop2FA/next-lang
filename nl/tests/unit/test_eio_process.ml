(* Eio.Process and Eio.Semaphore: the prelude items type and emit, the
   shims classify failures as values, with_acquire releases however the body ends, and a negative
   Semaphore.make is a refinement failure. The nl-level behaviour is the e2e case tests/e2e/process. *)

let emit s =
  match Nl.Emit_file.file ~runtime_checks:false (Testlib.tast_file ~name:"t" s) with
  | Ok o -> o.ml
  | Error ds -> failwith (Nl.Diag.code (List.hd ds) ^ ": " ^ (List.hd ds).message)
let contains hay needle =
  if not (try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false)
  then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)

let prog =
  "(fn f ((env : Eio.env)) : unit\n\
  \  (let ((m (Eio.Stdenv.process-mgr env)) (s (Eio.Semaphore.make 1))\n\
  \        (a (Eio.Process.run m [\"true\"])) (b (Eio.Process.read m [\"true\"]))\n\
  \        (c (match (Eio.Process.capture m [\"true\"])\n\
  \             ((Ok o) o) ((Error (Eio.Process.Missing n)) n) ((Error (Eio.Process.Failed _ o e)) (^ o e))\n\
  \             ((Error (Eio.Process.Signaled _ o e)) (^ o e)) ((Error (Eio.Process.Not-run t)) t)))\n\
  \        (d (Eio.Semaphore.with-acquire s (lambda ((u : unit)) 7))))\n\
  \    ()))\n"

(* every case runs under eio_posix and eio_linux, under a watchdog, so a capture that
   hangs (on eio_posix that is a zombie child never reaped, the parent in poll) is a FAIL line, not a stuck suite.
   Limit: the watchdog is a second domain, which can run a SIGCHLD handler the main domain only
   recorded, so no case wrapped in [both] can detect eio_posix's lost SIGCHLD; e2e process-reap does, with one domain. *)
let both f = Testlib.within ~secs:120. "process: a case under both backends" (fun () -> Testlib.on_both ~label:"process" f)
let mgr env = Eio.Stdenv.process_mgr env

(* this process's live or unreaped children, from /proc/self/task/*/children *)
let children () =
  Array.fold_left
    (fun n t ->
      match In_channel.with_open_bin (Printf.sprintf "/proc/self/task/%s/children" t) In_channel.input_all with
      | s -> n + List.length (List.filter (( <> ) "") (String.split_on_char ' ' (String.trim s)))
      | exception Sys_error _ -> n)
    0 (Sys.readdir "/proc/self/task")

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0
let with_cache f =
  let dir = Testlib.temp_file "nlproc" "" in
  Sys.remove dir; Sys.mkdir dir 0o755;
  let old = Sys.getenv_opt "XDG_CACHE_HOME" in
  Unix.putenv "XDG_CACHE_HOME" dir;
  Fun.protect f ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:""))

let init () =
  Run.register "process: items type and emit" (fun () ->
    Run.eq ~show:(String.concat ",") (Testlib.codes prog) [];
    let o = emit prog in
    List.iter (contains o)
      [ "Eio.Stdenv.process_mgr env"; "Eio.Semaphore.make 1"; "Nl_rt_eio.run"; "Nl_rt_eio.read";
        "Nl_rt_eio.capture"; "Nl_rt_eio.with_acquire"; "Nl_rt_eio.Missing"; "Nl_rt_eio.Failed"; "Nl_rt_eio.Signaled";
        "Nl_rt_eio.Not_run" ]);
  Run.register "process: capture classifies" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      Run.eq (Nl_rt_eio.capture m [ "sh"; "-c"; "echo out; echo err >&2; exit 3" ]) (Error (Nl_rt_eio.Failed (3, "out\n", "err\n")));
      Run.eq (Nl_rt_eio.capture m [ "echo"; "-n"; "hi" ]) (Ok "hi");
      Run.eq (Nl_rt_eio.capture m [ "nl-no-such-program"; "x" ]) (Error (Nl_rt_eio.Missing "nl-no-such-program"))));
  (* the exit code, the signal (Linux numbering) and a program that never ran are told apart *)
  Run.register "process: capture carries the exit code, 0, 3 and timeout's 124" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      Run.eq (Nl_rt_eio.capture m [ "sh"; "-c"; "echo ok; exit 0" ]) (Ok "ok\n");
      Run.eq (Nl_rt_eio.capture m [ "sh"; "-c"; "printf o; printf e >&2; exit 3" ]) (Error (Nl_rt_eio.Failed (3, "o", "e")));
      Run.eq (Nl_rt_eio.capture m [ "timeout"; "0.2"; "sh"; "-c"; "printf before; sleep 5" ]) (Error (Nl_rt_eio.Failed (124, "before", "")))));
  Run.register "process: capture reports death by signal with the Linux signal number" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      Run.eq (Nl_rt_eio.capture m [ "sh"; "-c"; "printf o; printf e >&2; kill -9 $$" ]) (Error (Nl_rt_eio.Signaled (9, "o", "e")));
      Run.eq (Nl_rt_eio.capture m [ "sh"; "-c"; "kill -TERM $$" ]) (Error (Nl_rt_eio.Signaled (15, "", "")));
      Run.eq (Nl_rt_eio.capture m [ "sh"; "-c"; "kill -USR1 $$" ]) (Error (Nl_rt_eio.Signaled (10, "", "")))));
  (* more than a pipe buffer of output on a failing path; the copy fibers are not cancelled
     when the child's status arrives, so the tail of each stream is kept *)
  Run.register "process: capture keeps every byte of both streams on a non-zero exit and a signal death" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      let lens = function
        | Ok o -> Printf.sprintf "ok %d" (String.length o)
        | Error (Nl_rt_eio.Failed (c, o, e)) -> Printf.sprintf "failed %d %d %d" c (String.length o) (String.length e)
        | Error (Nl_rt_eio.Signaled (c, o, e)) -> Printf.sprintf "signaled %d %d %d" c (String.length o) (String.length e)
        | Error (Nl_rt_eio.Missing p) -> "missing " ^ p
        | Error (Nl_rt_eio.Not_run t) -> "not-run " ^ t
      in
      let sh s = lens (Nl_rt_eio.capture m [ "sh"; "-c"; s ]) in
      let both = "head -c 300000 /dev/zero; head -c 300000 /dev/zero >&2; " in
      Run.eq ~show:Fun.id (sh (both ^ "exit 3")) "failed 3 300000 300000";
      Run.eq ~show:Fun.id (sh (both ^ "kill -9 $$")) "signaled 9 300000 300000";
      Run.eq ~show:Fun.id (sh "head -c 300000 /dev/zero >&2; exit 3") "failed 3 0 300000";
      Run.eq ~show:Fun.id (sh "head -c 300000 /dev/zero; kill -9 $$") "signaled 9 300000 0";
      Run.eq ~show:Fun.id (sh "head -c 300000 /dev/zero; exit 0") "ok 300000"));
  Run.register "process: small outputs on a failing path are complete on every run" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      let bad =
        List.length
          (List.filter
             (fun r -> r <> Error (Nl_rt_eio.Failed (3, "out\n", "boom\n")))
             (List.init 100 (fun _ -> Nl_rt_eio.capture m [ "sh"; "-c"; "echo out; echo boom >&2; exit 3" ])))
      in
      Run.eq ~show:(Printf.sprintf "%d of 100 runs lost output") bad 0));
  (* capture reads the pipes in fibers of its own and awaits the status after them, a shape that can
     leave the child a zombie never reaped on eio_posix without reap_watch; 300 captures on each backend
     finish, each with its buffers complete *)
  Run.register "process: 300 captures of a failing child finish on each backend with complete buffers" (fun () ->
    both (fun b env ->
      let m = mgr env in
      let fds () = Array.length (Sys.readdir "/proc/self/fd") in
      let before = fds () in
      let bad = ref 0 in
      for _ = 1 to 300 do
        if Nl_rt_eio.capture m [ "sh"; "-c"; "echo hi; echo x >&2; exit 1" ] <> Error (Nl_rt_eio.Failed (1, "hi\n", "x\n")) then incr bad
      done;
      Run.eq ~show:(Printf.sprintf "%d of 300 captures wrong") !bad 0;
      Run.eq ~show:(fun n -> b ^ " fds " ^ string_of_int n) (fds ()) before));
  (* eio_posix loses a SIGCHLD that reaches the main thread after the runtime's last
     pending-signal check and before ppoll (the C handler records it, the OCaml handler that would broadcast never
     runs, ppoll has no timeout). Reading both pipes to end of input in fibers of one's own and awaiting the status
     after them (the shape of the case below) puts the parent back into ppoll just as the child's SIGCHLD is sent, so that
     shape hangs in a single-domain process with the bare await. This case only checks that reap_watch, the wrapper
     capture, run and read use, does not break or slow 300 waits of that shape: complete buffers, no child left, no
     fd leaked. It does NOT detect a lost SIGCHLD: Testlib.within's watchdog is a second domain, and
     in OCaml 5 any domain may run a pending signal handler, so the watchdog runs the recorded SIGCHLD handler itself
     and this body completes inside the watchdog even without reap_watch. The detecting check is e2e
     process-reap (one domain, the shell's timeout as the watchdog). *)
  Run.register "process: reap_watch does not break or slow 300 waits of a pipe-reader shape (cannot detect a lost SIGCHLD)" (fun () ->
    Testlib.within ~secs:120. "process: reap_watch on eio_posix" (fun () ->
      Eio_posix.run (fun env ->
        let m = mgr env in
        let fds () = Array.length (Sys.readdir "/proc/self/fd") in
        let before = fds () in
        let lost_shape () =
          let out = Buffer.create 16 and errb = Buffer.create 16 in
          let st =
            Eio.Switch.run (fun sw ->
                let r_out, w_out = Eio.Process.pipe ~sw m and r_err, w_err = Eio.Process.pipe ~sw m in
                let child = Eio.Process.spawn ~sw m ~stdout:w_out ~stderr:w_err [ "sh"; "-c"; "echo hi; echo x >&2; exit 1" ] in
                Eio.Flow.close w_out;
                Eio.Flow.close w_err;
                Eio.Fiber.both
                  (fun () -> Eio.Flow.copy r_out (Eio.Flow.buffer_sink out))
                  (fun () -> Eio.Flow.copy r_err (Eio.Flow.buffer_sink errb));
                Eio.Process.await child)
          in
          (st, Buffer.contents out, Buffer.contents errb)
        in
        let bad = ref 0 in
        for _ = 1 to 300 do
          if Nl_rt_eio.reap_watch lost_shape <> (`Exited 1, "hi\n", "x\n") then incr bad
        done;
        Run.eq ~show:(Printf.sprintf "%d of 300 captures wrong") !bad 0;
        Run.eq ~show:(Printf.sprintf "%d children left") (children ()) 0;
        Run.eq ~show:(Printf.sprintf "fds %d") (fds ()) before)));
  (* a cancelled capture kills and reaps its child and leaves no fd behind *)
  Run.register "process: a capture cancelled by a timeout kills its child and leaks no fd" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      let clock = (Eio.Stdenv.clock env :> Nl_rt_eio.clock) in
      let fds () = Array.length (Sys.readdir "/proc/self/fd") in
      let before = fds () in
      let t0 = Unix.gettimeofday () in
      let r = Nl_rt_eio.with_timeout_opt clock (Nl_rt.Wide.of_int 200_000) (fun () -> Nl_rt_eio.capture m [ "sleep"; "5" ]) in
      Run.eq ~show:(function None -> "timed out" | Some _ -> "returned") r None;
      Run.eq ~show:string_of_bool (Unix.gettimeofday () -. t0 < 2.0) true;
      Run.eq ~show:string_of_int (fds ()) before;
      Run.eq ~show:(Printf.sprintf "%d children left") (children ()) 0));
  (* capture waits for end of input on both pipes, so a grandchild that keeps them open
     holds a failing capture until it exits; this is the documented behaviour, pinned here *)
  Run.register "process: a grandchild holding the pipes delays a failing capture until it exits" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      let t0 = Unix.gettimeofday () in
      Run.eq (Nl_rt_eio.capture m [ "sh"; "-c"; "sleep 0.3 & exit 3" ]) (Error (Nl_rt_eio.Failed (3, "", "")));
      Run.eq ~show:string_of_bool (Unix.gettimeofday () -. t0 >= 0.29) true));
  Run.register "process: signal_number maps OCaml's numbers onto Linux's" (fun () ->
    Run.eq (List.map Nl_rt_eio.signal_number [ Sys.sighup; Sys.sigint; Sys.sigkill; Sys.sigsegv; Sys.sigpipe; Sys.sigterm; Sys.sigusr1; Sys.sigchld; 40 ])
      [ 1; 2; 9; 11; 13; 15; 10; 17; 40 ]);
  Run.register "process: a program that cannot be executed is Not_run, a missing one Missing" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      let f = Testlib.temp_file "nlproc" ".sh" in
      Out_channel.with_open_bin f (fun oc -> output_string oc "#!/bin/sh\necho hi\n");
      Unix.chmod f 0o644;
      (match Nl_rt_eio.capture m [ f ] with
       | Error (Nl_rt_eio.Not_run t) -> Run.eq ~show:Fun.id t {|Failure("execve: Permission denied")|}
       | _ -> failwith "a non-executable file ran");
      Sys.remove f;
      Run.eq (Nl_rt_eio.capture m [ "nl-no-such-program" ]) (Error (Nl_rt_eio.Missing "nl-no-such-program"))));
  Run.register "process: run and read" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      Run.eq (Nl_rt_eio.run m [ "true" ]) (Ok ());
      (match Nl_rt_eio.run m [ "false" ] with
       | Error t -> Run.eq (String.starts_with ~prefix:"Eio.Io" t) true
       | Ok () -> failwith "false succeeded");
      Run.eq (Nl_rt_eio.read m [ "sh"; "-c"; "echo o; echo e >&2" ]) (Ok "o\n")));
  Run.register "process: with-acquire releases on abort" (fun () ->
    both (fun _ _ ->
      let s = Eio.Semaphore.make 1 in
      (try ignore (Nl_rt_eio.with_acquire s (fun () -> failwith "x")) with Failure _ -> ());
      Run.eq (Nl_rt_eio.with_acquire s (fun () -> 7)) 7));
  Run.register "process: Semaphore.make refuses a negative count" (fun () ->
    if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)"
    else
      with_cache (fun () ->
        let mk n = Printf.sprintf "(fn f () : unit (let ((s (Eio.Semaphore.make %s))) ()))\n" n in
        Run.eq ~show:(String.concat ",") (Testlib.refine_codes (mk "1")) [];
        Run.eq ~show:(String.concat ",") (Testlib.refine_codes (mk "-1")) [ "refine/precondition" ]))

let capture_fd fd f =
  flush stdout;
  flush stderr;
  let r, w = Unix.pipe () in
  let saved = Unix.dup fd in
  Unix.dup2 w fd;
  Unix.close w;
  let res =
    match Fun.protect ~finally:(fun () -> Unix.dup2 saved fd; Unix.close saved) f with
    | v -> v
    | exception e -> Unix.close r; raise e
  in
  let ic = Unix.in_channel_of_descr r in
  let s = In_channel.input_all ic in
  close_in ic;
  (res, s)

let init_group () =
  Run.register "process: run inherits stdout and stderr; read inherits stderr" (fun () ->
    both (fun _ env ->
      let m = mgr env in
      let (r, err), out =
        capture_fd Unix.stdout (fun () -> capture_fd Unix.stderr (fun () -> Nl_rt_eio.run m [ "sh"; "-c"; "echo out; echo err >&2" ]))
      in
      Run.eq r (Ok ());
      Run.eq ~show:Fun.id out "out\n";
      Run.eq ~show:Fun.id err "err\n";
      let r, err = capture_fd Unix.stderr (fun () -> Nl_rt_eio.read m [ "sh"; "-c"; "echo o; echo e >&2" ]) in
      Run.eq r (Ok "o\n");
      Run.eq ~show:Fun.id err "e\n"));
  Run.register "process: with-acquire releases the semaphore when the body aborts" (fun () ->
    both (fun _ _ ->
      let s = Eio.Semaphore.make 1 in
      Run.eq ~show:Fun.id (Testlib.abort_of (fun () -> Nl_rt_eio.with_acquire s (fun () -> Nl_rt.abort "nl: inside"))) "nl: inside";
      Run.eq (Eio.Semaphore.get_value s) 1;
      Run.eq (Nl_rt_eio.with_acquire s (fun () -> 7)) 7))
