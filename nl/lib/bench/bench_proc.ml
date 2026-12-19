(* Captured children for the bench drivers. One child, argv only (no shell sees an argument as
   text), stdout and stderr merged into one pipe and drained to EOF before the wait (at most 1 MiB is
   kept, see [drain]).

   argv = timeout --kill-after=10 <timeout_s> <exe> <args...>. With [cwd], the argv is prefixed by
   /bin/sh -c 'cd "$1" && shift && exec "$@"' sh <cwd>, so the directory and every argument stay
   positional parameters. Exit: WEXITED n -> n (timeout's own 124 on expiry, 127 for a missing exe),
   killed or stopped by a signal -> 137. *)

let rec restart f = try f () with Unix.Unix_error (Unix.EINTR, _, _) -> restart f

(* Retained output is bounded: a child that floods stdout is still drained to EOF (it never blocks on
   a full pipe), but only the first [max_output] bytes are kept, cut back to a UTF-8 boundary, and a
   last line "… (truncated)" says more arrived. *)
let max_output = 1_048_576
let truncated_line = "\xe2\x80\xa6 (truncated)\n"

let drain fd =
  let b = Buffer.create 4096 and chunk = Bytes.create 65536 and over = ref false in
  let rec go () =
    match restart (fun () -> Unix.read fd chunk 0 (Bytes.length chunk)) with
    | 0 -> ()
    | n ->
        let room = max_output - Buffer.length b in
        if n > room then over := true;
        if room > 0 then Buffer.add_subbytes b chunk 0 (min n room);
        go ()
  in
  go ();
  if not !over then Buffer.contents b
  else
    let s = Buffer.contents b in
    (* drop a last character the cut split *)
    let n = String.length s in
    let rec start i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then start (i - 1) else i in
    let i = if n = 0 then 0 else start (n - 1) in
    let c = if n = 0 then 0 else Char.code s.[i] in
    let len = if c < 0x80 then 1 else if c land 0xE0 = 0xC0 then 2 else if c land 0xF0 = 0xE0 then 3 else 4 in
    let s = if n > 0 && i + len > n then String.sub s 0 i else s in
    (if s = "" || String.ends_with ~suffix:"\n" s then s else s ^ "\n") ^ truncated_line

let argv ?cwd ~timeout_s exe args =
  let t = "timeout" :: "--kill-after=10" :: string_of_int timeout_s :: exe :: args in
  match cwd with None -> t | Some d -> "/bin/sh" :: "-c" :: {|cd "$1" && shift && exec "$@"|} :: "sh" :: d :: t

(* The running child's pid, so Bench.run's SIGINT handler can stop it: [timeout] puts the child in its
   own process group, where the terminal's SIGINT does not reach it. *)
let current_child : int option ref = ref None

(* Called with the child's pid at its spawn and with 0 once it is reaped, beside [current_child]: a
   caller that must clean up after a crash (kill the child's process group) can record both. A global
   hook, since every driver and gate spawns through [run]; the default does nothing. *)
let on_child : (int -> unit) ref = ref ignore

(* Set by Bench.run's SIGINT handler and never cleared during the run: an exception handler that
   swallows the raise (a catch-all around the checker) cannot hide the interrupt from the cell loop. *)
exception Interrupted

let interrupted = ref false
let check_interrupt () = if !interrupted then raise Interrupted

let run ?env ?cwd ~timeout_s exe args =
  let env = match env with Some e -> e | None -> Unix.environment () in
  let av = Array.of_list (argv ?cwd ~timeout_s exe args) in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
  let rd, wr = try Unix.pipe ~cloexec:true () with e -> Unix.close devnull; raise e in
  let pid =
    Fun.protect
      (fun () ->
        try Unix.create_process_env av.(0) av env devnull wr wr
        with e ->
          Unix.close rd;
          raise e)
      ~finally:(fun () ->
        Unix.close wr;
        Unix.close devnull)
  in
  current_child := Some pid;
  !on_child pid;
  Fun.protect ~finally:(fun () -> current_child := None) @@ fun () ->
  let reap () =
    let r = restart (fun () -> Unix.waitpid [] pid) in
    !on_child 0;
    r
  in
  let out =
    try Fun.protect (fun () -> drain rd) ~finally:(fun () -> Unix.close rd)
    with e ->
      (try ignore (reap ()) with _ -> ());
      raise e
  in
  let _, st = reap () in
  match st with Unix.WEXITED n -> (n, out) | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> (137, out)
