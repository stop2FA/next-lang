(* Eio shims for emitted nl programs (11 §3); see nl_rt_eio.mli. Eio errors become aborts (exit 2,
   or [Nl_rt.Aborted] inside a test child or a Web request handler); Eio.Cancel.Cancelled is not an
   Eio.Io and propagates untouched. *)

type sw = Eio.Switch.t
type net = [ `Unix | `Generic ] Eio.Net.ty Eio.Resource.t
type clock = float Eio.Time.clock_ty Eio.Resource.t
type source = Eio.Flow.source_ty Eio.Resource.t
type sink = Eio.Flow.sink_ty Eio.Resource.t
type flow = [ `Unix | `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t
type socket = [ `Unix | `Generic ] Eio.Net.listening_socket_ty Eio.Resource.t
type buf_read = Eio.Buf_read.t

let abort what e = Nl_rt.abort ("nl: " ^ what ^ ": " ^ Printexc.to_string e)

(* Eio raises Invalid_argument for a flow used after close ("file descriptor used after calling
   close!") and for a switch used after Switch.run returned ("Switch finished!"); nl can reach
   both (Flow.close, a value escaping Switch.run). *)
let stale what e = abort (what ^ " (use of a closed flow or socket, or of a switch after Switch.run returned)") e

(* [f ()], with Eio and Unix errors turned into aborts naming [what]. The
   typed catch rows' [Io], [Unix_error] and [End_of_file] arms rely on this: the runtime never lets
   [Eio.Io], [Unix.Unix_error] or [End_of_file] escape to nl code; keep it so *)
let guard what f =
  try f () with
  | (Eio.Io _ | Unix.Unix_error _ | Eio.Buf_read.Buffer_limit_exceeded | Failure _ | End_of_file) as e -> abort what e
  | Invalid_argument _ as e -> stale what e

let switch_run f = Eio.Switch.run (fun sw -> f sw)
let stdout (env : Eio_unix.Stdenv.base) : sink = (env#stdout :> sink)
let stderr (env : Eio_unix.Stdenv.base) : sink = (env#stderr :> sink)
let stdin (env : Eio_unix.Stdenv.base) : source = (env#stdin :> source)

let addr what host port =
  let ip =
    match host with
    | "127.0.0.1" -> Eio.Net.Ipaddr.V4.loopback
    | "0.0.0.0" -> Eio.Net.Ipaddr.V4.any
    | h -> (
        match Unix.inet_addr_of_string h with
        | a -> Eio_unix.Net.Ipaddr.of_unix a
        | exception Failure _ -> abort what (Failure ("not an IP address: " ^ h)))
  in
  `Tcp (ip, port)

let listen ?(backlog = 16) sw (net : net) host port : socket =
  let what = Printf.sprintf "listen on %s:%d" host port in
  let a = addr what host port in
  guard what (fun () -> Eio.Net.listen ~reuse_addr:true ~backlog ~sw net a)

let accept sw (s : socket) : flow * string =
  let f, peer = guard "accept" (fun () -> Eio.Net.accept ~sw s) in
  (f, Format.asprintf "%a" Eio.Net.Sockaddr.pp peer)

let connect sw (net : net) host port : flow =
  let what = Printf.sprintf "connect to %s:%d" host port in
  let a = addr what host port in
  guard what (fun () -> Eio.Net.connect ~sw net a)

let write (f : flow) s = guard "write" (fun () -> Eio.Flow.copy_string s f)
let copy_string s (k : sink) = guard "write" (fun () -> Eio.Flow.copy_string s k)

let read_whole what (src : source) =
  guard what (fun () -> Eio.Buf_read.parse_exn ~max_size:1_000_001 Eio.Buf_read.take_all src)

let read_all (f : flow) = read_whole "read" (f :> source)
let read_source (s : source) = read_whole "read" s
let shutdown_send (f : flow) = guard "shutdown" (fun () -> Eio.Flow.shutdown f `Send)

(* a closed fd raises Invalid_argument (or an Eio.Io) on a second close: closing is idempotent here *)
let close (f : flow) =
  try Eio.Flow.close f with Invalid_argument _ | Eio.Io _ -> ()

let buf_read (f : flow) = Eio.Buf_read.of_flow ~max_size:1_000_000 f

let line_opt r =
  match Eio.Buf_read.line r with
  | l -> Some l
  | exception (End_of_file | Failure _) -> None
  | exception (Eio.Buf_read.Buffer_limit_exceeded as e) -> abort "read line" e
  | exception (Eio.Io _ as e) -> abort "read line" e
  | exception (Invalid_argument _ as e) -> stale "read line" e

let sink_of_flow (f : flow) : sink = (f :> sink)
let sleep (c : clock) d = Eio.Time.sleep c d
let now (c : clock) = Eio.Time.now c
let fork sw f = Eio.Fiber.fork ~sw f

type path = Eio.Fs.dir_ty Eio.Path.t

let join (p : path) name : path = Eio.Path.( / ) p name
let err = function Eio.Cancel.Cancelled _ as e -> raise e | e -> Error (Printexc.to_string e)
let load_opt (p : path) = try Some (Eio.Path.load p) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None
let open_dir_opt sw (p : path) =
  match (Eio.Path.open_dir ~sw p :> path) with
  | p' -> Some p'
  | exception Eio.Io _ -> None
  | exception (Invalid_argument _ as e) -> stale "open-dir" e
type read_error = Too_large | Absent | Unreadable of string [@@warning "-37"]
let load_max (p : path) ~max : (string, read_error) result =
  let max = Stdlib.min max (Stdlib.max_int - 1) in
  try
    Eio.Path.with_open_in p (fun f ->
        let r = Eio.Buf_read.of_flow ~max_size:(max + 1) f in
        let s = Eio.Buf_read.take_all r in
        if String.length s > max then Error Too_large else Ok s)
  with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | Eio.Buf_read.Buffer_limit_exceeded -> Error Too_large
  | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> Error Absent
  | e -> abort "load-max" e
let save (p : path) s = try Ok (Eio.Path.save ~create:(`Or_truncate 0o644) p s) with e -> err e
let append (p : path) s = try Ok (Eio.Path.save ~append:true ~create:(`If_missing 0o644) p s) with e -> err e
let mtime_opt (p : path) = try Some (Eio.Path.stat ~follow:true p).mtime with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None
type fs_error = No_entry | Not_dir | Denied of string | Outside of string | Errno of string | Unexpected of string [@@warning "-37"]
let fs_error_of = function
  | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.ENOENT, _, _)), _) | Unix.Unix_error (Unix.ENOENT, _, _) -> No_entry
  | Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied (Eio_unix.Unix_error ((Unix.EACCES | Unix.EPERM) as c, _, _))), _)
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error ((Unix.EACCES | Unix.EPERM) as c, _, _)), _)
  | Unix.Unix_error ((Unix.EACCES | Unix.EPERM) as c, _, _) -> Denied (Unix.error_message c)
  | Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) as e -> Outside (Printexc.to_string e)
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.ENOTDIR, _, _)), _) | Unix.Unix_error (Unix.ENOTDIR, _, _) -> Not_dir
  | Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (c, _, _)), _) | Unix.Unix_error (c, _, _) -> Errno (Unix.error_message c)
  | e -> Unexpected (Printexc.to_string e)
let fs_catch f = try Ok (f ()) with (Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e -> raise e | e -> Error (fs_error_of e)
(* a path holding a NUL byte names no file; it is refused before Eio sees it, so no backend's C-side
   check can raise outside the fiber *)
let nul_in (p : path) = String.contains (snd p) '\000'
let einval () = Errno (Unix.error_message Unix.EINVAL)
let load_res (p : path) = if nul_in p then Error (einval ()) else fs_catch (fun () -> Eio.Path.load p)
let mtime_res (p : path) = fs_catch (fun () -> (Eio.Path.stat ~follow:true p).mtime)
let realpath_res (p : path) =
  fs_catch (fun () ->
      ignore (Eio.Path.stat ~follow:true p);
      let s = Eio.Path.native_exn p in
      Eio_unix.run_in_systhread ~label:"realpath" (fun () -> Unix.realpath s))
let temp_dir (env : Eio_unix.Stdenv.base) : path =
  let t = Filename.get_temp_dir_name () in
  Eio.Path.( / ) env#fs (if Filename.is_relative t then "/tmp" else t)
let under_opt (p : path) s =
  if s = "" || s.[0] = '/' || String.contains s '\000' then None
  else
    let segs = List.filter (fun x -> x <> "" && x <> ".") (String.split_on_char '/' s) in
    if List.mem ".." segs then None else Some (List.fold_left Eio.Path.( / ) p segs)
let temp_prng = Domain.DLS.new_key (fun () -> Random.State.make_self_init ())
let temp_attempt (q : path) =
  match Eio.Path.save ~create:(`Exclusive 0o600) q "" with
  | () -> `Made
  | exception Eio.Io (Eio.Fs.E (Eio.Fs.Already_exists _), _) -> `Taken
  | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e) -> raise e
  | exception e -> `Failed (fs_error_of e)
let temp_file_res (p : path) ~prefix ~suffix =
  if String.contains prefix '/' || String.contains suffix '/' || String.contains prefix '\000' || String.contains suffix '\000'
  then Error (Unexpected "temp-file: bad affix")
  else
    let rec go n =
      let name = Printf.sprintf "%s%06x%s" prefix (Random.State.bits (Domain.DLS.get temp_prng) land 0xFFFFFF) suffix in
      let q = Eio.Path.( / ) p name in
      match temp_attempt q with
      | `Made -> Ok q
      | `Taken when n < 999 -> go (n + 1)
      | `Taken -> Error (Errno (Unix.error_message Unix.EEXIST))
      | `Failed e -> Error e
    in
    go 0
let unlink_res (p : path) = fs_catch (fun () -> Eio.Path.unlink p)

let kind_is k (p : path) =
  try Ok ((Eio.Path.stat ~follow:true p).kind = k)
  with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> Ok false
  | e -> err e

let is_file p = kind_is `Regular_file p
let is_directory p = kind_is `Directory p
let mkdirs (p : path) = try Ok (Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 p) with e -> err e
let read_dir (p : path) = try Ok (Eio.Path.read_dir p) with e -> err e
let rmtree (p : path) = try Ok (Eio.Path.rmtree ~missing_ok:true p) with e -> err e
type kind = File | Directory | Symlink | Special [@@warning "-37"]
let kind_of = function
  | `Regular_file -> Some File
  | `Directory -> Some Directory
  | `Symbolic_link -> Some Symlink
  | `Unknown | `Fifo | `Character_special | `Block_device | `Socket -> Some Special
  | `Not_found -> None
let kind_opt (p : path) = try kind_of (Eio.Path.kind ~follow:true p) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None
let link_kind_opt (p : path) = try kind_of (Eio.Path.kind ~follow:false p) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None
let size_opt (p : path) = try Some (Optint.Int63.to_int (Eio.Path.stat ~follow:true p).size) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None
let read_range (p : path) ~offset ~len : (string, read_error) result =
  try
    Eio.Path.with_open_in p (fun f ->
        let buf = Cstruct.create len in
        let rec go got =
          if got >= len then got
          else
            match Eio.File.pread f ~file_offset:(Optint.Int63.of_int (offset + got)) [ Cstruct.sub buf got (len - got) ] with
            | n -> go (got + n)
            | exception End_of_file -> got
        in
        let got = go 0 in
        Ok (Cstruct.to_string ~len:got buf))
  with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> Error Absent
  | e -> Error (Unreadable (Printexc.to_string e))
(* a source opened under a switch, read in bounded pieces; errors as fs_error, a closed source aborts.
   Every object is read through [nonblocking_source], which waits in Eio_unix.await_readable before each read, so a
   read with nothing to read is cancelled by a timeout or a switch on both backends. On Linux a FIFO reader polls as
   not ready until a writer has come and gone, so a FIFO with no writer yet waits and one whose writers have all left
   is end of input. *)
let nonblocking_source =
  let module S = struct
    type t = Eio_unix.Fd.t
    let read_methods = []
    let single_read t (buf : Cstruct.t) =
      let rec go () =
        match
          Eio_unix.Fd.use_exn "read" t (fun fd ->
              Eio_unix.await_readable fd;
              Unix.read_bigarray fd buf.Cstruct.buffer buf.Cstruct.off buf.Cstruct.len)
        with
        | 0 -> raise End_of_file
        | n -> n
        | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _) -> go ()
        | exception Unix.Unix_error (c, f, a) -> raise (Eio.Exn.create (Eio.Exn.X (Eio_unix.Unix_error (c, f, a))))
      in
      go ()
  end in
  Eio.Flow.Pi.source (module S)
(* whether a path's capability is unconfined (Stdenv.fs): only an unconfined directory resolves an
   absolute path; Stdenv.cwd and a root from open-dir refuse one as Permission_denied *)
let unconfined ((dir, _) : path) =
  match Eio.Path.stat ~follow:false (dir, "/") with
  | _ -> true
  | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e) -> raise e
  | exception _ -> false
(* the object a path names, as an O_PATH fd under [inner] with its fstat. An O_PATH open reads nothing:
   it does not release a FIFO's waiting writer and does not call a device's driver. Under a confined root the open is
   Eio's own confined resolution (Eio_posix.Low_level.openat relative to the root's fd: one component at a time,
   O_NOFOLLOW, ".." never above the root, a symlink read and resolved again under the root, an absolute target
   refused), which needs only systhreads and Unix calls and so runs under either backend; the last component is not
   followed by it (O_PATH with O_NOFOLLOW opens the symlink itself), so a symlink found there is read through the
   capability and its target resolved again the same way, at most 40 times. The link is read from that O_PATH fd
   itself (readlinkat with an empty name, Eio's own stub), not by its name again, so a rename of the name between the
   open and the read cannot make the read fail (a read by name fails with EINVAL once the name is no longer a link) or
   read another link; the fd is closed once read. An unconfined path is opened as named, symlinks followed. *)
(* Eio-upgrade risk: the link read below is the private Eio_unix.Private.read_link; a signature change fails the
   build, a behaviour change is caught only by the unit case "stream: a confined root never opens an object outside it
   while x is swapped to an escaping symlink". *)
let locate inner ((dir, rel) as p : path) : Eio_unix.Fd.t * Unix.LargeFile.stats =
  let module L = Eio_posix.Low_level in
  let flags = L.Open_flags.(rdonly +? path) in
  let at =
    if unconfined p then fun r -> L.openat ~sw:inner ~mode:0 L.Fs r flags
    else
      let root = Eio.Path.open_in ~sw:inner (dir, ".") in
      match Eio_unix.Resource.fd_opt root with
      | Some rfd -> fun r -> L.openat ~sw:inner ~mode:0 (L.Fd rfd) r flags
      | None -> failwith "open-in: the root has no file descriptor"
  in
  let rec go r n =
    let fd = at r in
    match Eio_unix.Fd.use_exn "open-in" fd Unix.LargeFile.fstat with
    | { st_kind = Unix.S_LNK; _ } ->
        let target =
          Fun.protect ~finally:(fun () -> Eio_unix.Fd.close fd) (fun () ->
              if n >= 40 then raise (Unix.Unix_error (Unix.ELOOP, "open-in", r));
              Eio_unix.run_in_systhread ~label:"open-in" (fun () -> Eio_unix.Private.read_link (Some fd) ""))
        in
        go (if Filename.is_relative target then Filename.concat (Filename.dirname r) target else target) (n + 1)
    | st -> (fd, st)
  in
  go rel 0
(* Unix.file_descr is the descriptor number on Unix *)
let fd_number (fd : Unix.file_descr) : int = Obj.magic fd
(* one O_PATH resolution (above), the kind from fstat on that fd, then the same inode opened for
   reading with O_NONBLOCK through /proc/self/fd (a magic link to the object itself, not a path resolved again), so
   no swap of the path can change what is opened, the open never waits for a FIFO's writer, and a FIFO, a device or a
   regular file is read the same way. The fd is attached to [sw] last; when [sw] finished during the open, Eio's
   release hook closes it and the stale abort follows. *)
let open_in_res sw (p : path) : (source, fs_error) result =
  if nul_in p then Error (einval ())
  else if Eio_posix.Low_level.Open_flags.path = None then Error (Errno "open-in needs O_PATH (Linux)")
  else
    match Eio.Switch.check sw with
    | exception (Invalid_argument _ as e) -> stale "open-in" e
    | () -> (
        match
          Eio.Switch.run (fun inner ->
              let fd, st = locate inner p in
              match st.st_kind with
              | Unix.S_DIR -> Error (Errno (Unix.error_message Unix.EISDIR))
              | _ -> (
                  let proc = Printf.sprintf "/proc/self/fd/%d" (Eio_unix.Fd.use_exn "open-in" fd fd_number) in
                  match Unix.openfile proc [ Unix.O_RDONLY; Unix.O_NONBLOCK; Unix.O_CLOEXEC; Unix.O_NOCTTY ] 0 with
                  | raw -> Ok raw
                  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error (Errno "open-in needs /proc mounted")))
        with
        | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e) -> raise e
        | exception e -> Error (fs_error_of e)
        | Error e -> Error e
        | Ok raw -> (
            match Eio_unix.Fd.of_unix ~sw ~blocking:false ~close_unix:true raw with
            | fd -> Ok (Eio.Resource.T (fd, nonblocking_source))
            | exception (Invalid_argument _ as e) -> stale "open-in" e))
(* the buffer is at most 64 KiB whatever [max] is; a read returns at most the buffer anyway *)
let read_some (s : source) ~max : (string option, fs_error) result =
  let buf = Cstruct.create (Stdlib.min max 65536) in
  match Eio.Flow.single_read s buf with
  | n -> Ok (Some (Cstruct.to_string ~len:n buf))
  | exception End_of_file -> Ok None
  | exception (Invalid_argument _ as e) -> stale "read" e
  | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e) -> raise e
  | exception e -> Error (fs_error_of e)
let read_exact (s : source) ~len : (string option, fs_error) result =
  let buf = Cstruct.create len in
  let rec go got =
    if got >= len then Ok (Some (Cstruct.to_string buf))
    else
      match Eio.Flow.single_read s (Cstruct.sub buf got (len - got)) with
      | n -> go (got + n)
      | exception End_of_file ->
          if got = 0 then Ok None else Error (Unexpected (Printf.sprintf "short read: %d of %d bytes before end of input" got len))
  in
  match go 0 with
  | r -> r
  | exception (Invalid_argument _ as e) -> stale "read" e
  | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e) -> raise e
  | exception e -> Error (fs_error_of e)
let with_timeout_opt (c : clock) d f =
  if Nl_rt.Wide.compare d Nl_rt.Wide.zero <= 0 then None
  else match Eio.Time.with_timeout c (Nl_rt.Wide.to_float d /. 1e6) (fun () -> Ok (f ())) with Ok v -> Some v | Error `Timeout -> None
let fiber_map ?max_fibers f l = Eio.Fiber.List.map ?max_fibers f l

type process_mgr = Eio_unix.Process.mgr_ty Eio.Resource.t
type semaphore = Eio.Semaphore.t
type failure = Missing of string | Failed of int * string * string | Signaled of int * string * string | Not_run of string [@@warning "-37"]
(* Eio reports OCaml's signal numbers (Sys.sigkill = -7); the Linux number of each named one, others as given *)
let signal_number n =
  match
    List.assoc_opt n
      [ (Sys.sighup, 1); (Sys.sigint, 2); (Sys.sigquit, 3); (Sys.sigill, 4); (Sys.sigtrap, 5); (Sys.sigabrt, 6); (Sys.sigbus, 7);
        (Sys.sigfpe, 8); (Sys.sigkill, 9); (Sys.sigusr1, 10); (Sys.sigsegv, 11); (Sys.sigusr2, 12); (Sys.sigpipe, 13);
        (Sys.sigalrm, 14); (Sys.sigterm, 15); (Sys.sigchld, 17); (Sys.sigcont, 18); (Sys.sigstop, 19); (Sys.sigtstp, 20);
        (Sys.sigttin, 21); (Sys.sigttou, 22); (Sys.sigurg, 23); (Sys.sigxcpu, 24); (Sys.sigxfsz, 25); (Sys.sigvtalrm, 26);
        (Sys.sigprof, 27); (Sys.sigpoll, 29); (Sys.sigsys, 31) ]
  with
  | Some k -> k
  | None -> n
(* eio_posix reaps a child only when its SIGCHLD handler, an OCaml handler, broadcasts. A SIGCHLD that
   reaches the main thread after caml_enter_blocking_section's last pending-signal check and before the kernel enters
   ppoll is only recorded by the runtime's C handler; ppoll then sleeps with no timeout, the OCaml handler never runs
   and the child stays a zombie. While [f] runs, a fiber wakes the scheduler every [reap_period] seconds; the wake-up
   returns the main thread to OCaml, which runs the recorded handler. The fiber is shielded from cancellation and
   stopped only once [f] has returned or raised, so the reap a cancelled switch does on release is covered too. A
   child reaped within the period costs one timer set and cancelled. *)
let reap_period = 0.1
let reap_watch f =
  let stop, set_stop = Eio.Promise.create () in
  snd
    (Eio.Fiber.pair
       (fun () ->
         Eio.Cancel.protect (fun () ->
             Eio.Fiber.first (fun () -> Eio.Promise.await stop) (fun () -> while true do Eio_unix.sleep reap_period done)))
       (fun () -> Fun.protect ~finally:(fun () -> Eio.Promise.resolve set_stop ()) f))
let run mgr args = match reap_watch (fun () -> Eio.Process.run mgr args) with () -> Ok () | exception e -> err e
let read mgr args =
  let out = Buffer.create 4096 in
  match reap_watch (fun () -> Eio.Process.run mgr ~stdout:(Eio.Flow.buffer_sink out) args) with
  | () -> Ok (Buffer.contents out)
  | exception e -> err e
(* the child's stdout and stderr go to buffer sinks given to spawn, which copies each pipe to its
   buffer in a fiber of the switch; the switch returns only when both copies reached end of input and the status was
   awaited, so every byte the child wrote is kept on every path, and nothing is raised inside the switch; the status
   is awaited in the same switch as the copies, so the child is reaped. Because both pipes are read to end of input,
   a grandchild that keeps them open holds capture until it exits; a cancellation kills only the direct child (per
   Eio's source; no test covers it). A failure to start is Not_run, Missing for a program not found; a cancellation,
   Out_of_memory and Stack_overflow are re-raised. The switch runs under reap_watch. *)
let capture mgr args =
  let out = Buffer.create 4096 and errb = Buffer.create 1024 in
  match
    reap_watch (fun () ->
        Eio.Switch.run (fun sw ->
            Eio.Process.await (Eio.Process.spawn ~sw mgr ~stdout:(Eio.Flow.buffer_sink out) ~stderr:(Eio.Flow.buffer_sink errb) args)))
  with
  | `Exited 0 -> Ok (Buffer.contents out)
  | `Exited n -> Error (Failed (n, Buffer.contents out, Buffer.contents errb))
  | `Signaled n -> Error (Signaled (signal_number n, Buffer.contents out, Buffer.contents errb))
  | exception Eio.Io (Eio.Process.E (Eio.Process.Executable_not_found m), _) -> Error (Missing m)
  | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e) -> raise e
  | exception e -> Error (Not_run (Printexc.to_string e))
let with_acquire sem f = Eio.Semaphore.acquire sem; Fun.protect f ~finally:(fun () -> Eio.Semaphore.release sem)

type mono = Eio.Time.Mono.ty Eio.Resource.t
let mono_clock (env : Eio_unix.Stdenv.base) : mono = env#mono_clock
let clock_now (c : clock) = Nl_rt.Wide.of_float_floor (Eio.Time.now c *. 1e6)
let clock_sleep (c : clock) d = if Nl_rt.Wide.compare d Nl_rt.Wide.zero > 0 then Eio.Time.sleep c (Nl_rt.Wide.to_float d /. 1e6)
let clock_sleep_until (c : clock) t = Eio.Time.sleep_until c (Nl_rt.Wide.to_float t /. 1e6)
let mono_now (m : mono) = Int64.to_int (Mtime.to_uint64_ns (Eio.Time.Mono.now m)) / 1000
let mono_sleep (m : mono) d = if Nl_rt.Wide.compare d Nl_rt.Wide.zero > 0 then Eio.Time.Mono.sleep m (Nl_rt.Wide.to_float d /. 1e6)
let mono_since (now : int) start = Nl_rt.Wide.of_int (now - start)
let mono_add (s : int) d = s + Nl_rt.Wide.to_int d
let mono_before a b = a < b
let mono_to_stamp (s : int) : float = float_of_int s /. 1000.
let us_of_seconds t = Nl_rt.Wide.of_float_floor (t *. 1e6)
let modified_opt (p : path) = try Some (us_of_seconds (Eio.Path.stat ~follow:true p).mtime) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None
let modified_res (p : path) = fs_catch (fun () -> us_of_seconds (Eio.Path.stat ~follow:true p).mtime)
let zone_name_ok n =
  String.length n > 0 && String.length n <= 64
  && List.for_all
       (fun seg -> seg <> "" && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '+' | '-' -> true | _ -> false) seg)
       (String.split_on_char '/' n)
let read_capped (p : path) =
  try Some (Eio.Path.with_open_in p (fun f -> Eio.Buf_read.take_all (Eio.Buf_read.of_flow ~max_size:1_048_577 f)))
  with Eio.Cancel.Cancelled _ as e -> raise e | _ -> None
let load_zone_opt (p : path) name =
  if not (zone_name_ok name) then None
  else match read_capped (Eio.Path.( / ) p name) with None -> None | Some b -> Nl_rt.Time.tz_of_tzif name b
let after_zoneinfo s =
  let key = "zoneinfo/" in
  let kl = String.length key and sl = String.length s in
  let rec find i = if i + kl > sl then None else if String.sub s i kl = key then Some (String.sub s (i + kl) (sl - i - kl)) else find (i + 1) in
  find 0
let local_zone_with ~(getenv : string -> string option) ~(fs : path) ~(localtime : string) =
  match getenv "TZ" with
  | Some ("" | "UTC") -> Some Nl_rt.Time.tz_utc_zone
  | Some s -> (
      let n = if s.[0] = ':' then String.sub s 1 (String.length s - 1) else s in
      if String.length n > 0 && n.[0] = '/' then
        let name = match after_zoneinfo n with Some z when z <> "" -> z | _ -> n in
        match read_capped (Eio.Path.( / ) fs n) with None -> None | Some b -> Nl_rt.Time.tz_of_tzif name b
      else
        match load_zone_opt (Eio.Path.( / ) fs "/usr/share/zoneinfo") n with
        | Some z -> Some z
        | None -> Nl_rt.Time.tz_of_posix s)
  | None -> (
      let lt = Eio.Path.( / ) fs localtime in
      let name =
        match (try Ok (Eio.Path.read_link lt) with Eio.Cancel.Cancelled _ as e -> raise e | e -> Error e) with
        | Ok target -> (match after_zoneinfo target with Some n -> n | None -> "localtime")
        | Error _ -> "localtime"
      in
      match read_capped lt with None -> None | Some b -> Nl_rt.Time.tz_of_tzif name b)
let local_zone_opt (env : Eio_unix.Stdenv.base) = local_zone_with ~getenv:Sys.getenv_opt ~fs:(Eio.Stdenv.fs env) ~localtime:"/etc/localtime"
let deploy_select (_ : Eio_unix.Stdenv.base) table = Nl_rt.Deploy.select_with ~getenv:Sys.getenv_opt ~under_test:(Nl_rt.Deploy.marked ~getenv:Sys.getenv_opt ~in_process:(Nl_rt.under_test ())) table
let getenv_opt_with ~(getenv : string -> string option) name = match getenv name with None | Some "" -> None | Some v -> Some v
let getenv_opt (_ : Eio_unix.Stdenv.base) name = getenv_opt_with ~getenv:Sys.getenv_opt name
let exit (_ : Eio_unix.Stdenv.base) code = Stdlib.exit code

type 'a stream = { s : 'a Eio.Stream.t; cap : int } [@@warning "-69"]
let stream_make cap = { s = Eio.Stream.create cap; cap }
let stream_add st x = Eio.Stream.add st.s x
let stream_take st = Eio.Stream.take st.s
let stream_try_add st x = if Eio.Stream.length st.s < st.cap then (Eio.Stream.add st.s x; true) else false
let stream_try_take st = Eio.Stream.take_nonblocking st.s
let stream_length st = Eio.Stream.length st.s

type ('k, 'v, 'e) flight_state = { cache : ('k, 'v) Nl_rt.Bounded.Cache.t; inflight : ('k, ('v, 'e) result option Eio.Promise.t) Hashtbl.t } [@@warning "-69"]
type ('k, 'v, 'e) flight = ('k, 'v, 'e) flight_state Nl_rt.Guard.t
let flight_make ~cap ?policy ?weight ?max_weight ?ttl_ms () : ('k, 'v, 'e) flight =
  Nl_rt.Guard.create (fun () -> { cache = Nl_rt.Bounded.Cache.make ~cap ?policy ?weight ?max_weight ?ttl_ms (); inflight = Hashtbl.create 8 })
let flight_unmark st k p = match Hashtbl.find_opt st.inflight k with Some q when q == p -> Hashtbl.remove st.inflight k | _ -> ()
let flight_get fl ~now k compute =
  let lead p u =
    Fun.protect
      ~finally:(fun () ->
        Nl_rt.Guard.with_lock fl (fun st -> flight_unmark st k p);
        ignore (Eio.Promise.try_resolve u None))
      (fun () ->
        let r = compute () in
        Nl_rt.Guard.with_lock fl (fun st ->
            (match r with Ok v -> ignore (Nl_rt.Bounded.Cache.add st.cache ~now k v) | Error _ -> ());
            flight_unmark st k p);
        ignore (Eio.Promise.try_resolve u (Some r));
        r)
  in
  let rec go () =
    let step =
      Nl_rt.Guard.with_lock fl (fun st ->
          match Nl_rt.Bounded.Cache.find_opt st.cache ~now k with
          | Some v -> `Hit v
          | None -> (
              match Hashtbl.find_opt st.inflight k with
              | Some p -> `Wait p
              | None ->
                  let p, u = Eio.Promise.create () in
                  Hashtbl.replace st.inflight k p;
                  `Lead (p, u)))
    in
    match step with
    | `Hit v -> Ok v
    | `Wait p -> (match Eio.Promise.await p with Some r -> r | None -> go ())
    | `Lead (p, u) -> lead p u
  in
  go ()
let flight_find fl ~now k = Nl_rt.Guard.with_lock fl (fun st -> Nl_rt.Bounded.Cache.find_opt st.cache ~now k)
let flight_remove fl k = Nl_rt.Guard.with_lock fl (fun st -> Nl_rt.Bounded.Cache.remove st.cache k)
let flight_length fl = Nl_rt.Guard.with_lock fl (fun st -> Nl_rt.Bounded.Cache.length st.cache)
let flight_in_flight fl = Nl_rt.Guard.with_lock fl (fun st -> Hashtbl.length st.inflight)
let flight_sweep fl ~now = Nl_rt.Guard.with_lock fl (fun st -> Nl_rt.Bounded.Cache.sweep st.cache ~now)

type disk_entry = { size : int; mutable seq : int } [@@warning "-69"]
type disk_state = { dir : path; max_bytes : int; max_files : int option; lru : bool; index : (string, disk_entry) Hashtbl.t; writing : (string, unit) Hashtbl.t; mutable bytes : int; mutable next : int } [@@warning "-69"]
type disk = disk_state Nl_rt.Guard.t
let disk_is_tmp s =
  let n = String.length s in
  let rec go i = i + 7 <= n && (String.sub s i 7 = ".nltmp-" || go (i + 1)) in
  go 0
let disk_key_ok k =
  let seg s =
    s <> "" && s <> "." && s <> ".." && String.length s <= 200 && (not (disk_is_tmp s))
    && String.for_all (function 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '.' | '_' | '-' -> true | _ -> false) s
  in
  k <> "" && String.length k <= 1024 && List.for_all seg (String.split_on_char '/' k)
let disk_read (p : path) ~max =
  let max = Stdlib.min max (Stdlib.max_int - 1) in
  try
    Eio.Path.with_open_in p (fun f ->
        let s = Eio.Buf_read.take_all (Eio.Buf_read.of_flow ~max_size:(max + 1) f) in
        if String.length s > max then None else Some s)
  with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | _ -> None
let disk_unlink (p : path) =
  try Ok (Eio.Path.unlink p) with Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> Ok () | e -> err e
let disk_evict st ~keep =
  let over () = st.bytes > st.max_bytes || match st.max_files with Some m -> Hashtbl.length st.index > m | None -> false in
  let pick k en best =
    if Some k = keep || Hashtbl.mem st.writing k then best
    else match best with Some (_, b) when b.seq <= en.seq -> best | _ -> Some (k, en)
  in
  let rec go acc =
    if not (over ()) then acc
    else
      match Hashtbl.fold pick st.index None with
      | None -> acc
      | Some (k, en) ->
          Hashtbl.remove st.index k;
          st.bytes <- st.bytes - en.size;
          go ((k, en) :: acc)
  in
  go []
let disk_reindex st k en =
  if not (Hashtbl.mem st.index k) then (
    Hashtbl.replace st.index k en;
    st.bytes <- st.bytes + en.size)
let disk_make ~dir ~max_bytes ?max_files ?(policy = Nl_rt.Bounded.Fifo) () =
  try
    match mkdirs dir with
    | Error m -> Error m
    | Ok () ->
        let found = ref [] in
        let rec walk rel p =
          List.iter
            (fun name ->
              let r = if rel = "" then name else rel ^ "/" ^ name in
              let q = join p name in
              match Eio.Path.kind ~follow:false q with
              | `Directory -> walk r q
              | `Regular_file ->
                  if disk_is_tmp name then ignore (disk_unlink q)
                  else if disk_key_ok r then
                    let s = Eio.Path.stat ~follow:false q in
                    found := (s.mtime, r, Optint.Int63.to_int s.size) :: !found
              | _ -> ())
            (Eio.Path.read_dir p)
        in
        walk "" dir;
        let st =
          { dir; max_bytes; max_files; lru = policy = Nl_rt.Bounded.Lru; index = Hashtbl.create 64; writing = Hashtbl.create 8; bytes = 0; next = 0 }
        in
        List.iter
          (fun (_, r, size) ->
            Hashtbl.replace st.index r { size; seq = st.next };
            st.next <- st.next + 1;
            st.bytes <- st.bytes + size)
          (List.sort compare !found);
        let evicted = disk_evict st ~keep:None in
        Eio.Cancel.protect (fun () -> List.iter (fun (k, en) -> match disk_unlink (join dir k) with Ok () -> () | Error _ -> disk_reindex st k en) evicted);
        Ok (Nl_rt.Guard.create (fun () -> st))
  with e -> err e
let disk_get_opt d key =
  if not (disk_key_ok key) then None
  else
    let found =
      Nl_rt.Guard.with_lock d (fun st ->
          match Hashtbl.find_opt st.index key with
          | None -> None
          | Some en ->
              if st.lru then (
                en.seq <- st.next;
                st.next <- st.next + 1);
              Some (st.dir, st.max_bytes, en))
    in
    match found with
    | None -> None
    | Some (dir, max, en) -> (
        match disk_read (join dir key) ~max with
        | Some s -> Some s
        | None ->
            let gone = try Eio.Path.kind ~follow:false (join dir key) = `Not_found with Eio.Io _ -> false in
            if gone then
              Nl_rt.Guard.with_lock d (fun st ->
                  match Hashtbl.find_opt st.index key with
                  | Some e when e == en ->
                      Hashtbl.remove st.index key;
                      st.bytes <- st.bytes - en.size
                  | _ -> ());
            None)
let disk_tmp_seq = Atomic.make 0
let disk_no_symlink (dir : path) key =
  let rec go p = function
    | [] | [ _ ] -> Ok ()
    | seg :: rest -> (
        let p = if p = "" then seg else p ^ "/" ^ seg in
        match Eio.Path.kind ~follow:false (join dir p) with
        | `Symbolic_link -> Error "disk: symlink in key path"
        | `Directory -> go p rest
        | _ -> Ok ())
  in
  try go "" (String.split_on_char '/' key) with e -> err e
let disk_write (dir : path) key body =
  match disk_no_symlink dir key with
  | Error m -> Error m
  | Ok () -> (
      let parent = match String.rindex_opt key '/' with Some i -> mkdirs (join dir (String.sub key 0 i)) | None -> Ok () in
      match parent with
      | Error m -> Error m
      | Ok () -> (
          let tmp = join dir (key ^ ".nltmp-" ^ string_of_int (Unix.getpid ()) ^ "-" ^ string_of_int (Atomic.fetch_and_add disk_tmp_seq 1)) in
          let saved = ref false in
          try
            Eio.Path.save ~create:(`Exclusive 0o644) tmp body;
            saved := true;
            Eio.Path.rename tmp (join dir key);
            Ok ()
          with e ->
            let collided = match e with Eio.Io (Eio.Fs.E (Eio.Fs.Already_exists _), _) -> not !saved | _ -> false in
            if not collided then Eio.Cancel.protect (fun () -> try Eio.Path.unlink tmp with _ -> ());
            err e))
let disk_put d key body =
  if not (disk_key_ok key) then Error "disk: bad key"
  else
    let step =
      Nl_rt.Guard.with_lock d (fun st ->
          if String.length body > st.max_bytes then `Heavy
          else if Hashtbl.mem st.writing key then `Busy
          else (
            Hashtbl.replace st.writing key ();
            `Write st.dir))
    in
    match step with
    | `Heavy -> Ok Nl_rt.Bounded.Too_heavy
    | `Busy -> Error "disk: key in flight"
    | `Write dir -> (
        let unmark st = Hashtbl.remove st.writing key in
        let r = try disk_write dir key body with e -> Nl_rt.Guard.with_lock d unmark; raise e in
        match r with
        | Error m ->
            Nl_rt.Guard.with_lock d unmark;
            Error m
        | Ok () ->
            let size = String.length body in
            let evicted =
              Nl_rt.Guard.with_lock d (fun st ->
                  unmark st;
                  let seq = st.next in
                  (match Hashtbl.find_opt st.index key with
                   | Some old ->
                       st.bytes <- st.bytes - old.size + size;
                       if st.lru then st.next <- seq + 1;
                       Hashtbl.replace st.index key { size; seq = (if st.lru then seq else old.seq) }
                   | None ->
                       st.next <- seq + 1;
                       st.bytes <- st.bytes + size;
                       Hashtbl.replace st.index key { size; seq });
                  let evicted = disk_evict st ~keep:(Some key) in
                  List.iter (fun (k, _) -> Hashtbl.replace st.writing k ()) evicted;
                  evicted)
            in
            (match evicted with
             | [] -> ()
             | _ ->
                 let failed = Eio.Cancel.protect (fun () -> List.filter (fun (k, _) -> Result.is_error (disk_unlink (join dir k))) evicted) in
                 Nl_rt.Guard.with_lock d (fun st ->
                     List.iter (fun (k, _) -> Hashtbl.remove st.writing k) evicted;
                     List.iter (fun (k, en) -> disk_reindex st k en) failed));
            Ok Nl_rt.Bounded.Stored)
let disk_remove d key =
  if not (disk_key_ok key) then Error "disk: bad key"
  else
    let step =
      Nl_rt.Guard.with_lock d (fun st ->
          if Hashtbl.mem st.writing key then `Busy
          else
            match Hashtbl.find_opt st.index key with
            | None -> `Absent
            | Some en ->
                Hashtbl.remove st.index key;
                st.bytes <- st.bytes - en.size;
                Hashtbl.replace st.writing key ();
                `Unlink (st.dir, en))
    in
    match step with
    | `Busy -> Error "disk: key in flight"
    | `Absent -> Ok ()
    | `Unlink (dir, en) ->
        let r = Eio.Cancel.protect (fun () -> disk_unlink (join dir key)) in
        Nl_rt.Guard.with_lock d (fun st ->
            Hashtbl.remove st.writing key;
            match r with Ok () -> () | Error _ -> disk_reindex st key en);
        r
let disk_length d = Nl_rt.Guard.with_lock d (fun st -> Hashtbl.length st.index)
let disk_bytes d = Nl_rt.Guard.with_lock d (fun st -> st.bytes)
