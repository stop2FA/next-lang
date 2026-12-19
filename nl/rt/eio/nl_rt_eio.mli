(** Eio shims for emitted nl programs (spec 11 §3, §6): the [Eio.*] prelude items
    ([nl/prelude/eio.nli]) whose OCaml functions take labelled arguments, raise, or return
    a type that needs a coercion are routed here. No function raises: an Eio error a
    program can trigger prints ["nl: <what>: <exception>"] to stderr and exits 2: connection
    refused, address in use, bad host, buffer limit, and the two [Invalid_argument]s Eio raises
    for a flow or socket used after it was closed ({!close}, or its switch finishing) and for a
    switch used after {!switch_run} returned (a [sw] that escaped it). *)

type sw = Eio.Switch.t
(** A switch: the scope that owns sockets and flows ([Eio.Switch.run]). *)

type net = [ `Unix | `Generic ] Eio.Net.ty Eio.Resource.t
(** The network capability, as [Eio_unix.Stdenv.base]'s [net]. *)

type clock = float Eio.Time.clock_ty Eio.Resource.t
(** The wall clock, as [Eio_unix.Stdenv.base]'s [clock]. *)

type source = Eio.Flow.source_ty Eio.Resource.t
(** A readable byte stream (stdin, a socket coerced to its read side). *)

type sink = Eio.Flow.sink_ty Eio.Resource.t
(** A writable byte stream (stdout, a socket via {!sink_of_flow}). *)

type flow = [ `Unix | `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t
(** A connected stream socket, as [Eio.Net.accept]/[Eio.Net.connect] return for {!net}. *)

type socket = [ `Unix | `Generic ] Eio.Net.listening_socket_ty Eio.Resource.t
(** A listening socket, as [Eio.Net.listen] returns for {!net}. *)

type buf_read = Eio.Buf_read.t
(** A buffered reader over a flow. *)

val switch_run : (sw -> 'a) -> 'a
(** [Eio.Switch.run]: runs the function with a fresh switch; everything attached to it is
    closed when the function returns. *)

val stdout : Eio_unix.Stdenv.base -> sink
(** [env#stdout], coerced to {!sink}. *)

val stderr : Eio_unix.Stdenv.base -> sink
(** [env#stderr], coerced to {!sink}: the prelude's [Eio.Stdenv.stderr]. *)

val stdin : Eio_unix.Stdenv.base -> source
(** [env#stdin], coerced to {!source}. *)

val listen : ?backlog:int -> sw -> net -> string -> int -> socket
(** [listen sw net host port] listens on TCP [host:port] with [~reuse_addr:true] and [~backlog] (default 16, the
    backlog [Eio.Net.listen] keeps; [Web.serve] passes its own).
    [host] is a dotted IPv4/IPv6 literal (["127.0.0.1"], ["0.0.0.0"], ["::1"]); a bad host or
    a failed bind aborts. *)

val accept : sw -> socket -> flow * string
(** Waits for a connection; returns it with the peer address printed by [Eio.Net.Sockaddr.pp]
    (["tcp:127.0.0.1:40000"]). An accept error aborts. *)

val connect : sw -> net -> string -> int -> flow
(** [connect sw net host port] opens a TCP connection; a bad host or a refused connection aborts. *)

val write : flow -> string -> unit
(** [Eio.Flow.copy_string]: writes the whole string; a write error (peer reset) aborts. *)

val copy_string : string -> sink -> unit
(** [Eio.Flow.copy_string] for a {!sink}; errors abort as for {!write}. *)

val read_all : flow -> string
(** Reads to end of input ([Eio.Buf_read.take_all], at most 1_000_000 bytes; beyond aborts). *)

val read_source : source -> string
(** {!read_all} for a {!source}. *)

val shutdown_send : flow -> unit
(** [Eio.Flow.shutdown flow `Send]: the peer reads end of input; the flow stays readable.
    An error aborts. *)

val close : flow -> unit
(** [Eio.Flow.close]. Closing a flow twice, or one already closed, is a no-op. *)

val buf_read : flow -> buf_read
(** [Eio.Buf_read.of_flow ~max_size:1_000_000]. *)

val line_opt : buf_read -> string option
(** The next line without its LF or CRLF terminator; [None] at end of input (or on a
    parse failure). A line longer than the buffer limit aborts. *)

val sink_of_flow : flow -> sink
(** The flow's write side, [(flow :> sink)]. *)

val sleep : clock -> float -> unit
(** [Eio.Time.sleep]: waits the given number of seconds. *)

val now : clock -> float
(** [Eio.Time.now]: seconds since the Unix epoch. *)

val fork : sw -> (unit -> unit) -> unit
(** [Eio.Fiber.fork ~sw f]: runs [f] in a new fiber attached to [sw]. *)

type path = Eio.Fs.dir_ty Eio.Path.t
(** A filesystem capability: a directory plus a relative name ([Eio.Path.t]). *)

val join : path -> string -> path
(** [Eio.Path.(/)]: the child path. *)

val load_opt : path -> string option
(** [Eio.Path.load]; [None] on any error. *)

val open_dir_opt : sw -> path -> path option
(** [Eio.Path.open_dir ~sw]: the directory opened as a confined root (a name joined to it cannot escape it: a [..] or a
    symlink leaving it fails at IO time). [None] when the lookup fails ([Eio.Io]): a missing path, a non-directory, no
    search permission on an ancestor, a symlink loop (ELOOP), no free file descriptor. A directory without read
    permission opens (the open uses [O_PATH]) and fails later, in [read_dir] or [load_opt] through it. A stale switch
    aborts; [Eio.Cancel.Cancelled] passes through. The root lives as long as [sw]. *)

type read_error = Too_large | Absent | Unreadable of string [@@warning "-37"]
(** {!load_max}'s and {!read_range}'s refusals; [Unreadable] only from {!read_range}. *)

val load_max : path -> max:int -> (string, read_error) result
(** The file when it has at most [max] bytes (at most [max + 1] are read); [Too_large] when it has more; [Absent] when it
    does not exist. [Eio.Cancel.Cancelled] is re-raised; any other error aborts. *)

val save : path -> string -> (unit, string) result
(** [Eio.Path.save ~create:(`Or_truncate 0o644)]; [Error] is [Printexc.to_string] of the exception. *)

val append : path -> string -> (unit, string) result
(** [Eio.Path.save ~append:true ~create:(`If_missing 0o644)]; errors as {!save}. *)

val mtime_opt : path -> float option
(** The modification time of [Eio.Path.stat ~follow:true]; [None] on any error. *)

type fs_error = No_entry | Not_dir | Denied of string | Outside of string | Errno of string | Unexpected of string [@@warning "-37"]
(** A classified filesystem error ({!fs_error_of}): [No_entry] a missing path or dangling symlink (ENOENT); [Not_dir] a
    non-directory ancestor (ENOTDIR); [Denied] EACCES/EPERM, with [Unix.error_message]; [Outside] any other Eio
    [Permission_denied] (a confined root's [..] or escaping symlink: EXDEV on eio_linux, [Outside_sandbox] /
    [Absolute_path] on eio_posix), with [Printexc.to_string]; [Errno] any other errno, with [Unix.error_message];
    [Unexpected] anything else, with [Printexc.to_string]. Only the [Outside]/[Unexpected] texts depend on the backend. *)

val fs_error_of : exn -> fs_error
(** The classification, first match wins: [Fs.E Not_found] or ENOENT; [Permission_denied] of
    EACCES/EPERM, or EACCES/EPERM in [Eio.Exn.X] or bare; any other [Permission_denied]; ENOTDIR; any
    other [Unix_error] (in [Eio.Exn.X] or bare); anything else. A caller re-raises
    [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] first (raw, they come out
    [Unexpected]); see {!fs_catch}. *)

val fs_catch : (unit -> 'a) -> ('a, fs_error) result
(** [Ok (f ())]; [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] re-raised; every other exception classified by {!fs_error_of}. Never aborts. *)

val load_res : path -> (string, fs_error) result
(** [Eio.Path.load], unbounded as {!load_opt}; [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] re-raised; every other exception classified by {!fs_error_of}. *)

val mtime_res : path -> (float, fs_error) result
(** The mtime (float seconds) of [Eio.Path.stat ~follow:true]; [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] re-raised; every other exception classified by {!fs_error_of}. *)

val realpath_res : path -> (string, fs_error) result
(** [Eio.Path.stat ~follow:true] through the capability (a confined root refuses an escape here: [Outside]), then
    [Unix.realpath] of [Eio.Path.native_exn] in a systhread; text, not authority. A symlink swapped between the stat
    and the realpath can resolve outside a confined root (TOCTOU, text only), and after an [open_dir_opt] root is
    renamed its native text still names the old directory (wrong text or [No_entry]). [Eio.Cancel.Cancelled],
    [Out_of_memory] and [Stack_overflow] re-raised; every other exception classified by {!fs_error_of}. *)

val temp_dir : Eio_unix.Stdenv.base -> path
(** [fs / t], [t] the domain's [Filename.get_temp_dir_name ()] ([TMPDIR] at Stdlib init, or [/tmp]) when absolute, else ["/tmp"]: a relative or empty value never re-roots under the cwd. Raises nothing. *)

val under_opt : path -> string -> path option
(** The string's [/]-separated segments joined under the dir, text only, no IO. [None] for [""], a leading [/], a NUL or
    any [..] segment; [.] and empty segments are dropped, and nothing left is the dir itself. A symlink inside an
    unconfined dir still escapes at use; an [open_dir_opt] root refuses it ([Outside]). On [Stdenv.fs] (native [""]) the
    result is relative, so it names a path under the process cwd. *)

val temp_attempt : path -> [ `Made | `Taken | `Failed of fs_error ]
(** One [Eio.Path.save ~create:(`Exclusive 0o600)] of an empty file: [`Made]; [`Taken] on [Fs.E Already_exists];
    [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] re-raised; [`Failed] of {!fs_error_of} otherwise. *)

val temp_file_res : path -> prefix:string -> suffix:string -> (path, fs_error) result
(** A fresh empty file [prefix ^ 6 hex ^ suffix] under the dir, mode [0o600], made by {!temp_attempt} with names from a
    domain-local self-initialised PRNG; up to 1000 names, then [Errno "File exists"]. A [/] or NUL in an affix is
    [Unexpected "temp-file: bad affix"] with no IO. *)

val unlink_res : path -> (unit, fs_error) result
(** [Eio.Path.unlink]: a missing name is [No_entry], a directory an [Errno] or [Denied] (kernel-dependent);
    [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] re-raised; every other exception classified by {!fs_error_of}. *)

val is_file : path -> (bool, string) result
(** Whether the path is a regular file; a missing path is [Ok false], other errors [Error]. *)

val is_directory : path -> (bool, string) result
(** Whether the path is a directory; a missing path is [Ok false], other errors [Error]. *)

val mkdirs : path -> (unit, string) result
(** [Eio.Path.mkdirs ~exists_ok:true ~perm:0o755]; errors as {!save}. *)

val read_dir : path -> (string list, string) result
(** [Eio.Path.read_dir]; errors as {!save}. *)

val rmtree : path -> (unit, string) result
(** [Eio.Path.rmtree ~missing_ok:true]: removes a directory tree or file; a missing path is [Ok ()]. Errors as {!save}. *)

type kind = File | Directory | Symlink | Special [@@warning "-37"]
(** A path's kind; [Special] is a FIFO, a socket, a character or block device, or a kind Eio does not know. *)

val kind_opt : path -> kind option
(** The kind of [Eio.Path.kind ~follow:true] (a symlink answers for its target); [None] when the path is missing or on
    any other error. [Eio.Cancel.Cancelled] is re-raised. *)

val link_kind_opt : path -> kind option
(** As {!kind_opt} with [~follow:false]: a symlink is [Symlink]. *)

val size_opt : path -> int option
(** The size in bytes of [Eio.Path.stat ~follow:true]; [None] on any error ([Eio.Cancel.Cancelled] re-raised). *)

val read_range : path -> offset:int -> len:int -> (string, read_error) result
(** At most [len] bytes from byte [offset] ([Eio.File.pread], no read of the prefix); fewer when the file ends first,
    [""] when [offset] is at or past the end. [Absent] when the path does not exist; [Too_large] is never produced.
    [Eio.Cancel.Cancelled] is re-raised; any other error is [Unreadable] with [Printexc.to_string] of the
    exception. [offset >= 0] and [len > 0] (the nl refinement). *)

val open_in_res : sw -> path -> (source, fs_error) result
(** The file opened for reading as a {!source}, closed when [sw] finishes (returns, raises or is cancelled). The path
    is resolved once, through the capability, by an [O_PATH] open that reads nothing (it does not release a FIFO's
    waiting writer or call a device's driver): under a confined root ([Stdenv.cwd], a root from [open-dir?]) by Eio's
    own confined resolution relative to the root's fd, so no object outside the root is ever opened, whatever is
    renamed or swapped for a symlink meanwhile; a symlink that stays inside the root is followed (at most 40), one
    that leaves it, an absolute path and [..] above the root are [Outside]; through [Stdenv.fs] symlinks are followed
    wherever they lead. The kind comes from [fstat] on that fd: a directory is refused ([Errno] of [EISDIR]); anything
    else is that same object opened with [O_NONBLOCK] through [/proc/self/fd] and read after
    [Eio_unix.await_readable], so the open never waits for a FIFO's writer and a read with nothing to read is
    cancellable on both backends; a FIFO with no writer yet waits for one and reads end of input once its writers have
    come and gone. A path holding a NUL byte is [Errno] of [EINVAL] before any IO; other failures are {!fs_error_of};
    [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] are re-raised; a switch that has finished, before the
    open or while it was in progress, aborts ([stale "open-in"]) with the fd closed. Linux only: it needs [O_PATH] and
    [/proc] mounted (an [Errno] otherwise). The final reopen through [/proc/self/fd/N] is an ordinary blocking
    system call: it does not block for a FIFO or a device ([O_NONBLOCK]), but a hung network filesystem would stall
    the domain. A symlink's target is read from its own [O_PATH] fd, not by its name again, so a rename between the two
    steps never fails the open. *)

val read_some : source -> max:int -> (string option, fs_error) result
(** One [Eio.Flow.single_read] into a buffer of [min max 65536] bytes, so at most [max] bytes:
    [Ok (Some s)] with 1 to [max] bytes, [Ok None] at end of input. A closed source aborts
    ([stale "read"]); [Cancelled] is re-raised; other errors are {!fs_error_of}. [0 < max <= 16 MiB]
    (the nl refinement). *)

val read_exact : source -> len:int -> (string option, fs_error) result
(** [len] bytes exactly, reading until they are all there: [Ok None] when the input ends before the first byte,
    [Error (Unexpected "short read: K of N bytes before end of input")] when it ends after K of them; errors as
    {!read_some}. *)

val with_timeout_opt : clock -> Nl_rt.Time.duration -> (unit -> 'a) -> 'a option
(** [Some (f ())] when [f] returns within the duration (microseconds); [None] when the duration passes first ([f]'s
    fiber is cancelled) or when it is zero or negative ([f] is not called). [f]'s own exception propagates. *)

val fiber_map : ?max_fibers:int -> ('a -> 'b) -> 'a list -> 'b list
(** [Eio.Fiber.List.map]: one fiber per element (at most [max_fibers] at once, [> 0]), results in list order; the
    first exception cancels the others and is re-raised. *)

type process_mgr = Eio_unix.Process.mgr_ty Eio.Resource.t
(** The process-manager capability, as [Eio.Stdenv.process_mgr] returns it. *)

type semaphore = Eio.Semaphore.t
(** A counting semaphore ([Eio.Semaphore.t]). *)

type failure = Missing of string | Failed of int * string * string | Signaled of int * string * string | Not_run of string [@@warning "-37"]
(** Why {!capture} failed: [Missing m] the program [m] is not installed; [Failed (code, stdout, stderr)] it exited with
    [code] (not 0); [Signaled (signo, stdout, stderr)] a signal killed it, [signo] in Linux numbering ({!signal_number});
    [Not_run text] it could not be started ([execve] refused, ...), [text] the exception. *)

val signal_number : int -> int
(** The Linux number of an OCaml signal number ([Sys.sigkill] is 9); a number OCaml does not name is returned as given. *)

val reap_period : float
(** 0.1: the seconds between the wake-ups {!reap_watch} makes. *)

val reap_watch : (unit -> 'a) -> 'a
(** [f ()], with a fiber that wakes the scheduler every {!reap_period} seconds until [f] has returned or raised,
    shielded from cancellation so a cancelled switch's reap is covered too. eio_posix reaps a child when its OCaml
    SIGCHLD handler runs; a SIGCHLD that arrives just before the main thread enters [ppoll] is only recorded and
    [ppoll] waits with no timeout, so without a wake-up the child stays a zombie and the wait never ends. {!run},
    {!read} and {!capture} wait under it; on eio_linux (process descriptors) the wake-ups change nothing. *)

val run : process_mgr -> string list -> (unit, string) result
(** [Eio.Process.run] with stdio inherited; [Error] is [Printexc.to_string] of the exception (cancellation propagates). *)

val read : process_mgr -> string list -> (string, string) result
(** The program's stdout on exit 0 (stderr inherited); errors as {!run}. *)

val capture : process_mgr -> string list -> (string, failure) result
(** The program's stdout on exit 0, with stderr captured too; a missing program is [Missing], a non-zero exit [Failed] and
    death by a signal [Signaled], both with both buffers complete (both pipes are read to end of input before capture
    returns); any other exception but a cancellation, [Out_of_memory] or [Stack_overflow] is [Not_run]. Because both
    pipes are read to end of input, a child that leaves a background process holding its stdout or stderr makes
    capture wait until that process exits or closes them, even after the child itself has failed; a cancellation (wrap
    the call in [Clock.with-timeout?] to bound it) kills only the direct child, not such a grandchild (per Eio's
    source; no test covers it). It waits under {!reap_watch}: on eio_posix a lost SIGCHLD delays its return by about
    one {!reap_period} plus scheduling delay (not a hard bound), not forever. *)

val with_acquire : semaphore -> (unit -> 'a) -> 'a
(** Acquires one unit, runs the function, releases the unit however it ends. *)

type mono = Eio.Time.Mono.ty Eio.Resource.t
(** The monotonic clock ([Eio_unix.Stdenv.base]'s [mono_clock]). *)

val mono_clock : Eio_unix.Stdenv.base -> mono
val clock_now : clock -> Nl_rt.Time.instant
(** Wall time as microseconds since the epoch ([Eio.Time.now] x 1e6, floored). *)

val clock_sleep : clock -> Nl_rt.Time.duration -> unit
(** Sleeps for the given microseconds; zero or negative returns at once. *)

val clock_sleep_until : clock -> Nl_rt.Time.instant -> unit
(** Sleeps until the given epoch microseconds; a past instant returns at once. *)

val mono_now : mono -> int
(** The monotonic stamp in microseconds ([Mtime.to_uint64_ns] / 1000); meaningless outside the process. *)

val mono_sleep : mono -> Nl_rt.Time.duration -> unit
val mono_since : int -> int -> Nl_rt.Time.duration
(** [mono_since now start] is [now - start]; a stamp stays an [int] (Eio-only). *)

val mono_add : int -> Nl_rt.Time.duration -> int
val mono_before : int -> int -> bool
val mono_to_stamp : int -> float
(** A monotonic stamp (microseconds) as a [Nl_rt.Bounded.stamp] (milliseconds). *)

val us_of_seconds : float -> Nl_rt.Time.instant
(** Seconds to microseconds, floored (a pre-1970 time is negative). *)

val modified_opt : path -> Nl_rt.Time.instant option
(** [Eio.Path.stat]'s mtime in microseconds; [None] when the path cannot be statted. *)

val modified_res : path -> (Nl_rt.Time.instant, fs_error) result
(** {!us_of_seconds} of {!mtime_res}'s mtime; [Eio.Cancel.Cancelled], [Out_of_memory] and [Stack_overflow] re-raised; every other exception classified by {!fs_error_of}. *)

val load_zone_opt : path -> string -> Nl_rt.Time.tz option
(** [load_zone_opt dir "Area/City"]: the name must match [[A-Za-z0-9_+-]+(/[A-Za-z0-9_+-]+)*] and be at most 64
    bytes (checked before any IO); the file at most 1 MiB. Any failure is [None]. *)

val after_zoneinfo : string -> string option
(** The text after the first ["zoneinfo/"] in a path, the zone name of a TZif file under a zoneinfo tree. *)

val local_zone_with : getenv:(string -> string option) -> fs:path -> localtime:string -> Nl_rt.Time.tz option
(** {!local_zone_opt} with the environment lookup and the [localtime] file (relative to [fs]) as parameters. *)

val local_zone_opt : Eio_unix.Stdenv.base -> Nl_rt.Time.tz option
(** The host zone: [TZ] (empty or UTC, [:Area/City], [Area/City], an absolute TZif path with or without the [:],
    named by the text after ["zoneinfo/"] or else the path, or a POSIX rule string), else [/etc/localtime]. *)

val deploy_select : Eio_unix.Stdenv.base -> Nl_rt.Deploy.table -> (Nl_rt.Deploy.selected, Nl_rt.Deploy.error) result
(** [Deploy.select]: {!Nl_rt.Deploy.select_with} over [Sys.getenv_opt] and the test mark
    {!Nl_rt.under_test}. The env token is the capability; Eio's Stdenv has no environment accessor. *)

val getenv_opt_with : getenv:(string -> string option) -> string -> string option
(** [getenv name], with an empty value read as [None]. *)

val getenv_opt : Eio_unix.Stdenv.base -> string -> string option
(** [Eio.Stdenv.getenv?]: {!getenv_opt_with} over [Sys.getenv_opt]; the env token is the capability. A non-secret
    setting only (secrets keep [Secret.of-env?]); the name is a literal at the call ([lint/env-name-literal]). *)

val exit : Eio_unix.Stdenv.base -> int -> unit
(** [Eio.Stdenv.exit]: [Stdlib.exit code] (at_exit handlers run, the process ends); the env token is the capability, so
    a program ends itself from [main]'s env without an ambient [Stdlib.exit]. *)

type 'a stream = { s : 'a Eio.Stream.t; cap : int } [@@warning "-69"]
(** A bounded stream: [Eio.Stream.t] and its capacity. *)

val stream_make : int -> 'a stream
val stream_add : 'a stream -> 'a -> unit
val stream_take : 'a stream -> 'a
val stream_try_add : 'a stream -> 'a -> bool
(** Adds when the stream is below its capacity. Two producers racing for the last slot: the loser suspends until a take. *)

val stream_try_take : 'a stream -> 'a option
val stream_length : 'a stream -> int

type ('k, 'v, 'e) flight_state = { cache : ('k, 'v) Nl_rt.Bounded.Cache.t; inflight : ('k, ('v, 'e) result option Eio.Promise.t) Hashtbl.t } [@@warning "-69"]
(** A single-flight cache's state: the bounded cache and, per key being computed, the promise its waiters await
    ([None]: the leader did not finish; the waiters retry). *)

type ('k, 'v, 'e) flight = ('k, 'v, 'e) flight_state Nl_rt.Guard.t
(** The state behind one unlevelled guard, whose sections never suspend and run no user code but the weight function. *)

val flight_make : cap:int -> ?policy:Nl_rt.Bounded.policy -> ?weight:('v -> int) -> ?max_weight:int -> ?ttl_ms:int -> unit -> ('k, 'v, 'e) flight
(** As {!Nl_rt.Bounded.Cache.make}. *)

val flight_get : ('k, 'v, 'e) flight -> now:Nl_rt.Bounded.stamp -> 'k -> (unit -> ('v, 'e) result) -> ('v, 'e) result
(** The cached value, else the result of the one computation in flight for the key, else computes it (no guard held):
    [Ok v] is cached (a too-heavy value is only returned) and the in-flight entry removed in one section before the
    waiters are woken; [Error e] reaches every waiter and is not cached. A leader that raises or is cancelled leaves
    nothing in flight; its waiters retry and one computes. *)

val flight_find : ('k, 'v, 'e) flight -> now:Nl_rt.Bounded.stamp -> 'k -> 'v option
val flight_remove : ('k, 'v, 'e) flight -> 'k -> unit
(** Removes the cached value; a computation in flight for the key is unaffected (its result still lands). *)

val flight_length : ('k, 'v, 'e) flight -> int
val flight_in_flight : ('k, 'v, 'e) flight -> int
val flight_sweep : ('k, 'v, 'e) flight -> now:Nl_rt.Bounded.stamp -> unit

type disk_entry = { size : int; mutable seq : int } [@@warning "-69"]
(** One indexed file of a {!disk}: its size in bytes and its eviction order (smallest first). *)

type disk_state = { dir : path; max_bytes : int; max_files : int option; lru : bool; index : (string, disk_entry) Hashtbl.t; writing : (string, unit) Hashtbl.t; mutable bytes : int; mutable next : int } [@@warning "-69"]
(** A directory cache's state: the index by key, the keys a [put] is writing or a [remove]
    is unlinking ([writing]), the sum of the indexed sizes and the next sequence number. *)

type disk = disk_state Nl_rt.Guard.t
(** A directory cache bounded in bytes (and optionally in files), its state behind one unlevelled guard whose
    sections never suspend: file writes, reads and deletions all happen outside it. Precondition: one live
    [disk] per directory per process ({!disk_make} deletes every temp file it finds; two instances each bound
    their own index). The index is normative: it counts every file this [disk] renamed in and has not
    unlinked, so an unlink that fails (other than not-found) puts the entry back, over-counting rather than
    under. Races (all self-healing): a key has one writer at a time ([put] and [remove] mark it in flight; a
    second is [Error "disk: key in flight"]; an evicted key stays marked until its file is unlinked) and
    eviction skips in-flight keys, so the index records the size of the file it renamed in; the unlinks of
    evictees and removes run cancel-protected, so a cancelled caller leaves no uncounted file. A foreign
    writer or deletion is outside the contract: {!disk_get_opt} drops an entry only when its file is gone.
    While a replacing [put] is in flight its old entry cannot be evicted, so the bounds may be exceeded until
    that put lands. *)

val disk_key_ok : string -> bool
(** A key is a relative path of at most 1024 bytes: non-empty segments of [[A-Za-z0-9._-]], each at most 200
    bytes (room for the temp suffix within NAME_MAX), none ["."] or [".."], none containing [".nltmp-"], joined
    by ["/"]. *)

val disk_read : path -> max:int -> string option
(** The file's contents when it is readable and at most [max] bytes; [None] otherwise (never aborts, unlike {!load_max}). *)

val disk_make : dir:path -> max_bytes:int -> ?max_files:int -> ?policy:Nl_rt.Bounded.policy -> unit -> (disk, string) result
(** Creates [dir] if missing and walks it (symlinks and other kinds are not followed and left alone): a regular
    file whose name contains [".nltmp-"] is deleted, any other regular file whose relative path is a key is
    indexed (sizes from stat, oldest mtime first, then key; other names are left alone), then the oldest are
    deleted until the bounds hold, so a restart converges. Order afterwards is insertion order ([Fifo], the
    default) or last get/put ([Lru]); no clock. Any I/O failure is [Error]. *)

val disk_get_opt : disk -> string -> string option
(** [None] for a bad key, an unindexed key, or a file that cannot be read within [max_bytes]; an entry is
    dropped only when its file is gone (a [kind ~follow:false] probe says not found), otherwise (EACCES, EIO,
    EMFILE, now a directory, ...) it is kept, so the index never under-counts. Under [Lru] a hit becomes the
    most recent. *)

val disk_put : disk -> string -> string -> (Nl_rt.Bounded.added, string) result
(** [Error "disk: bad key"]; [Ok Too_heavy] when the body alone exceeds [max_bytes] (nothing written);
    [Error "disk: key in flight"] while another put or remove of the key runs, or its eviction is unlinking it; [Error "disk: symlink in key
    path"] when an existing intermediate component is a symlink; the I/O [Error] (a key under another key's file,
    a key naming a directory; the index unchanged). Otherwise the body is written to
    [<key>.nltmp-<pid>-<n>] beside the key and renamed into place (a partial file is never visible; a failed or
    cancelled write or rename unlinks its temp file, cancel-protected, unless the temp name collided), the entry
    replaced (Fifo: it keeps its place; Lru: it becomes the most recent) or added, and the oldest entries other
    than this key are deleted until [bytes <= max_bytes] and [length <= max_files]: [Ok Stored]. Eviction is a
    linear scan of the index per evictee, run only when over budget. Crash durability is not covered (no
    fsync before the rename): after a power loss a renamed file may be truncated; {!disk_make} indexes
    whatever is on disk. *)

val disk_remove : disk -> string -> (unit, string) result
(** Removes the entry and its file; an absent key is [Ok ()]; a bad key, an in-flight key or a failed unlink
    (the entry is kept) is [Error]. *)

val disk_length : disk -> int
val disk_bytes : disk -> int
(** The sum of the indexed files' sizes. *)
