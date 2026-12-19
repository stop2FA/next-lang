(* Path.open-in, Flow.read-some and Flow.read-exact. The prelude items type and emit; the shims
   read a regular file in chunks to end of input, wait for a fifo's late writer, are cancelled by
   with_timeout_opt with the fd closed (/proc/self/fd counted), and classify a missing path and a directory.
   Every case runs under both Eio backends, eio_posix and eio_linux: a fifo or a character
   device must behave the same on both. The nl-level behaviour is the e2e case tests/e2e/stream-read. *)

let emit s =
  match Nl.Emit_file.file ~runtime_checks:false (Testlib.tast_file ~name:"t" s) with
  | Ok o -> o.ml
  | Error ds -> failwith (Nl.Diag.code (List.hd ds) ^ ": " ^ (List.hd ds).message)

let contains hay needle =
  if not (try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false)
  then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)

let prog =
  "(fn f ((env : Eio.env)) : string\n\
  \  (Eio.Switch.run (lambda ((sw : Eio.sw))\n\
  \    (match (Eio.Path.open-in sw (Eio.Path.join (Eio.Stdenv.fs env) \"/etc/hostname\"))\n\
  \      ((Ok src) (match (Eio.Flow.read-some src ~max:16)\n\
  \                  ((Ok (Some s)) (match (Eio.Flow.read-exact src ~len:2) ((Ok (Some t)) (^ s t)) ((Ok None) s) ((Error _) \"short\")))\n\
  \                  ((Ok None) \"\")\n\
  \                  ((Error _) \"error\")))\n\
  \      ((Error Eio.Path.No-entry) \"missing\")\n\
  \      ((Error _) \"other\")))))\n"

(* [body backend env] under eio_posix, then under eio_linux (Testlib.on_both) *)
let on_both body = Testlib.on_both ~label:"stream" body

let fs env : Nl_rt_eio.path = (Eio.Stdenv.fs env :> Nl_rt_eio.path)
let at env p = Nl_rt_eio.join (fs env) p
let fds () = Array.length (Sys.readdir "/proc/self/fd")
(* the open fds that name a file, a FIFO or a device by its path, with the path, so a difference says which fd it
   was; the schedulers' own pipes, io_uring and eventfd (anonymous, and on eio_linux one from an earlier Eio run can
   still be closing when a case starts) are left out, since open-in never opens one *)
let fd_names () =
  List.sort compare
    (List.filter_map
       (fun n ->
         match Unix.readlink ("/proc/self/fd/" ^ n) with
         | t when String.starts_with ~prefix:"/" t -> Some (n ^ ":" ^ t)
         | _ -> None
         | exception Unix.Unix_error _ -> None)
       (Array.to_list (Sys.readdir "/proc/self/fd")))
let ms n = Nl_rt.Wide.of_int (n * 1000)

let show_err = function
  | Nl_rt_eio.No_entry -> "No_entry"
  | Not_dir -> "Not_dir"
  | Denied s -> "Denied " ^ s
  | Outside s -> "Outside " ^ s
  | Errno s -> "Errno " ^ s
  | Unexpected s -> "Unexpected " ^ s

let show_read = function
  | Ok (Some s) -> Printf.sprintf "Some %S" s
  | Ok None -> "None"
  | Error e -> "Error " ^ show_err e

(* a value shown with the backend it came from, so a failure names the backend *)
let eq_on backend ~show a b = Run.eq ~show:(fun x -> backend ^ ": " ^ show x) a b

let temp_dir () =
  let d = Testlib.temp_file "nlstream" "" in
  Sys.remove d;
  Sys.mkdir d 0o755;
  d

let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s)

(* [k d] with a fresh temp directory [d], removed when [k] returns or raises *)
let with_dir k =
  let d = temp_dir () in
  Fun.protect ~finally:(fun () -> Testlib.rm_rf d) (fun () -> k d)

let with_fifo name k =
  with_dir (fun d ->
      let p = Filename.concat d name in
      Unix.mkfifo p 0o600;
      k p)

(* a domain that keeps replacing [dir]/x, by rename, with [first ()] then [second ()]
   (each makes the new entry at the given temporary name) until [stop]; the number of rounds *)
let swapper ~dir ~first ~second stop =
  Domain.spawn (fun () ->
      let x = Filename.concat dir "x" and t1 = Filename.concat dir "x.1" and t2 = Filename.concat dir "x.2" in
      let n = ref 0 in
      while not (Atomic.get stop) do
        (try first t1; Unix.rename t1 x with Unix.Unix_error _ -> ());
        (try second t2; Unix.rename t2 x with Unix.Unix_error _ -> ());
        incr n
      done;
      !n)

(* a writer of the FIFO [p], blocked in open(2) until some reader opens [p]: its flag is set once released *)
let blocked_writer p =
  let released = Atomic.make false in
  let d =
    Domain.spawn (fun () ->
        let fd = Unix.openfile p [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0 in
        Atomic.set released true;
        Unix.close fd)
  in
  (released, d)

(* whether the writer was released, then the writer released (this test opens [p] itself) and joined *)
let settle_writer p (released, d) =
  Unix.sleepf 0.05;
  let was = Atomic.get released in
  let r = Unix.openfile p [ Unix.O_RDONLY; Unix.O_NONBLOCK; Unix.O_CLOEXEC ] 0 in
  Domain.join d;
  Unix.close r;
  was

let word s = match String.index_opt s ' ' with Some i -> String.sub s 0 i | None -> s
let open_word sw p = match Nl_rt_eio.open_in_res sw p with Ok _ -> "Ok" | Error e -> word (show_err e)

(* a root opened with Eio.Path.open_dir on [d] under [sw] *)
let root_of env sw d = (Eio.Path.open_dir ~sw (Eio.Path.( / ) (Eio.Stdenv.fs env) d) :> Nl_rt_eio.path)

(* [k ()] with the process's working directory at [d] (Stdenv.cwd resolves against it), restored after *)
let in_dir d k =
  let here = Sys.getcwd () in
  Sys.chdir d;
  Fun.protect ~finally:(fun () -> Sys.chdir here) k

(* opens [p] under a fresh switch and runs [k] on the source *)
let with_source env p k =
  Eio.Switch.run (fun sw ->
      match Nl_rt_eio.open_in_res sw (at env p) with Ok src -> k src | Error e -> failwith ("open: " ^ show_err e))

(* open [p] and read once under a 200 ms timeout: None when the timeout fired *)
let timed_read env p =
  let clock = (Eio.Stdenv.clock env :> Nl_rt_eio.clock) in
  Nl_rt_eio.with_timeout_opt clock (ms 200) (fun () ->
      Eio.Switch.run (fun sw ->
          match Nl_rt_eio.open_in_res sw (at env p) with
          | Ok src -> Nl_rt_eio.read_some src ~max:16
          | Error e -> failwith ("open: " ^ show_err e)))

let show_timed = function None -> "timeout" | Some r -> show_read r

let init () =
  Run.register "stream: items type and emit" (fun () ->
    Run.eq ~show:(String.concat ",") (Testlib.codes prog) [];
    let o = emit prog in
    List.iter (contains o) [ "Nl_rt_eio.open_in_res"; "Nl_rt_eio.read_some"; "Nl_rt_eio.read_exact" ]);
  Run.register "stream: a regular file read in chunks to end of input" (fun () ->
    with_dir @@ fun d ->
    let p = Filename.concat d "data" in
    write p "abcdefghij";
    on_both (fun b env ->
      let chunks =
        with_source env p (fun src ->
            let rec go acc = match Nl_rt_eio.read_some src ~max:4 with Ok (Some s) -> go (s :: acc) | r -> List.rev (show_read r :: acc) in
            go [])
      in
      eq_on b ~show:(String.concat "|") chunks [ "abcd"; "efgh"; "ij"; "None" ]));
  Run.register "stream: read-exact gives whole records, None at a clean end, an error inside one" (fun () ->
    with_dir @@ fun d ->
    let p = Filename.concat d "data" in
    on_both (fun b env ->
      write p "abcdefghij";
      let rs = with_source env p (fun src -> List.init 4 (fun _ -> show_read (Nl_rt_eio.read_exact src ~len:4))) in
      eq_on b ~show:(String.concat "|") rs
        [ {|Some "abcd"|}; {|Some "efgh"|}; "Error Unexpected short read: 2 of 4 bytes before end of input"; "None" ];
      write p "abcdefgh";
      let rs = with_source env p (fun src -> List.init 3 (fun _ -> show_read (Nl_rt_eio.read_exact src ~len:4))) in
      eq_on b ~show:(String.concat "|") rs [ {|Some "abcd"|}; {|Some "efgh"|}; "None" ]));
  Run.register "stream: a fifo whose writer writes after a delay" (fun () ->
    on_both (fun b env ->
      with_fifo "late" @@ fun p ->
      let clock = Eio.Stdenv.clock env in
      let got =
        with_source env p (fun src ->
            Eio.Fiber.pair
              (fun () ->
                Eio.Time.sleep clock 0.2;
                let w = Unix.openfile p [ Unix.O_WRONLY; Unix.O_NONBLOCK; Unix.O_CLOEXEC ] 0 in
                ignore (Unix.write_substring w "late" 0 4);
                Unix.close w)
              (fun () ->
                let first = show_read (Nl_rt_eio.read_some src ~max:16) in
                let rest = show_read (Nl_rt_eio.read_some src ~max:16) in
                [ first; rest ])
            |> snd)
      in
      eq_on b ~show:(String.concat "|") got [ {|Some "late"|}; "None" ]));
  Run.register "stream: a fifo whose writer never writes times out and leaks no fd" (fun () ->
    on_both (fun b env ->
      with_fifo "silent" @@ fun p ->
      (* the silent writer: held open by this process, never written *)
      let w = Unix.openfile p [ Unix.O_RDWR; Unix.O_CLOEXEC ] 0 in
      Fun.protect ~finally:(fun () -> Unix.close w) (fun () ->
        let before = fd_names () in
        eq_on b ~show:show_timed (timed_read env p) None;
        eq_on b ~show:(String.concat " ") (fd_names ()) before)));
  (* with no writer at all the open does not wait and the read waits for a writer, so the timeout fires on
     both backends, through Stdenv.fs as here (a confined root is the next case) *)
  Run.register "stream: a fifo with no writer at all times out on both backends and leaks no fd" (fun () ->
    on_both (fun b env ->
      with_fifo "none" @@ fun p ->
      let before = fd_names () in
      eq_on b ~show:show_timed (timed_read env p) None;
      eq_on b ~show:(String.concat " ") (fd_names ()) before));
  (* through a confined root (Stdenv.cwd, a root from open-dir?) a fifo open must not block in a
     systhread when there is no writer, and a silent writer must not block the domain in readv: both time out *)
  Run.register "stream: a fifo under a confined root times out with no writer and with a silent writer" (fun () ->
    on_both (fun b env ->
      with_fifo "confined" @@ fun p ->
      let read_confined () =
        let clock = (Eio.Stdenv.clock env :> Nl_rt_eio.clock) in
        Nl_rt_eio.with_timeout_opt clock (ms 200) (fun () ->
            Eio.Switch.run (fun sw ->
                let dir = (Eio.Path.open_dir ~sw (Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.dirname p)) :> Nl_rt_eio.path) in
                match Nl_rt_eio.open_in_res sw (Nl_rt_eio.join dir (Filename.basename p)) with
                | Ok src -> Nl_rt_eio.read_some src ~max:16
                | Error e -> failwith ("open: " ^ show_err e)))
      in
      let before = fd_names () in
      eq_on b ~show:show_timed (read_confined ()) None;
      eq_on b ~show:(String.concat " ") (fd_names ()) before;
      let w = Unix.openfile p [ Unix.O_RDWR; Unix.O_CLOEXEC ] 0 in
      Fun.protect ~finally:(fun () -> Unix.close w) (fun () ->
        eq_on b ~show:show_timed (read_confined ()) None;
        eq_on b ~show:string_of_int (List.length (fd_names ())) (List.length before + 1))));
  Run.register "stream: a fifo writer that connects and leaves without writing is end of input" (fun () ->
    on_both (fun b env ->
      with_fifo "leaves" @@ fun p ->
      let clock = Eio.Stdenv.clock env in
      let got =
        with_source env p (fun src ->
            Eio.Fiber.pair
              (fun () ->
                Eio.Time.sleep clock 0.1;
                Unix.close (Unix.openfile p [ Unix.O_WRONLY; Unix.O_NONBLOCK; Unix.O_CLOEXEC ] 0))
              (fun () -> show_read (Nl_rt_eio.read_some src ~max:16))
            |> snd)
      in
      eq_on b ~show:Fun.id got "None"));
  Run.register "stream: a character device with data is read like a file" (fun () ->
    on_both (fun b env ->
      let before = fd_names () in
      let r = with_source env "/dev/zero" (fun src -> show_read (Nl_rt_eio.read_exact src ~len:24)) in
      eq_on b ~show:Fun.id r (show_read (Ok (Some (String.make 24 '\000'))));
      eq_on b ~show:(String.concat " ") (fd_names ()) before;
      let src = with_source env "/dev/zero" Fun.id in
      let msg = Testlib.abort_of (fun () -> Nl_rt_eio.read_some src ~max:4) in
      if not (String.starts_with ~prefix:"nl: read (use of a closed flow" msg) then failwith (b ^ ": " ^ msg)));
  Run.register "stream: a missing path and a directory are refused at open" (fun () ->
    with_dir @@ fun d ->
    on_both (fun b env ->
      let before = fd_names () in
      Eio.Switch.run (fun sw ->
          let r p = match Nl_rt_eio.open_in_res sw (at env p) with Ok _ -> "Ok" | Error e -> show_err e in
          eq_on b ~show:Fun.id (r (Filename.concat d "absent")) "No_entry";
          eq_on b ~show:Fun.id (r d) "Errno Is a directory";
          eq_on b ~show:Fun.id (r (Filename.concat d "absent/x")) "No_entry");
      eq_on b ~show:(String.concat " ") (fd_names ()) before));
  (* a NUL byte in the path is refused up front, the same on both backends, before io_uring's C-safety check
     can abort the whole program on eio_linux *)
  Run.register "stream: a NUL byte in a path is Errno Invalid argument for open-in and load" (fun () ->
    with_dir @@ fun d ->
    on_both (fun b env ->
      let p = Filename.concat d "a\000b" in
      let o = Eio.Switch.run (fun sw -> match Nl_rt_eio.open_in_res sw (at env p) with Ok _ -> "Ok" | Error e -> show_err e) in
      eq_on b ~show:Fun.id o "Errno Invalid argument";
      let l = match Nl_rt_eio.load_res (at env p) with Ok _ -> "Ok" | Error e -> show_err e in
      eq_on b ~show:Fun.id l "Errno Invalid argument"));
  Run.register "stream: the fd is closed when the switch finishes, and a read after it aborts" (fun () ->
    with_dir @@ fun d ->
    let p = Filename.concat d "data" in
    write p "abc";
    on_both (fun b env ->
      let before = fd_names () in
      let src = with_source env p (fun src -> eq_on b ~show:string_of_int (List.length (fd_names ())) (List.length before + 1); src) in
      eq_on b ~show:(String.concat " ") (fd_names ()) before;
      let msg = Testlib.abort_of (fun () -> Nl_rt_eio.read_some src ~max:4) in
      if not (String.starts_with ~prefix:"nl: read (use of a closed flow" msg) then failwith (b ^ ": " ^ msg)));
  Run.register "stream: open-in under a finished switch aborts" (fun () ->
    with_dir @@ fun d ->
    let p = Filename.concat d "data" in
    write p "abc";
    on_both (fun b env ->
      let sw = Eio.Switch.run Fun.id in
      let msg = Testlib.abort_of (fun () -> Nl_rt_eio.open_in_res sw (at env p)) in
      if not (String.starts_with ~prefix:"nl: open-in (use of a closed flow" msg) then failwith (b ^ ": " ^ msg)))
  ;
  (* x in the root is swapped between a hard link to an inside FIFO and a symlink to a FIFO
     outside the root while it is opened through the root 3000 times; a writer of the outside FIFO blocked in open(2)
     is released by any reader's open, so it must still be blocked at the end (a check-then-open on the
     native path would open outside the root) *)
  Run.register "stream: a confined root never opens an object outside it while x is swapped to an escaping symlink" (fun () ->
    Testlib.within ~secs:300. "stream: the swap race" (fun () ->
    on_both (fun b env ->
      with_dir (fun d ->
        let outf = Filename.concat d "outf" and sb = Filename.concat d "sb" in
        Unix.mkfifo outf 0o600;
        Unix.mkdir sb 0o755;
        Unix.mkfifo (Filename.concat sb "a") 0o600;
        let writer = blocked_writer outf in
        Unix.sleepf 0.1;
        let stop = Atomic.make false in
        let sw_dom =
          swapper ~dir:sb ~first:(fun t -> Unix.link (Filename.concat sb "a") t) ~second:(fun t -> Unix.symlink "../outf" t) stop
        in
        let counts = Hashtbl.create 4 in
        Fun.protect ~finally:(fun () -> Atomic.set stop true) (fun () ->
          Eio.Switch.run (fun sw ->
            let root = root_of env sw sb in
            for _ = 1 to 3000 do
              let k = Eio.Switch.run (fun s -> open_word s (Nl_rt_eio.join root "x")) in
              Hashtbl.replace counts k (1 + Option.value (Hashtbl.find_opt counts k) ~default:0)
            done));
        let rounds = Domain.join sw_dom in
        let outside = settle_writer outf writer in
        Printf.printf "  %s: 3000 opens, %d swap rounds, %s\n" b rounds
          (String.concat ", " (List.sort compare (Hashtbl.fold (fun k n acc -> Printf.sprintf "%s %d" k n :: acc) counts [])));
        eq_on b ~show:(fun x -> if x then "the outside FIFO was opened" else "never opened") outside false;
        (* an inside-only swap, x replaced by rename with a regular file and with a symlink
           to an inside regular file of the same content; every state of x is a valid object inside the root, so no
           open may fail and every read is that content (a link that has just become a regular file is not re-read by
           its path, which would return Errno Invalid argument) *)
        let ins = Filename.concat d "ins" in
        Unix.mkdir ins 0o755;
        write (Filename.concat ins "reg") "IN";
        (* x exists before the swapper starts, so no open can come before its first rename *)
        write (Filename.concat ins "x") "IN";
        let stop = Atomic.make false in
        let sw_dom = swapper ~dir:ins ~first:(fun t -> write t "IN") ~second:(fun t -> Unix.symlink "reg" t) stop in
        let counts = Hashtbl.create 4 in
        Fun.protect ~finally:(fun () -> Atomic.set stop true) (fun () ->
          Eio.Switch.run (fun sw ->
            let root = root_of env sw ins in
            for _ = 1 to 3000 do
              let k =
                Eio.Switch.run (fun s ->
                    match Nl_rt_eio.open_in_res s (Nl_rt_eio.join root "x") with
                    | Ok src -> show_read (Nl_rt_eio.read_some src ~max:8)
                    | Error e -> word (show_err e))
              in
              Hashtbl.replace counts k (1 + Option.value (Hashtbl.find_opt counts k) ~default:0)
            done));
        let rounds = Domain.join sw_dom in
        let shown = String.concat ", " (List.sort compare (Hashtbl.fold (fun k n acc -> Printf.sprintf "%s %d" k n :: acc) counts [])) in
        Printf.printf "  %s: inside-only swap, 3000 opens, %d swap rounds, %s\n" b rounds shown;
        eq_on b ~show:string_of_int (Option.value (Hashtbl.find_opt counts "Errno") ~default:0) 0;
        eq_on b ~show:Fun.id shown {|Some "IN" 3000|}))));
  (* x swapped between a regular file and a FIFO; every open-and-read under a
     1 ms timeout must return, so a path stat-checked as regular is not opened with a blocking open (a FIFO
     can take its place in between) *)
  Run.register "stream: a regular file swapped with a FIFO never hangs open-in under 1 ms timeouts" (fun () ->
    Testlib.within ~secs:120. "stream: the regular/FIFO swap" (fun () ->
    on_both (fun b env ->
      with_dir (fun d ->
        Unix.mkfifo (Filename.concat d "a") 0o600;
        write (Filename.concat d "r") "data";
        let stop = Atomic.make false in
        let sw_dom =
          swapper ~dir:d ~first:(fun t -> Unix.link (Filename.concat d "a") t) ~second:(fun t -> Unix.link (Filename.concat d "r") t) stop
        in
        let clock = (Eio.Stdenv.clock env :> Nl_rt_eio.clock) in
        let fired = ref 0 and done_ = ref 0 in
        let before = fd_names () in
        Fun.protect ~finally:(fun () -> Atomic.set stop true) (fun () ->
          Eio.Switch.run (fun sw ->
            let root = root_of env sw d in
            List.iter
              (fun (p : Nl_rt_eio.path) ->
                for _ = 1 to 1000 do
                  match
                    Nl_rt_eio.with_timeout_opt clock (ms 1) (fun () ->
                        Eio.Switch.run (fun s ->
                            match Nl_rt_eio.open_in_res s p with Ok src -> ignore (Nl_rt_eio.read_some src ~max:8) | Error _ -> ()))
                  with
                  | None -> incr fired
                  | Some () -> incr done_
                done)
              [ Nl_rt_eio.join root "x"; at env (Filename.concat d "x") ]));
        ignore (Domain.join sw_dom);
        Printf.printf "  %s: 2000 opens, %d finished, %d timed out\n" b !done_ !fired;
        eq_on b ~show:(String.concat " ") (fd_names ()) before))));
  (* static escapes stay refused under Stdenv.cwd and under a root from open-dir; a symlink that stays inside is
     followed, at the last component and in the middle of the path *)
  Run.register "stream: a confined root refuses every escape and follows a symlink that stays inside" (fun () ->
    with_dir @@ fun d ->
    let sb = Filename.concat d "sb" in
    Unix.mkfifo (Filename.concat d "outf") 0o600;
    Unix.mkdir sb 0o755;
    Unix.mkdir (Filename.concat sb "sub") 0o755;
    write (Filename.concat sb "data") "abc";
    Unix.symlink "/dev/zero" (Filename.concat sb "lz");
    Unix.symlink ".." (Filename.concat sb "lsub");
    Unix.symlink "data" (Filename.concat sb "l2");
    Unix.symlink "../data" (Filename.concat sb "sub/y");
    Unix.symlink "sub" (Filename.concat sb "lin");
    Unix.symlink "loop" (Filename.concat sb "loop");
    let writer = blocked_writer (Filename.concat d "outf") in
    on_both (fun b env ->
      let check (root : Nl_rt_eio.path) =
        Eio.Switch.run (fun sw ->
          let o p = open_word sw (Eio.Path.( / ) root p) in
          eq_on b ~show:(String.concat ",")
            (List.map o [ "lz"; "../outf"; "lsub/outf"; Filename.concat d "outf"; "sub/../../outf"; "loop" ])
            [ "Outside"; "Outside"; "Outside"; "Outside"; "Outside"; "Errno" ];
          let r p = match Nl_rt_eio.open_in_res sw (Eio.Path.( / ) root p) with Ok s -> show_read (Nl_rt_eio.read_some s ~max:8) | Error e -> show_err e in
          eq_on b ~show:(String.concat ",") (List.map r [ "l2"; "sub/y"; "lin/y"; "sub/../data" ]) [ {|Some "abc"|}; {|Some "abc"|}; {|Some "abc"|}; {|Some "abc"|} ])
      in
      let before = fd_names () in
      in_dir sb (fun () -> check (Eio.Stdenv.cwd env :> Nl_rt_eio.path));
      Eio.Switch.run (fun sw -> check (root_of env sw sb));
      eq_on b ~show:(String.concat " ") (fd_names ()) before);
    Run.eq ~show:(fun x -> if x then "the outside FIFO was opened" else "never opened") (settle_writer (Filename.concat d "outf") writer) false);
  (* unconfined Stdenv.fs keeps following symlinks, to a FIFO and to a device *)
  Run.register "stream: through Stdenv.fs a symlink to a FIFO and to /dev/zero opens" (fun () ->
    with_dir @@ fun d ->
    Unix.mkfifo (Filename.concat d "f") 0o600;
    Unix.symlink (Filename.concat d "f") (Filename.concat d "lf");
    Unix.symlink "/dev/zero" (Filename.concat d "lz");
    on_both (fun b env ->
      Eio.Switch.run (fun sw ->
        eq_on b ~show:Fun.id (open_word sw (at env (Filename.concat d "lf"))) "Ok";
        match Nl_rt_eio.open_in_res sw (at env (Filename.concat d "lz")) with
        | Ok s -> eq_on b ~show:Fun.id (show_read (Nl_rt_eio.read_exact s ~len:3)) (show_read (Ok (Some "\000\000\000")))
        | Error e -> failwith (show_err e))));
  (* the switch open-in was given finishes while the open is in progress (a fiber of an
     outer switch opens under an inner one whose body returns at once); the result is the designed stale abort, with no fd left open,
     both for a FIFO (no Invalid_argument escapes) and for a regular file (no Error Unexpected) *)
  Run.register "stream: a switch that finishes during open-in is the stale abort with no fd left" (fun () ->
    with_dir @@ fun d ->
    Unix.mkfifo (Filename.concat d "f") 0o600;
    write (Filename.concat d "g") "abc";
    on_both (fun b env ->
      List.iter
        (fun name ->
          let before = fd_names () in
          let r = ref "not run" in
          let msg =
            Testlib.abort_of (fun () ->
                Eio.Switch.run (fun sw1 ->
                    Eio.Switch.run (fun sw2 ->
                        Eio.Fiber.fork ~sw:sw1 (fun () ->
                            r := match Nl_rt_eio.open_in_res sw2 (at env (Filename.concat d name)) with Ok _ -> "opened" | Error e -> show_err e))))
          in
          if not (String.starts_with ~prefix:"nl: open-in (use of a closed flow" msg) then failwith (Printf.sprintf "%s %s: %s / %s" b name msg !r);
          eq_on b ~show:(String.concat " ") (fd_names ()) before)
        [ "f"; "g" ]))
