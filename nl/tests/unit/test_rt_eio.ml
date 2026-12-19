(* Nl_rt_eio never raises (11 §3): Eio's Invalid_argument for a resource used after its switch
   finished, or a switch used after Switch.run returned, becomes an abort. Each case runs in process
   under Eio_main.run with the serving hook set, so the abort raises; the cram abort.t pins exit 2. *)

let unix_listener ~sw dir =
  let path = Filename.concat dir "s" in
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX path);
  Unix.listen fd 1;
  (Eio_unix.Net.import_socket_listening ~sw ~close_unix:true fd :> Nl_rt_eio.socket)

(* the clock capabilities and the zone loaders, run in-process under Eio_main.run *)
let under f = Eio_main.run (fun env -> f (env :> Eio_unix.Stdenv.base))

(* TZ is process-wide, as is the umask the save and mkdirs tests set for a moment to read it: both rely on the
   suite running its tests one at a time *)
let with_tz v f =
  let old = Sys.getenv_opt "TZ" in
  let restore () = match old with Some o -> Unix.putenv "TZ" o | None -> Unix.putenv "TZ" "" in
  (match v with Some x -> Unix.putenv "TZ" x | None -> ());
  Fun.protect ~finally:restore f

let zdir env = Eio.Path.( / ) (Eio.Stdenv.fs env) "/usr/share/zoneinfo"
let zname = function Some z -> Nl_rt.Time.tz_name z | None -> "<none>"

let init_time () =
  Run.register "rt.eio: clock_now_agrees" (fun () ->
    under (fun env ->
      let c = Eio.Stdenv.clock env in
      let a = Nl_rt_eio.clock_now c and b = Eio.Time.now c *. 1e6 in
      Run.eq true (Float.abs (float_of_int a -. b) < 1_000_000.)));
  Run.register "rt.eio: clock_sleep_nonpositive" (fun () ->
    under (fun env ->
      let c = Eio.Stdenv.clock env in
      let t0 = Unix.gettimeofday () in
      Nl_rt_eio.clock_sleep c (-5);
      Nl_rt_eio.clock_sleep c 0;
      Nl_rt_eio.clock_sleep_until c 0;
      Run.eq true (Unix.gettimeofday () -. t0 < 0.5)));
  Run.register "rt.eio: mono_elapsed" (fun () ->
    under (fun env ->
      let m = Nl_rt_eio.mono_clock env in
      let a = Nl_rt_eio.mono_now m in
      Nl_rt_eio.mono_sleep m 2000;
      let b = Nl_rt_eio.mono_now m in
      Run.eq true (Nl_rt_eio.mono_since b a >= 2000);
      Run.eq true (Nl_rt_eio.mono_before a (Nl_rt_eio.mono_add a 1));
      Run.eq false (Nl_rt_eio.mono_before a a);
      Nl_rt_eio.mono_sleep m (-1)));
  (* a Mono.stamp (µs) as a Bounded.stamp (ms) *)
  Run.register "rt.eio: mono_to_stamp" (fun () ->
      Run.eq (Nl_rt_eio.mono_to_stamp 1_500_000) 1500.;
      Run.eq (Nl_rt_eio.mono_to_stamp 1) 0.001);
  Run.register "rt.eio: modified_close" (fun () ->
    under (fun env ->
      let f = Testlib.temp_file "nl_mod" ".txt" in
      let p = Eio.Path.( / ) (Eio.Stdenv.fs env) f in
      (match Nl_rt_eio.modified_opt p, Nl_rt_eio.mtime_opt p with
       | Some us, Some s -> Run.eq true (Float.abs (float_of_int us -. s *. 1e6) < 1e6)
       | _ -> failwith "modified_opt");
      Sys.remove f;
      Run.eq true (Nl_rt_eio.modified_opt p = None)));
  Run.register "rt.eio: load_zone_names" (fun () ->
    under (fun env ->
      let d = zdir env in
      Run.eq ~show:Fun.id (zname (Nl_rt_eio.load_zone_opt d "America/New_York")) "America/New_York";
      List.iter
        (fun n -> Run.eq ~show:Fun.id (zname (Nl_rt_eio.load_zone_opt d n)) "<none>")
        [ "../etc/passwd"; "America/./X"; ""; String.make 65 'a'; "a b"; "Nope/Zone"; "/etc/passwd"; "America//New_York" ];
      ()));
  Run.register "rt.eio: local_zone_localtime" (fun () ->
    under (fun env ->
      let fs = Eio.Stdenv.fs env in
      let none _ = None in
      let expect =
        match Unix.readlink "/etc/localtime" with
        | t -> (
            let key = "zoneinfo/" in
            match Str.search_forward (Str.regexp_string key) t 0 with
            | i -> String.sub t (i + String.length key) (String.length t - i - String.length key)
            | exception Not_found -> "localtime")
        | exception _ -> "localtime"
      in
      Run.eq ~show:Fun.id (zname (Nl_rt_eio.local_zone_with ~getenv:none ~fs ~localtime:"/etc/localtime")) expect;
      let tmp = Testlib.temp_file "nl_lt" "" in
      Out_channel.with_open_bin tmp (fun oc ->
        output_string oc (In_channel.with_open_bin "/usr/share/zoneinfo/America/Chicago" In_channel.input_all));
      Run.eq ~show:Fun.id (zname (Nl_rt_eio.local_zone_with ~getenv:none ~fs ~localtime:tmp)) "localtime";
      Sys.remove tmp;
      Run.eq ~show:Fun.id (zname (Nl_rt_eio.local_zone_with ~getenv:none ~fs ~localtime:tmp)) "<none>"));
  Run.register "rt.eio: us_of_seconds floors" (fun () ->
    Run.eq (Nl_rt_eio.us_of_seconds (-0.0000015)) (-2);
    Run.eq (Nl_rt_eio.us_of_seconds 1.5) 1_500_000);
  (* the TZ-setting test below leaves TZ="" (OCaml cannot unsetenv): keep it after every test that needs TZ unset *)
  Run.register "rt.eio: local_zone_env" (fun () ->
    under (fun env ->
      let name v = with_tz v (fun () -> zname (Nl_rt_eio.local_zone_opt env)) in
      Run.eq ~show:Fun.id (name (Some "")) "UTC";
      Run.eq ~show:Fun.id (name (Some "UTC")) "UTC";
      Run.eq ~show:Fun.id (name (Some ":America/Chicago")) "America/Chicago";
      Run.eq ~show:Fun.id (name (Some "America/Chicago")) "America/Chicago";
      (* an absolute TZ path, with or without the ':', is read through fs and named by the text
         after "zoneinfo/", else by the path itself *)
      if Sys.file_exists "/usr/share/zoneinfo/Asia/Tokyo" then (
        Run.eq ~show:Fun.id (name (Some "/usr/share/zoneinfo/Asia/Tokyo")) "Asia/Tokyo";
        Run.eq ~show:Fun.id (name (Some ":/usr/share/zoneinfo/Asia/Tokyo")) "Asia/Tokyo";
        with_tz (Some "/usr/share/zoneinfo/Asia/Tokyo") (fun () ->
          match Nl_rt_eio.local_zone_opt env with
          | Some z -> Run.eq (Nl_rt.Time.tz_offset_at z (1768435200 * 1_000_000)) 32400
          | None -> failwith "absolute TZ path"));
      if Sys.file_exists "/etc/localtime" then Run.eq ~show:Fun.id (name (Some ":/etc/localtime")) "/etc/localtime";
      Run.eq ~show:Fun.id (name (Some "/nonexistent/zone")) "<none>";
      Run.eq ~show:Fun.id (name (Some ":/usr/share/zoneinfo")) "<none>";
      Run.eq ~show:Fun.id (name (Some "/dev/null")) "<none>";
      with_tz (Some "EST5EDT,M3.2.0,M11.1.0") (fun () ->
        match Nl_rt_eio.local_zone_opt env with
        | Some z -> Run.eq (Nl_rt.Time.tz_offset_at z (1768435200 * 1_000_000)) (-18000)
        | None -> failwith "posix TZ")))

let init_state () =
  Run.register "rt.eio: load_max" (fun () ->
    under (fun env ->
      let dir = Testlib.temp_dir "nl_load_max" "" in
      let write n = Out_channel.with_open_bin (Filename.concat dir n) (fun oc -> output_string oc (String.make (int_of_string n) 'x')) in
      List.iter write [ "0"; "5"; "8"; "9" ];
      let at n = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat dir n) in
      let show = function Ok s -> "Ok " ^ string_of_int (String.length s) | Error Nl_rt_eio.Too_large -> "Too_large" | Error Nl_rt_eio.Absent -> "Absent" | Error (Nl_rt_eio.Unreadable m) -> "Unreadable " ^ m in
      Run.eq ~show (Nl_rt_eio.load_max (at "0") ~max:8) (Ok "");
      Run.eq ~show (Nl_rt_eio.load_max (at "5") ~max:8) (Ok "xxxxx");
      Run.eq ~show (Nl_rt_eio.load_max (at "8") ~max:8) (Ok "xxxxxxxx");
      Run.eq ~show (Nl_rt_eio.load_max (at "9") ~max:8) (Error Nl_rt_eio.Too_large);
      Run.eq ~show (Nl_rt_eio.load_max (at "nope") ~max:8) (Error Nl_rt_eio.Absent);
      (* a big file: only max+1 bytes are wanted, and the answer is Too_large *)
      Out_channel.with_open_bin (Filename.concat dir "big") (fun oc -> output_string oc (String.make 200_000 'y'));
      Run.eq ~show (Nl_rt_eio.load_max (at "big") ~max:100) (Error Nl_rt_eio.Too_large);
      Run.eq true (match Nl_rt_eio.load_max (at "big") ~max:200_000 with Ok s -> String.length s = 200_000 | Error _ -> false);
      let msg = Testlib.abort_of (fun () -> Nl_rt_eio.load_max (Eio.Path.( / ) (Eio.Stdenv.fs env) dir) ~max:8) in
      Run.eq ~show:Fun.id (String.sub msg 0 (min 14 (String.length msg))) "nl: load-max: "));
  Run.register "rt.eio: load_max at max_int" (fun () ->
    (* max + 1 would overflow; the bound is clamped *)
    under (fun env ->
      let f = Testlib.temp_file "nl_load_max" ".txt" in
      Out_channel.with_open_bin f (fun oc -> output_string oc "hello");
      let r = Nl_rt_eio.load_max (Eio.Path.( / ) (Eio.Stdenv.fs env) f) ~max:Int.max_int in
      Sys.remove f;
      Run.eq true (r = Ok "hello")));
  Run.register "rt.eio: load_max cancelled is re-raised" (fun () ->
    let dir = Testlib.temp_dir "nl_load_max_cancel" "" in
    let fifo = Filename.concat dir "f" in
    Unix.mkfifo fifo 0o600;
    let keep = Unix.openfile fifo [ O_RDWR ] 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close keep; Sys.remove fifo; Sys.rmdir dir)
      (fun () ->
        under (fun env ->
            let outcome = ref "none" in
            Eio.Fiber.first
              (fun () ->
                try
                  ignore (Nl_rt_eio.load_max (Eio.Path.( / ) (Eio.Stdenv.fs env) fifo) ~max:8);
                  outcome := "returned"
                with Eio.Cancel.Cancelled _ as e ->
                  outcome := "cancelled";
                  raise e)
              (fun () -> Eio.Fiber.yield ());
            Run.eq ~show:Fun.id !outcome "cancelled")));
  Run.register "rt.eio: stream" (fun () ->
    under (fun _ ->
      let s = Nl_rt_eio.stream_make 2 in
      let a = Nl_rt_eio.stream_try_add s 1 in
      let b = Nl_rt_eio.stream_try_add s 2 in
      let c = Nl_rt_eio.stream_try_add s 3 in
      Run.eq (a, b, c) (true, true, false);
      Run.eq (Nl_rt_eio.stream_length s) 2;
      let x = Nl_rt_eio.stream_try_take s in
      let y = Nl_rt_eio.stream_try_take s in
      let z = Nl_rt_eio.stream_try_take s in
      Run.eq (x, y, z) (Some 1, Some 2, None);
      Run.eq (Nl_rt_eio.stream_length s) 0;
      (* a fiber blocked on take is woken by add *)
      let got = ref 0 in
      Eio.Fiber.both (fun () -> got := Nl_rt_eio.stream_take s) (fun () -> Nl_rt_eio.stream_add s 7);
      Run.eq !got 7;
      (* add suspends on a full stream until a take makes room *)
      ignore (Nl_rt_eio.stream_try_add s 1);
      ignore (Nl_rt_eio.stream_try_add s 2);
      let order = ref [] in
      Eio.Fiber.both
        (fun () -> Nl_rt_eio.stream_add s 3; order := "added" :: !order)
        (fun () -> order := "take" :: !order; ignore (Nl_rt_eio.stream_take s); Eio.Fiber.yield ());
      Run.eq ~show:(String.concat ",") (List.rev !order) [ "take"; "added" ];
      Run.eq (Nl_rt_eio.stream_length s) 2));
  (* Nl_rt_eio.flight_*, fiber-level *)
  Run.register "rt.eio: flight computes once for N concurrent callers" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 () in
      let computes = ref 0 in
      let compute () = incr computes; Eio.Fiber.yield (); Eio.Fiber.yield (); Ok 42 in
      let results = ref [] in
      Eio.Fiber.all (List.init 5 (fun _ () -> let r = Nl_rt_eio.flight_get fl ~now:0. "k" compute in results := r :: !results));
      Run.eq ~show:string_of_int !computes 1;
      Run.eq !results [ Ok 42; Ok 42; Ok 42; Ok 42; Ok 42 ];
      Run.eq (Nl_rt_eio.flight_in_flight fl) 0;
      Run.eq (Nl_rt_eio.flight_length fl) 1;
      (* a hit does not compute *)
      Run.eq (Nl_rt_eio.flight_get fl ~now:1. "k" (fun () -> incr computes; Ok 0)) (Ok 42);
      Run.eq !computes 1;
      (* callers arriving during the compute: on the leader's yields (two of them, as the run queue is FIFO) and after it compute nothing *)
      let fl = Nl_rt_eio.flight_make ~cap:4 () in
      let computes = ref 0 and waited = ref 0 in
      let compute () = incr computes; Eio.Fiber.yield (); Eio.Fiber.yield (); Eio.Fiber.yield (); Ok 7 in
      let results = ref [] in
      Eio.Fiber.all
        (List.init 6 (fun i () ->
             for _ = 1 to i do Eio.Fiber.yield () done;
             if i > 0 && Nl_rt_eio.flight_in_flight fl = 1 then incr waited;
             let r = Nl_rt_eio.flight_get fl ~now:0. "k" compute in results := r :: !results));
      Run.eq !computes 1;
      Run.eq !results (List.init 6 (fun _ -> Ok 7));
      if !waited < 2 then failwith (Printf.sprintf "only %d callers arrived during the flight" !waited);
      Run.eq (Nl_rt_eio.flight_in_flight fl) 0));
  Run.register "rt.eio: flight error reaches every waiter and is not cached" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 () in
      let n = ref 0 in
      let results = ref [] in
      Eio.Fiber.all
        (List.init 5 (fun _ () ->
             let r = Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Eio.Fiber.yield (); Error "boom") in results := r :: !results));
      Run.eq ~show:string_of_int !n 1;
      Run.eq !results (List.init 5 (fun _ -> Error "boom"));
      Run.eq (Nl_rt_eio.flight_length fl) 0;
      Run.eq (Nl_rt_eio.flight_in_flight fl) 0;
      Run.eq (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Ok 1)) (Ok 1);
      Run.eq !n 2));
  Run.register "rt.eio: flight raising leader: the exception propagates, a waiter retries and computes" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 () in
      let n = ref 0 and raised = ref false and waited = ref false and got = ref None in
      (* the failure is caught inside the leader's fiber, so Fiber.both does not cancel the waiter;
         the leader yields twice in its compute so the waiter arrives while it is in flight *)
      Eio.Fiber.both
        (fun () ->
          raised :=
            (try ignore (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Eio.Fiber.yield (); Eio.Fiber.yield (); failwith "boom")); false
             with Failure _ -> true))
        (fun () ->
          Eio.Fiber.yield ();
          waited := Nl_rt_eio.flight_in_flight fl = 1;
          (* a watchdog: a waiter left suspended (no None from the leader's raise) fails instead of hanging *)
          got :=
            Some
              (Eio.Fiber.first
                 (fun () -> Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Ok 9))
                 (fun () -> for _ = 1 to 10_000 do Eio.Fiber.yield () done; failwith "the waiter was never woken")));
      Run.eq !raised true;
      Run.eq !waited true;
      Run.eq !got (Some (Ok 9));
      Run.eq ~show:string_of_int !n 2;
      Run.eq (Nl_rt_eio.flight_in_flight fl) 0;
      Run.eq (Nl_rt_eio.flight_find fl ~now:0. "k") (Some 9)));
  Run.register "rt.eio: flight cancelled leader lets a waiter compute" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 () in
      let n = ref 0 and got = ref None and waited = ref false in
      (* the leader is cancelled while suspended; the waiter retries and becomes the leader *)
      Eio.Fiber.both
        (fun () ->
          Eio.Fiber.first
            (fun () -> ignore (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Eio.Fiber.yield (); Eio.Fiber.yield (); Ok 1)))
            (fun () -> Eio.Fiber.yield ()))
        (fun () ->
          Eio.Fiber.yield ();
          waited := Nl_rt_eio.flight_in_flight fl = 1;
          (* a watchdog: a waiter left suspended (no None from the leader's finally) fails instead of hanging *)
          got :=
            Some
              (Eio.Fiber.first
                 (fun () -> Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Ok 2))
                 (fun () -> for _ = 1 to 10_000 do Eio.Fiber.yield () done; failwith "the waiter was never woken")));
      Run.eq !waited true;
      Run.eq !got (Some (Ok 2));
      Run.eq !n 2;
      Run.eq (Nl_rt_eio.flight_in_flight fl) 0;
      Run.eq (Nl_rt_eio.flight_length fl) 1;
      Run.eq (Nl_rt_eio.flight_find fl ~now:0. "k") (Some 2)));
  Run.register "rt.eio: flight too-heavy value is returned, not cached" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 ~weight:(fun _ -> 10) ~max_weight:5 () in
      let n = ref 0 in
      let results = ref [] in
      Eio.Fiber.all
        (List.init 3 (fun _ () -> let r = Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Eio.Fiber.yield (); Ok "big") in results := r :: !results));
      Run.eq !results [ Ok "big"; Ok "big"; Ok "big" ];
      Run.eq !n 1;
      Run.eq (Nl_rt_eio.flight_length fl) 0;
      Run.eq (Nl_rt_eio.flight_in_flight fl) 0;
      Run.eq (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Ok "big")) (Ok "big");
      Run.eq !n 2));
  Run.register "rt.eio: flight expiry, find and sweep" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 ~ttl_ms:100 () in
      let n = ref 0 in
      Run.eq (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Ok 1)) (Ok 1);
      Run.eq (Nl_rt_eio.flight_find fl ~now:50. "k") (Some 1);
      Run.eq (Nl_rt_eio.flight_find fl ~now:50. "other") None;
      Run.eq (Nl_rt_eio.flight_get fl ~now:150. "k" (fun () -> incr n; Ok 2)) (Ok 2);
      Run.eq !n 2;
      Run.eq (Nl_rt_eio.flight_length fl) 1;
      Nl_rt_eio.flight_sweep fl ~now:300.;
      Run.eq (Nl_rt_eio.flight_length fl) 0));
  Run.register "rt.eio: flight remove during a flight does not stop its result landing" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 () in
      let n = ref 0 and a = ref None and b = ref None in
      Eio.Fiber.all
        [ (fun () -> a := Some (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Eio.Fiber.yield (); Eio.Fiber.yield (); Ok 5)));
          (fun () -> Eio.Fiber.yield (); b := Some (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr n; Ok 6)));
          (fun () -> Eio.Fiber.yield (); Nl_rt_eio.flight_remove fl "k"; Run.eq (Nl_rt_eio.flight_in_flight fl) 1) ];
      Run.eq (!a, !b, !n) (Some (Ok 5), Some (Ok 5), 1);
      Run.eq (Nl_rt_eio.flight_length fl) 1;
      Nl_rt_eio.flight_remove fl "k";
      Run.eq (Nl_rt_eio.flight_length fl) 0));
  Run.register "rt.eio: lazy cell" (fun () ->
    under (fun _ ->
      let n = ref 0 in
      let c = Nl_rt.Lazy_cell.cell (fun () -> incr n; 41 + !n) in
      let a = ref 0 and b = ref 0 in
      Eio.Fiber.both (fun () -> a := Nl_rt.Lazy_cell.force c) (fun () -> b := Nl_rt.Lazy_cell.force c);
      Run.eq (!n, !a, !b) (1, 42, 42);
      Run.eq (Nl_rt.Lazy_cell.force c) 42;
      Run.eq !n 1;
      (* a raising thunk leaves the cell unforced: the next force runs it again *)
      let tries = ref 0 in
      let r = Nl_rt.Lazy_cell.cell (fun () -> incr tries; if !tries = 1 then failwith "boom" else !tries) in
      Run.eq true (match Nl_rt.Lazy_cell.force r with exception Failure _ -> true | _ -> false);
      Run.eq (Nl_rt.Lazy_cell.force r) 2;
      Run.eq (Nl_rt.Lazy_cell.force r) 2;
      Run.eq !tries 2));
  Run.register "rt.eio: lazy cell across domains" (fun () ->
    let last_fork = "rt: Quota spend is atomic across domains" in
    let rt_selected = match Sys.getenv_opt "NL_TEST_ONLY" with Some p when p <> "" -> String.starts_with ~prefix:p last_fork | _ -> true in
    if rt_selected && not !Testlib.forks_done then failwith "test_rt fork tests must run before any Domain.spawn";
    let n = Atomic.make 0 in
    let c = Nl_rt.Lazy_cell.cell (fun () -> Atomic.incr n; 5) in
    let ds = List.init 4 (fun _ -> Domain.spawn (fun () -> Nl_rt.Lazy_cell.force c)) in
    Run.eq (List.map Domain.join ds) [ 5; 5; 5; 5 ];
    Run.eq (Atomic.get n) 1)

(* Nl_rt_eio.disk_*, in-process under Eio_main.run *)
let disk_dir env d : Nl_rt_eio.path = Eio.Path.( / ) (Eio.Stdenv.fs env) d

(* the regular files under [d] (symlinks and directories not followed), as sorted (relative key, size) *)
let disk_files d =
  let rec walk rel acc =
    let here = if rel = "" then d else Filename.concat d rel in
    Array.fold_left
      (fun acc name ->
        let r = if rel = "" then name else rel ^ "/" ^ name in
        match (Unix.lstat (Filename.concat here name)).st_kind with
        | Unix.S_REG -> (r, (Unix.lstat (Filename.concat here name)).st_size) :: acc
        | Unix.S_DIR -> walk r acc
        | _ -> acc)
      acc (Sys.readdir here)
  in
  List.sort compare (walk "" [])

let disk_write d rel s =
  let p = Filename.concat d rel in
  Out_channel.with_open_bin p (fun oc -> output_string oc s)

let disk_exists d rel = match Unix.lstat (Filename.concat d rel) with _ -> true | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false

let disk_ok = function Ok x -> x | Error m -> failwith ("disk_make: " ^ m)

let show_added = function Ok Nl_rt.Bounded.Stored -> "Ok Stored" | Ok Nl_rt.Bounded.Too_heavy -> "Ok Too_heavy" | Error m -> "Error " ^ m

let init_disk () =
  Run.register "rt.eio: disk key table" (fun () ->
    List.iter (fun k -> if not (Nl_rt_eio.disk_key_ok k) then failwith ("refused: " ^ k)) [ "a"; "1/2/3.png"; "a-b_c.D"; String.make 200 'a'; "x/.hidden"; String.concat "/" (List.init 5 (fun _ -> String.make 200 'a')) ^ "/" ^ String.make 19 'b' ];
    List.iter
      (fun k -> if Nl_rt_eio.disk_key_ok k then failwith ("accepted: " ^ String.escaped k))
      [ ""; "/a"; "a/"; "a//b"; "."; ".."; "a/../b"; "a/./b"; "a b"; "a.nltmp-1-0"; "d/x.nltmp-"; "é"; String.make 201 'a'; String.make 255 'a'; String.make 256 'a'; "a/" ^ String.make 201 'b'; "a\nb"; "a\\b";
        String.concat "/" (List.init 5 (fun _ -> String.make 200 'a')) ^ "/" ^ String.make 20 'b' ]);
  Run.register "rt.eio: disk 200-byte key segment stores" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      let k = String.make 200 'k' in
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk k "v") (Ok Nl_rt.Bounded.Stored);
      Run.eq (disk_files d) [ (k, 1) ];
      Run.eq (Nl_rt_eio.disk_get_opt dk k) (Some "v")));
  Run.register "rt.eio: disk put/get/evict Fifo" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      let put k n = Nl_rt_eio.disk_put dk k (String.make n k.[1]) in
      let stored r = Run.eq ~show:show_added r (Ok Nl_rt.Bounded.Stored) in
      stored (put "k1" 40);
      stored (put "k2" 40);
      Run.eq (Nl_rt_eio.disk_get_opt dk "k1") (Some (String.make 40 '1'));
      stored (put "k3" 40);
      Run.eq (Nl_rt_eio.disk_get_opt dk "k1") None;
      Run.eq (disk_exists d "k1") false;
      Run.eq ~show:string_of_int (Nl_rt_eio.disk_bytes dk) 80;
      Run.eq (Nl_rt_eio.disk_length dk) 2;
      Run.eq (disk_files d) [ ("k2", 40); ("k3", 40) ];
      (* a replace adjusts the bytes; under Fifo the entry keeps its place (Bounded.Cache.add) *)
      stored (put "k2" 10);
      Run.eq ~show:string_of_int (Nl_rt_eio.disk_bytes dk) 50;
      Run.eq (Nl_rt_eio.disk_get_opt dk "k2") (Some (String.make 10 '2'));
      stored (put "k4" 60);
      Run.eq (Nl_rt_eio.disk_get_opt dk "k2") None;
      Run.eq (Nl_rt_eio.disk_get_opt dk "k3") (Some (String.make 40 '3'));
      Run.eq (disk_files d) [ ("k3", 40); ("k4", 60) ];
      Run.eq ~show:string_of_int (Nl_rt_eio.disk_bytes dk) 100;
      (* too heavy: nothing written, nothing evicted *)
      Run.eq ~show:show_added (put "k5" 150) (Ok Nl_rt.Bounded.Too_heavy);
      Run.eq (disk_exists d "k5") false;
      Run.eq (disk_files d) [ ("k3", 40); ("k4", 60) ];
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "a b" "x") (Error "disk: bad key");
      (* a body of exactly max_bytes is stored, evicting everything else *)
      stored (put "k6" 100);
      Run.eq (disk_files d) [ ("k6", 100) ];
      (* max_files *)
      let d2 = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d2) ~max_bytes:1000 ~max_files:2 ()) in
      List.iter (fun k -> stored (Nl_rt_eio.disk_put dk k "xy")) [ "a"; "b"; "c" ];
      Run.eq (Nl_rt_eio.disk_length dk) 2;
      Run.eq (Nl_rt_eio.disk_get_opt dk "a") None;
      Run.eq (disk_files d2) [ ("b", 2); ("c", 2) ];
      Run.eq (Nl_rt_eio.disk_bytes dk) 4));
  Run.register "rt.eio: disk Lru bumps on get" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ~policy:Nl_rt.Bounded.Lru ()) in
      ignore (Nl_rt_eio.disk_put dk "k1" (String.make 40 'a'));
      ignore (Nl_rt_eio.disk_put dk "k2" (String.make 40 'b'));
      Run.eq (Nl_rt_eio.disk_get_opt dk "k1") (Some (String.make 40 'a'));
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "k3" (String.make 40 'c')) (Ok Nl_rt.Bounded.Stored);
      Run.eq (Nl_rt_eio.disk_get_opt dk "k2") None;
      Run.eq (disk_files d) [ ("k1", 40); ("k3", 40) ];
      (* a replace under Lru moves the entry to the back *)
      ignore (Nl_rt_eio.disk_put dk "k1" (String.make 40 'A'));
      ignore (Nl_rt_eio.disk_put dk "k4" (String.make 40 'd'));
      Run.eq (disk_files d) [ ("k1", 40); ("k4", 40) ]));
  Run.register "rt.eio: disk make converges" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      Unix.mkdir (Filename.concat d "s") 0o755;
      List.iteri
        (fun i rel ->
          disk_write d rel (String.make 30 'x');
          let t = float_of_int (1_000_000 + (i * 1000)) in
          Unix.utimes (Filename.concat d rel) t t)
        [ "a"; "b"; "c"; "s/d" ];
      disk_write d "x.nltmp-9-9" "partial";
      disk_write d "s/y.nltmp-1-2" "partial";
      disk_write d "bad name" "skipped";
      Unix.symlink "a" (Filename.concat d "l");
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:70 ()) in
      Run.eq (disk_exists d "x.nltmp-9-9") false;
      Run.eq (disk_exists d "s/y.nltmp-1-2") false;
      Run.eq (disk_exists d "l") true;
      Run.eq (disk_exists d "a") false;
      Run.eq (disk_exists d "b") false;
      Run.eq ~show:string_of_int (Nl_rt_eio.disk_length dk) 2;
      Run.eq ~show:string_of_int (Nl_rt_eio.disk_bytes dk) 60;
      Run.eq (disk_files d) [ ("bad name", 7); ("c", 30); ("s/d", 30) ];
      Run.eq (Nl_rt_eio.disk_get_opt dk "s/d") (Some (String.make 30 'x'));
      Run.eq (Nl_rt_eio.disk_get_opt dk "l") None;
      (* new entries order after the indexed ones *)
      ignore (Nl_rt_eio.disk_put dk "n" (String.make 30 'n'));
      Run.eq (disk_files d) [ ("bad name", 7); ("n", 30); ("s/d", 30) ];
      (* a second make (the first Disk no longer used) converges to the new bound *)
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:30 ()) in
      Run.eq (Nl_rt_eio.disk_length dk) 1;
      Run.eq (Nl_rt_eio.disk_bytes dk) 30;
      Run.eq (disk_files d) [ ("bad name", 7); ("n", 30) ];
      (* make creates a missing directory; a file as ~dir is an Error *)
      let fresh = Filename.concat d "new/deeper" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env fresh) ~max_bytes:10 ()) in
      Run.eq (Nl_rt_eio.disk_length dk) 0;
      Run.eq (Sys.is_directory fresh) true;
      (match Nl_rt_eio.disk_make ~dir:(disk_dir env (Filename.concat d "n")) ~max_bytes:10 () with
       | Ok _ -> failwith "make over a file"
       | Error _ -> ())));
  Run.register "rt.eio: disk get? keeps an unreadable file's entry" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      ignore (Nl_rt_eio.disk_put dk "k" "hello");
      ignore (Nl_rt_eio.disk_put dk "j" "abc");
      let f = Filename.concat d "k" in
      Unix.chmod f 0o000;
      let got = Nl_rt_eio.disk_get_opt dk "k" in
      let counts = (Nl_rt_eio.disk_length dk, Nl_rt_eio.disk_bytes dk) in
      Unix.chmod f 0o644;
      if Unix.geteuid () <> 0 then (
        Run.eq got None;
        Run.eq counts (2, 8));
      Run.eq (Nl_rt_eio.disk_remove dk "k") (Ok ());
      Run.eq (disk_exists d "k") false;
      Run.eq (Nl_rt_eio.disk_length dk, Nl_rt_eio.disk_bytes dk) (1, 3)));
  Run.register "rt.eio: disk remove and self-heal" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      ignore (Nl_rt_eio.disk_put dk "sub/k" "hello");
      Run.eq (disk_files d) [ ("sub/k", 5) ];
      Run.eq (Nl_rt_eio.disk_remove dk "sub/k") (Ok ());
      Run.eq (disk_exists d "sub/k") false;
      Run.eq (Nl_rt_eio.disk_length dk, Nl_rt_eio.disk_bytes dk) (0, 0);
      Run.eq (Nl_rt_eio.disk_remove dk "sub/k") (Ok ());
      Run.eq (Nl_rt_eio.disk_remove dk "never") (Ok ());
      ignore (Nl_rt_eio.disk_put dk "k" "hello");
      ignore (Nl_rt_eio.disk_put dk "j" "abc");
      Unix.unlink (Filename.concat d "k");
      Run.eq (Nl_rt_eio.disk_length dk) 2;
      Run.eq (Nl_rt_eio.disk_get_opt dk "k") None;
      Run.eq (Nl_rt_eio.disk_length dk, Nl_rt_eio.disk_bytes dk) (1, 3);
      Run.eq (Nl_rt_eio.disk_get_opt dk "j") (Some "abc");
      Run.eq (Nl_rt_eio.disk_remove dk "../x") (Error "disk: bad key");
      Run.eq (Nl_rt_eio.disk_get_opt dk "../x") None;
      (* a key under another key's file is the I/O Error, the index unchanged *)
      (match Nl_rt_eio.disk_put dk "j/x" "1" with
       | Error m when m <> "disk: bad key" -> ()
       | r -> failwith (show_added r));
      Run.eq (Nl_rt_eio.disk_length dk, Nl_rt_eio.disk_bytes dk) (1, 3);
      Run.eq (disk_files d) [ ("j", 3) ];
      (* and the key is not left in flight *)
      (match Nl_rt_eio.disk_put dk "j/x" "1" with Error "disk: key in flight" -> failwith "left in flight" | _ -> ())));
  Run.register "rt.eio: disk symlinked parent refused" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      Unix.mkdir (Filename.concat d "real") 0o755;
      Unix.symlink "real" (Filename.concat d "lnk");
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "lnk/f" "x") (Error "disk: symlink in key path");
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "lnk/f" "x") (Error "disk: symlink in key path");
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "lnk/g/h" "x") (Error "disk: symlink in key path");
      Run.eq (Sys.readdir (Filename.concat d "real")) [||];
      Run.eq (Nl_rt_eio.disk_length dk) 0;
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "real/f" "x") (Ok Nl_rt.Bounded.Stored);
      Run.eq (disk_files d) [ ("real/f", 1) ]));
  Run.register "rt.eio: disk in-flight put refused" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "k" "old") (Ok Nl_rt.Bounded.Stored);
      (* the key marked busy as a put or remove in flight marks it *)
      Nl_rt.Guard.with_lock dk (fun st -> Hashtbl.replace st.writing "k" ());
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "k" "new") (Error "disk: key in flight");
      Run.eq (Nl_rt_eio.disk_remove dk "k") (Error "disk: key in flight");
      (* an in-flight key is never evicted: an overflowing put of another key leaves it and its file *)
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "big" (String.make 99 'b')) (Ok Nl_rt.Bounded.Stored);
      Run.eq (disk_files d) [ ("big", 99); ("k", 3) ];
      Run.eq (Nl_rt_eio.disk_bytes dk) 102;
      Nl_rt.Guard.with_lock dk (fun st -> Hashtbl.remove st.writing "k");
      Run.eq (Nl_rt_eio.disk_get_opt dk "k") (Some "old");
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "k" "new") (Ok Nl_rt.Bounded.Stored);
      Run.eq (Nl_rt_eio.disk_get_opt dk "k") (Some "new");
      Run.eq (disk_files d) [ ("k", 3) ];
      Run.eq (Nl_rt_eio.disk_bytes dk, Nl_rt_eio.disk_length dk) (3, 1);
      (* a concurrent same-key put and remove (interleaving free): the index matches the files, no temp is left *)
      let big = String.make 90 'x' in
      let rs = ref [] in
      Eio.Fiber.all
        [ (fun () -> rs := show_added (Nl_rt_eio.disk_put dk "c" big) :: !rs);
          (fun () -> Eio.Fiber.yield (); rs := show_added (Nl_rt_eio.disk_put dk "c" "small") :: !rs);
          (fun () -> Eio.Fiber.yield (); rs := (match Nl_rt_eio.disk_remove dk "c" with Ok () -> "Ok Stored" | Error m -> "Error " ^ m) :: !rs) ];
      List.iter (fun r -> if r <> "Ok Stored" && r <> "Error disk: key in flight" then failwith r) !rs;
      let files = disk_files d in
      Run.eq ~show:string_of_int (Nl_rt_eio.disk_bytes dk) (List.fold_left (fun a (_, n) -> a + n) 0 files);
      Run.eq (Nl_rt_eio.disk_length dk) (List.length files);
      List.iter (fun (k, _) -> if k <> "c" && k <> "k" then failwith ("stray file " ^ k)) files));
  Run.register "rt.eio: disk cancelled put leaves no temp file" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100_000_000 ()) in
      let big = String.make 4_000_000 'b' in
      (* cancelled after n yields: before, during or after the save and rename *)
      for n = 0 to 30 do
        let k = Printf.sprintf "p/k%02d" n in
        Eio.Fiber.first (fun () -> ignore (Nl_rt_eio.disk_put dk k big)) (fun () -> for _ = 1 to n do Eio.Fiber.yield () done)
      done;
      let files = disk_files d in
      List.iter (fun (k, _) -> if (match Run.contains k ".nltmp-" with () -> true | exception Failure _ -> false) then failwith ("temp left: " ^ k)) files;
      Run.eq ~show:string_of_int (Nl_rt_eio.disk_bytes dk) (List.fold_left (fun a (_, n) -> a + n) 0 files);
      Run.eq (Nl_rt_eio.disk_length dk) (List.length files);
      (* none is left in flight *)
      for n = 0 to 30 do
        Run.eq ~show:show_added (Nl_rt_eio.disk_put dk (Printf.sprintf "p/k%02d" n) "x") (Ok Nl_rt.Bounded.Stored)
      done;
      Run.eq (List.length (disk_files d)) 31));
  Run.register "rt.eio: disk 4 fibers end under budget" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      let key f j = Printf.sprintf "f%d/k%02d" f j in
      Eio.Fiber.all
        (List.init 4 (fun f () ->
             for j = 0 to 24 do
               Run.eq ~show:show_added (Nl_rt_eio.disk_put dk (key f j) (String.make 10 'x')) (Ok Nl_rt.Bounded.Stored)
             done));
      let bytes = Nl_rt_eio.disk_bytes dk and length = Nl_rt_eio.disk_length dk in
      if bytes > 100 then failwith (Printf.sprintf "bytes %d > 100" bytes);
      if length > 10 then failwith (Printf.sprintf "length %d > 10" length);
      (* the index's keys (probed with get?, which Fifo leaves in place) and sizes are the files on disk *)
      let indexed =
        List.concat_map
          (fun f -> List.filter_map (fun j -> Option.map (fun s -> (key f j, String.length s)) (Nl_rt_eio.disk_get_opt dk (key f j))) (List.init 25 Fun.id))
          (List.init 4 Fun.id)
      in
      Run.eq (List.sort compare indexed) (disk_files d);
      Run.eq (List.length indexed) length;
      Run.eq (List.fold_left (fun a (_, n) -> a + n) 0 indexed) bytes));
  Run.register "rt.eio: disk_read is total" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      disk_write d "f" "12345";
      Unix.mkdir (Filename.concat d "sub") 0o755;
      Run.eq (Nl_rt_eio.disk_read (disk_dir env (Filename.concat d "sub")) ~max:100) None;
      Run.eq (Nl_rt_eio.disk_read (disk_dir env (Filename.concat d "missing")) ~max:100) None;
      Run.eq (Nl_rt_eio.disk_read (disk_dir env (Filename.concat d "f")) ~max:4) None;
      Run.eq (Nl_rt_eio.disk_read (disk_dir env (Filename.concat d "f")) ~max:5) (Some "12345");
      Run.eq (Nl_rt_eio.disk_read (disk_dir env (Filename.concat d "f/x")) ~max:5) None))

let init () =
  init_time ();
  init_state ();
  init_disk ();
  Run.register "rt.eio: a switch escaping Switch.run aborts on use" (fun () ->
    (* a short fixed parent: sun_path holds 108 bytes, and TMPDIR may be long *)
    let dir = Filename.temp_dir ~temp_dir:"/tmp" "nlsk" "" in
    Fun.protect ~finally:(fun () -> Testlib.rm_rf dir) (fun () ->
    under (fun _ ->
        let dead = Nl_rt_eio.switch_run (fun sw -> sw) in
        Nl_rt_eio.switch_run (fun sw ->
            let s = unix_listener ~sw dir in
            Run.contains (Testlib.abort_of (fun () -> Nl_rt_eio.accept dead s)) "after Switch.run returned"))));
  Run.register "rt.eio: a socket used after its switch closed it aborts" (fun () ->
    let dir = Filename.temp_dir ~temp_dir:"/tmp" "nlsk" "" in
    Fun.protect ~finally:(fun () -> Testlib.rm_rf dir) (fun () ->
    under (fun _ ->
        let s = Nl_rt_eio.switch_run (fun sw -> unix_listener ~sw dir) in
        Run.contains (Testlib.abort_of (fun () -> Nl_rt_eio.switch_run (fun sw -> Nl_rt_eio.accept sw s))) "use of a closed flow or socket")));
  Run.register "rt.eio: Fiber.fork on a finished switch raises Invalid_argument, it does not abort" (fun () ->
    under (fun _ ->
        let dead = Nl_rt_eio.switch_run (fun sw -> sw) in
        Run.eq ~show:Fun.id
          (Testlib.abort_of (fun () -> match Nl_rt_eio.fork dead (fun () -> ()) with () -> "returned" | exception Invalid_argument _ -> "raised"))
          "no abort";
        Run.eq ~show:Fun.id (match Nl_rt_eio.fork dead (fun () -> ()) with () -> "returned" | exception Invalid_argument _ -> "raised") "raised"))

(* the behaviour of the Eio items that need a capability, each test named by the sentence it checks. In
   process only: no fork, no socket; an abort raises through the serving hook instead of exiting the runner *)
let abort_of = Testlib.abort_of

let fresh_dir () =
  let d = Testlib.temp_file "nl_doc" "" in
  Sys.remove d;
  Unix.mkdir d 0o700;
  d

let rec rm_rf p =
  match Unix.lstat p with
  | { Unix.st_kind = Unix.S_DIR; _ } ->
      Unix.chmod p 0o700;
      Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
      Unix.rmdir p
  | _ -> Sys.remove p
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let init_group () =
  Run.register "rt.eio: read-all and read-source read a whole input of at most 1_000_000 bytes; more aborts" (fun () ->
    under (fun _ ->
      let src s = (Eio.Flow.string_source s :> Nl_rt_eio.source) in
      Run.eq ~show:string_of_int (String.length (Nl_rt_eio.read_source (src (String.make 1_000_000 'a')))) 1_000_000;
      Run.eq ~show:Fun.id (Nl_rt_eio.read_source (src "")) "";
      let m = abort_of (fun () -> Nl_rt_eio.read_source (src (String.make 1_000_001 'a'))) in
      Run.eq (String.starts_with ~prefix:"nl: read: " m) true;
      Run.contains m "Buffer size limit exceeded"));
  Run.register "rt.eio: line? over a flow reads a line of at most 999_999 bytes before its LF; 1_000_000 aborts" (fun () ->
    let probe len =
      let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      Eio_main.run @@ fun _ ->
      Eio.Switch.run @@ fun sw ->
      let srv = (Eio_unix.Net.import_socket_stream ~sw ~close_unix:true a :> Nl_rt_eio.flow) in
      let cli = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true b in
      let got = ref "" in
      Eio.Fiber.both
        (fun () -> (try Eio.Flow.copy_string (String.make len 'l' ^ "\n") cli with Eio.Io _ -> ()); (try Eio.Flow.shutdown cli `Send with Eio.Io _ -> ()))
        (fun () ->
          let r = ref "" in
          let m = abort_of (fun () -> r := (match Nl_rt_eio.line_opt (Nl_rt_eio.buf_read srv) with Some l -> string_of_int (String.length l) | None -> "None")) in
          got := (if m = "no abort" then !r else "abort");
          try Eio.Flow.shutdown srv `All with Eio.Io _ -> ());
      !got
    in
    Run.eq ~show:(String.concat ",") (List.map probe [ 999_998; 999_999; 1_000_000 ]) [ "999998"; "999999"; "abort" ]);
  Run.register "rt.eio: line? is the next line without its LF or CRLF, None at end of input" (fun () ->
    let r = Eio.Buf_read.of_string "a\r\nb\n\nlast" in
    let lines = List.init 5 (fun _ -> Nl_rt_eio.line_opt r) in
    Run.eq lines [ Some "a"; Some "b"; Some ""; Some "last"; None ]);
  Run.register "rt.eio: listen and connect abort on a host that is not an IP literal, before any socket" (fun () ->
    under (fun env ->
      let net = (Eio.Stdenv.net env :> Nl_rt_eio.net) in
      Eio.Switch.run (fun sw ->
          Run.eq ~show:Fun.id (abort_of (fun () -> Nl_rt_eio.listen sw net "localhost" 0))
            "nl: listen on localhost:0: Failure(\"not an IP address: localhost\")";
          Run.eq ~show:Fun.id (abort_of (fun () -> Nl_rt_eio.connect sw net "example.invalid" 1))
            "nl: connect to example.invalid:1: Failure(\"not an IP address: example.invalid\")")));
  Run.register "rt.eio: Fiber.fork attaches to the switch: Switch.run returns after the forked fiber" (fun () ->
    under (fun _ ->
      let order = ref [] in
      Nl_rt_eio.switch_run (fun sw ->
          Nl_rt_eio.fork sw (fun () -> Eio.Fiber.yield (); Eio.Fiber.yield (); order := "forked" :: !order);
          order := "body" :: !order);
      order := "after" :: !order;
      Run.eq ~show:(String.concat ",") (List.rev !order) [ "body"; "forked"; "after" ]));
  Run.register "rt.eio: load? is None when the path is missing, unreadable or not a file" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let p n = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d n) in
          Out_channel.with_open_bin (Filename.concat d "f") (fun oc -> output_string oc "x");
          Run.eq (Nl_rt_eio.load_opt (p "f")) (Some "x");
          Run.eq (Nl_rt_eio.load_opt (p "missing")) None;
          Run.eq (Nl_rt_eio.load_opt (p "")) None;
          Unix.chmod (Filename.concat d "f") 0;
          if Unix.geteuid () <> 0 then Run.eq (Nl_rt_eio.load_opt (p "f")) None)));
  Run.register "rt.eio: save creates or truncates the file (mode 0o644); append appends, creating it if missing" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let f = Filename.concat d "f" and g = Filename.concat d "g" in
          let p n = Eio.Path.( / ) (Eio.Stdenv.fs env) n in
          let um = Unix.umask 0o022 in
          ignore (Unix.umask um);
          let perm n = (Unix.stat n).st_perm in
          Run.eq (Nl_rt_eio.save (p f) "long text") (Ok ());
          Run.eq (Nl_rt_eio.save (p f) "ab") (Ok ());
          Run.eq ~show:Fun.id (In_channel.with_open_bin f In_channel.input_all) "ab";
          Run.eq ~show:string_of_int (perm f) (0o644 land lnot um);
          Run.eq (Nl_rt_eio.append (p g) "1") (Ok ());
          Run.eq (Nl_rt_eio.append (p g) "2") (Ok ());
          Run.eq ~show:Fun.id (In_channel.with_open_bin g In_channel.input_all) "12";
          Run.eq ~show:string_of_int (perm g) (0o644 land lnot um);
          Run.eq (Result.is_error (Nl_rt_eio.save (p (Filename.concat d "no/such/f")) "x")) true)));
  Run.register "rt.eio: is-file and is-directory are Ok false when the path is missing or of the other kind" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let p n = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d n) in
          Out_channel.with_open_bin (Filename.concat d "f") (fun oc -> output_string oc "x");
          Run.eq (Nl_rt_eio.is_file (p "f"), Nl_rt_eio.is_directory (p "f")) (Ok true, Ok false);
          Run.eq (Nl_rt_eio.is_file (p ""), Nl_rt_eio.is_directory (p "")) (Ok false, Ok true);
          Run.eq (Nl_rt_eio.is_file (p "missing"), Nl_rt_eio.is_directory (p "missing")) (Ok false, Ok false))));
  Run.register "rt.eio: mkdirs accepts an existing directory (mode 0o755); read-dir is sorted; rmtree is Ok when already missing" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let p n = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d n) in
          let um = Unix.umask 0o022 in
          ignore (Unix.umask um);
          Run.eq (Nl_rt_eio.mkdirs (p "a/b")) (Ok ());
          Run.eq (Nl_rt_eio.mkdirs (p "a/b")) (Ok ());
          Run.eq ~show:string_of_int (Unix.stat (Filename.concat d "a/b")).st_perm (0o755 land lnot um);
          List.iter (fun n -> Out_channel.with_open_bin (Filename.concat d ("a/" ^ n)) (fun _ -> ())) [ "z"; "m"; "c" ];
          Run.eq (Nl_rt_eio.read_dir (p "a")) (Ok [ "b"; "c"; "m"; "z" ]);
          Run.eq (Nl_rt_eio.rmtree (p "a")) (Ok ());
          Run.eq (Sys.file_exists (Filename.concat d "a")) false;
          Run.eq (Nl_rt_eio.rmtree (p "a")) (Ok ()))));
  Run.register "rt.eio: mtime? and modified? are None when the path cannot be statted" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let p = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d "missing") in
          Run.eq (Nl_rt_eio.mtime_opt p) None;
          Run.eq (Nl_rt_eio.modified_opt p) None)));
  Run.register "rt.eio: disk a key that names a directory of another key fails with the I/O Error, the index unchanged" (fun () ->
    under (fun env ->
      let d = Testlib.temp_dir "nl-disk" "" in
      let dk = disk_ok (Nl_rt_eio.disk_make ~dir:(disk_dir env d) ~max_bytes:100 ()) in
      Run.eq ~show:show_added (Nl_rt_eio.disk_put dk "a/b" "x") (Ok Nl_rt.Bounded.Stored);
      (match Nl_rt_eio.disk_put dk "a" "y" with
       | Error m -> Run.eq ~show:Fun.id (String.sub m 0 (min 34 (String.length m))) "Eio.Io Unix_error (Is a directory,"
       | r -> failwith ("not an I/O Error: " ^ show_added r));
      Run.eq (Nl_rt_eio.disk_length dk, Nl_rt_eio.disk_bytes dk) (1, 1);
      Run.eq (Nl_rt_eio.disk_get_opt dk "a/b") (Some "x");
      Run.eq (Nl_rt_eio.disk_get_opt dk "a") None));
  Run.register "rt.eio: join with a name that escapes the directory is a value; using it fails at IO time" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          Out_channel.with_open_bin (Filename.concat d "secret") (fun oc -> output_string oc "s");
          Unix.mkdir (Filename.concat d "box") 0o700;
          Eio.Path.with_open_dir (Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d "box")) (fun box ->
              Out_channel.with_open_bin (Filename.concat d "box/inside") (fun oc -> output_string oc "i");
              Run.eq (Nl_rt_eio.load_opt (Nl_rt_eio.join (box :> Nl_rt_eio.path) "inside")) (Some "i");
              let esc = Nl_rt_eio.join (box :> Nl_rt_eio.path) "../secret" in
              Run.eq (Nl_rt_eio.load_opt esc) None);
          (* the root Path.open-dir? returns confines the same way *)
          Eio.Switch.run (fun sw ->
              match Nl_rt_eio.open_dir_opt sw (Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d "box")) with
              | None -> failwith "open_dir_opt box: None"
              | Some root ->
                  Run.eq (Nl_rt_eio.load_opt (Nl_rt_eio.join root "inside")) (Some "i");
                  let esc = Nl_rt_eio.join root "../secret" in
                  Run.eq (Nl_rt_eio.load_opt esc) None;
                  let m = abort_of (fun () -> Nl_rt_eio.load_max esc ~max:8) in
                  Run.contains m "nl: load-max: ";
                  (match Nl_rt_eio.save esc "x" with Error _ -> () | Ok () -> failwith "save through ../ was Ok");
                  (* read-dir through the escape is an Error too *)
                  (match Nl_rt_eio.read_dir (Nl_rt_eio.join root "..") with Error _ -> () | Ok _ -> failwith "read-dir through .. was Ok");
                  Run.eq (In_channel.with_open_bin (Filename.concat d "secret") In_channel.input_all) "s"))));
  Run.register "rt.eio: open-dir? is Some on a directory, None on a missing path or a regular file" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          Out_channel.with_open_bin (Filename.concat d "f") (fun oc -> output_string oc "f");
          Out_channel.with_open_bin (Filename.concat d "g") (fun oc -> output_string oc "g");
          let p n = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d n) in
          Eio.Switch.run (fun sw ->
              (match Nl_rt_eio.open_dir_opt sw (p "") with
               | Some root -> Run.eq (Nl_rt_eio.load_opt (Nl_rt_eio.join root "g")) (Some "g")
               | None -> failwith "open_dir_opt on a directory: None");
              Run.eq (Option.is_none (Nl_rt_eio.open_dir_opt sw (p "missing"))) true;
              Run.eq (Option.is_none (Nl_rt_eio.open_dir_opt sw (p "f"))) true))));
  Run.register "rt.eio: a root used after its switch finished: load? None, load-max aborts, save and read-dir Error; open-dir? on that switch aborts" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          Out_channel.with_open_bin (Filename.concat d "g") (fun oc -> output_string oc "g");
          let p = Eio.Path.( / ) (Eio.Stdenv.fs env) d in
          let root, dead = Eio.Switch.run (fun sw -> match Nl_rt_eio.open_dir_opt sw p with Some r -> (r, sw) | None -> failwith "open_dir_opt: None") in
          let g = Nl_rt_eio.join root "g" in
          Run.eq (Nl_rt_eio.load_opt g) None;
          Run.contains (abort_of (fun () -> Nl_rt_eio.load_max g ~max:8)) "nl: load-max: ";
          (match Nl_rt_eio.save (Nl_rt_eio.join root "h") "x" with Error _ -> () | Ok () -> failwith "save through a dead root was Ok");
          (match Nl_rt_eio.read_dir root with Error _ -> () | Ok _ -> failwith "read-dir through a dead root was Ok");
          Run.eq (Sys.file_exists (Filename.concat d "h")) false;
          let m = abort_of (fun () -> Nl_rt_eio.open_dir_opt dead p) in
          let prefix = "nl: open-dir (use of a closed flow or socket, or of a switch after Switch.run returned): " in
          Run.eq ~show:Fun.id (String.sub m 0 (min (String.length prefix) (String.length m))) prefix)));
  Run.register "rt.eio: a directory without read permission opens; read-dir through it is an Error" (fun () ->
    if Unix.geteuid () = 0 then prerr_endline "rt.eio: mode-0o000 test skipped: the test user is root (permissions are not enforced)"
    else
      under (fun env ->
        let d = fresh_dir () in
        let locked = Filename.concat d "locked" in
        Unix.mkdir locked 0o700;
        Fun.protect
          ~finally:(fun () -> (try Unix.chmod locked 0o700 with Unix.Unix_error _ -> ()); rm_rf d)
          (fun () ->
            Unix.chmod locked 0o000;
            Eio.Switch.run (fun sw ->
                match Nl_rt_eio.open_dir_opt sw (Eio.Path.( / ) (Eio.Stdenv.fs env) locked) with
                | None -> failwith "open_dir_opt on a mode-000 directory: None"
                | Some root -> (
                    match Nl_rt_eio.read_dir root with Error _ -> () | Ok _ -> failwith "read-dir of a mode-000 directory was Ok")))));
  Run.register "rt.eio: flight ttl counts from the leader's call, not a later waiter's ~now" (fun () ->
    under (fun _ ->
      let fl = Nl_rt_eio.flight_make ~cap:4 ~ttl_ms:100 () in
      let gate, open_gate = Eio.Promise.create () in
      let computes = ref 0 in
      Eio.Fiber.both
        (fun () -> Run.eq (Nl_rt_eio.flight_get fl ~now:0. "k" (fun () -> incr computes; Eio.Promise.await gate; Ok 1)) (Ok 1))
        (fun () ->
          Eio.Fiber.yield ();
          Eio.Fiber.both
            (fun () -> Run.eq (Nl_rt_eio.flight_get fl ~now:50. "k" (fun () -> incr computes; Ok 2)) (Ok 1))
            (fun () -> Eio.Fiber.yield (); Eio.Promise.resolve open_gate ()));
      Run.eq !computes 1;
      Run.eq (Nl_rt_eio.flight_find fl ~now:99. "k") (Some 1);
      Run.eq (Nl_rt_eio.flight_find fl ~now:100. "k") None));
  Run.register "rt.eio: a zone file of 1_048_576 bytes loads, one of 1_048_577 does not" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let sized total =
            let chars = total - 44 - 6 - (5 * 209_705) in
            let times = List.init 209_705 Fun.id in
            Test_time.tzif ~version:'\000' ~ts:4 times (List.map (fun _ -> 0) times) [ (0, 0, 0) ] (String.make chars '\000') ""
          in
          List.iter
            (fun (name, total) ->
              let b = sized total in
              Run.eq ~show:string_of_int (String.length b) total;
              Run.eq (Option.is_some (Nl_rt.Time.tz_of_tzif name b)) true;
              Out_channel.with_open_bin (Filename.concat d name) (fun oc -> output_string oc b))
            [ ("Fits", 1_048_576); ("Over", 1_048_577) ];
          let td = Eio.Path.( / ) (Eio.Stdenv.fs env) d in
          Run.eq ~show:Fun.id (zname (Nl_rt_eio.load_zone_opt td "Fits")) "Fits";
          Run.eq ~show:Fun.id (zname (Nl_rt_eio.load_zone_opt td "Over")) "<none>")));
  Run.register "rt.eio: load_zone accepts a 64-byte name and refuses a 65-byte one that exists" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let utc = Test_time.tzif ~version:'2' ~ts:8 [] [] [ (0, 0, 0) ] "UTC\000" "UTC0" in
          let n = String.make 64 'z' in
          List.iter (fun name -> Out_channel.with_open_bin (Filename.concat d name) (fun oc -> output_string oc utc)) [ n; n ^ "z" ];
          let td = Eio.Path.( / ) (Eio.Stdenv.fs env) d in
          Run.eq ~show:Fun.id (zname (Nl_rt_eio.load_zone_opt td n)) n;
          Run.eq (Sys.file_exists (Filename.concat d (n ^ "z"))) true;
          Run.eq ~show:Fun.id (zname (Nl_rt_eio.load_zone_opt td (n ^ "z"))) "<none>")))

(* path kinds, size, ranged read, timeout, fiber map; in process only, in the test's
   own directory (a FIFO is made, never opened; the socket is a Unix-domain one bound, never connected, in its own short
   directory under /tmp) *)
let show_kind = function
  | None -> "None"
  | Some Nl_rt_eio.File -> "File"
  | Some Nl_rt_eio.Directory -> "Directory"
  | Some Nl_rt_eio.Symlink -> "Symlink"
  | Some Nl_rt_eio.Special -> "Special"

let show_range = function
  | Ok s -> Printf.sprintf "Ok %S" s
  | Error Nl_rt_eio.Absent -> "Absent"
  | Error Nl_rt_eio.Too_large -> "Too_large"
  | Error (Nl_rt_eio.Unreadable m) -> "Unreadable " ^ m

(* the errno-typed results. Fixtures in a fresh temp dir; modes restored before removal *)
let show_fs = function
  | Nl_rt_eio.No_entry -> "No_entry"
  | Nl_rt_eio.Not_dir -> "Not_dir"
  | Nl_rt_eio.Denied m -> "Denied " ^ m
  | Nl_rt_eio.Outside _ -> "Outside"
  | Nl_rt_eio.Errno m -> "Errno " ^ m
  | Nl_rt_eio.Unexpected m -> "Unexpected " ^ m

let show_res = function Ok _ -> "Ok" | Error e -> show_fs e
let as_root () = Unix.geteuid () = 0
let eloop = "Errno " ^ Unix.error_message Unix.ELOOP

(* d/f "x", d/l -> f, d/dangling, d/loop -> loop, d/z mode 0o000, d/locked (0o600) holding g, d/sub/inner,
   d/sub/abs -> <d>/f, d/sub/out -> ../f *)
let fs_fixture d =
  let w n s = Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc s) in
  w "f" "x";
  Unix.symlink "f" (Filename.concat d "l");
  Unix.symlink "nowhere" (Filename.concat d "dangling");
  Unix.symlink "loop" (Filename.concat d "loop");
  w "z" "z";
  Unix.chmod (Filename.concat d "z") 0o000;
  Unix.mkdir (Filename.concat d "locked") 0o700;
  w "locked/g" "g";
  Unix.chmod (Filename.concat d "locked") 0o600;
  Unix.mkdir (Filename.concat d "sub") 0o700;
  w "sub/inner" "i";
  Unix.symlink (Filename.concat d "f") (Filename.concat d "sub/abs");
  Unix.symlink "../f" (Filename.concat d "sub/out")

let with_fs_fixture f =
  let d = fresh_dir () in
  Fun.protect
    ~finally:(fun () -> (try Unix.chmod (Filename.concat d "locked") 0o700 with Unix.Unix_error _ -> ()); rm_rf d)
    (fun () -> fs_fixture d; f d)

(* the load/mtime/realpath classifications as (row, result) under one backend's env; the Ok values are
   checked here, the Outside text is never compared *)
let fs_rows (env : Eio_unix.Stdenv.base) d =
  let p n : Nl_rt_eio.path = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d n) in
  let rows = ref [] in
  let add k v = rows := (k, v) :: !rows in
  let perm = not (as_root ()) in
  add "load f" (match Nl_rt_eio.load_res (p "f") with Ok s -> "Ok " ^ s | Error e -> show_fs e);
  List.iter (fun n -> add ("load " ^ n) (show_res (Nl_rt_eio.load_res (p n)))) [ "missing"; "dangling"; "f/x"; "sub"; "loop" ];
  if perm then List.iter (fun n -> add ("load " ^ n) (show_res (Nl_rt_eio.load_res (p n)))) [ "z"; "locked/g" ];
  (match Nl_rt_eio.mtime_res (p "f"), Nl_rt_eio.modified_res (p "f") with
   | Ok m, Ok us ->
       if not (Float.equal m (Unix.stat (Filename.concat d "f")).Unix.st_mtime) then failwith "mtime_res <> Unix.stat";
       if us <> Nl_rt_eio.us_of_seconds m then failwith "modified_res <> us_of_seconds mtime";
       add "mtime f" "Ok"
   | _ -> failwith "mtime_res/modified_res of a file");
  List.iter
    (fun n ->
      let a = show_res (Nl_rt_eio.mtime_res (p n)) and b = show_res (Nl_rt_eio.modified_res (p n)) in
      if a <> b then failwith ("mtime_res and modified_res differ on " ^ n);
      add ("mtime " ^ n) a)
    ([ "missing"; "dangling"; "f/x"; "loop"; "z" ] @ if perm then [ "locked/g" ] else []);
  (match Nl_rt_eio.realpath_res (p "l") with
   | Ok s -> if s <> Unix.realpath (Filename.concat d "f") then failwith ("realpath_res l: " ^ s); add "realpath l" "Ok"
   | Error e -> failwith ("realpath_res l: " ^ show_fs e));
  List.iter (fun n -> add ("realpath " ^ n) (show_res (Nl_rt_eio.realpath_res (p n)))) [ "missing"; "f/x"; "loop" ];
  Eio.Switch.run (fun sw ->
      match Nl_rt_eio.open_dir_opt sw (p "sub") with
      | None -> failwith "open_dir_opt sub"
      | Some root ->
          let r n = Nl_rt_eio.join root n in
          List.iter (fun n -> add ("root load " ^ n) (show_res (Nl_rt_eio.load_res (r n)))) [ "../f"; "abs" ];
          add "root mtime ../f" (show_res (Nl_rt_eio.mtime_res (r "../f")));
          (match Nl_rt_eio.realpath_res (r "inner") with
           | Ok s ->
               if not (String.starts_with ~prefix:"/" s && String.ends_with ~suffix:"/sub/inner" s) then failwith ("realpath_res inner: " ^ s);
               add "root realpath inner" "Ok"
           | Error e -> failwith ("realpath_res inner: " ^ show_fs e));
          List.iter (fun n -> add ("root realpath " ^ n) (show_res (Nl_rt_eio.realpath_res (r n)))) [ "../f"; "out" ]);
  List.rev !rows

let fs_expected () =
  let perm = not (as_root ()) in
  [ ("load f", "Ok x"); ("load missing", "No_entry"); ("load dangling", "No_entry"); ("load f/x", "Not_dir");
    ("load sub", "Errno Is a directory"); ("load loop", eloop) ]
  @ (if perm then [ ("load z", "Denied Permission denied"); ("load locked/g", "Denied Permission denied") ] else [])
  @ [ ("mtime f", "Ok"); ("mtime missing", "No_entry"); ("mtime dangling", "No_entry"); ("mtime f/x", "Not_dir");
      ("mtime loop", eloop); ("mtime z", "Ok") ]
  @ (if perm then [ ("mtime locked/g", "Denied Permission denied") ] else [])
  @ [ ("realpath l", "Ok"); ("realpath missing", "No_entry"); ("realpath f/x", "Not_dir"); ("realpath loop", eloop);
      ("root load ../f", "Outside"); ("root load abs", "Outside"); ("root mtime ../f", "Outside");
      ("root realpath inner", "Ok"); ("root realpath ../f", "Outside"); ("root realpath out", "Outside") ]

let show_rows l = String.concat "\n" (List.map (fun (k, v) -> k ^ " -> " ^ v) l)
let rows_with prefixes l = List.filter (fun (k, _) -> List.exists (fun prefix -> String.starts_with ~prefix k) prefixes) l
let root_skip what = if as_root () then print_endline ("rt.eio: " ^ what ^ ": EACCES rows skipped (running as root)")

let init_path_results () =
  Run.register "rt.eio: fs_error_of classifies" (fun () ->
    let u c = Eio_unix.Unix_error (c, "openat2", "p") in
    let c e = show_fs (Nl_rt_eio.fs_error_of e) in
    Run.eq ~show:Fun.id (c (Eio.Fs.err (Eio.Fs.Not_found (u Unix.ENOENT)))) "No_entry";
    Run.eq ~show:Fun.id (c (Eio.Fs.err (Eio.Fs.Permission_denied (u Unix.EACCES)))) "Denied Permission denied";
    Run.eq ~show:Fun.id (c (Eio.Fs.err (Eio.Fs.Permission_denied (u Unix.EPERM)))) "Denied Operation not permitted";
    Run.eq ~show:Fun.id (c (Eio.Fs.err (Eio.Fs.Permission_denied (u Unix.EXDEV)))) "Outside";
    Run.eq ~show:Fun.id (c (Eio.Exn.create (Eio.Exn.X (u Unix.ENOTDIR)))) "Not_dir";
    Run.eq ~show:Fun.id (c (Unix.Unix_error (Unix.ENOTDIR, "stat", "p"))) "Not_dir";
    Run.eq ~show:Fun.id (c (Eio.Exn.create (Eio.Exn.X (u Unix.EISDIR)))) ("Errno " ^ Unix.error_message Unix.EISDIR);
    Run.eq ~show:Fun.id (c (Unix.Unix_error (Unix.ENOENT, "stat", "p"))) "No_entry";
    Run.eq ~show:Fun.id (c (Eio.Exn.create (Eio.Exn.X (u Unix.ENOENT)))) "No_entry";
    Run.eq ~show:Fun.id (c (Unix.Unix_error (Unix.EACCES, "stat", "p"))) "Denied Permission denied";
    Run.eq ~show:Fun.id (c (Eio.Exn.create (Eio.Exn.X (u Unix.EACCES)))) "Denied Permission denied";
    Run.eq ~show:Fun.id (c (Eio.Exn.create (Eio.Exn.X (u Unix.EPERM)))) "Denied Operation not permitted";
    Run.eq ~show:Fun.id (c (Unix.Unix_error (Unix.ELOOP, "stat", "p"))) ("Errno " ^ Unix.error_message Unix.ELOOP);
    Run.eq ~show:Fun.id (c (Failure "x")) "Unexpected Failure(\"x\")";
    (* fs_catch re-raises Stack_overflow and Out_of_memory (with Cancelled); everything else is a value *)
    let escapes e = match Nl_rt_eio.fs_catch (fun () -> raise e) with _ -> "caught" | exception e' when e' == e -> "escapes" in
    Run.eq ~show:Fun.id (escapes Stack_overflow) "escapes";
    Run.eq ~show:Fun.id (escapes Out_of_memory) "escapes";
    Run.eq ~show:Fun.id
      (match Nl_rt_eio.fs_catch (fun () -> failwith "y") with Error e -> show_fs e | Ok () -> "Ok")
      "Unexpected Failure(\"y\")");
  Run.register "rt.eio: Path.load results" (fun () ->
    root_skip "Path.load results";
    under (fun env ->
        with_fs_fixture (fun d ->
            Run.eq ~show:show_rows (rows_with [ "load "; "root load " ] (fs_rows env d)) (rows_with [ "load "; "root load " ] (fs_expected ())))));
  Run.register "rt.eio: Path.mtime and modified results" (fun () ->
    root_skip "Path.mtime and modified results";
    under (fun env ->
        with_fs_fixture (fun d ->
            Run.eq ~show:show_rows (rows_with [ "mtime "; "root mtime " ] (fs_rows env d)) (rows_with [ "mtime "; "root mtime " ] (fs_expected ()));
            let p n = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d n) in
            List.iter
              (fun n ->
                if Nl_rt_eio.mtime_opt (p n) <> None || Nl_rt_eio.modified_opt (p n) <> None || Nl_rt_eio.load_opt (p n) <> None then
                  failwith ("an _opt is Some on " ^ n))
              ([ "missing"; "dangling"; "f/x"; "loop" ] @ if as_root () then [] else [ "locked/g" ]);
            Eio.Switch.run (fun sw ->
                match Nl_rt_eio.open_dir_opt sw (p "sub") with
                | None -> failwith "open_dir_opt sub"
                | Some root ->
                    let e = Nl_rt_eio.join root "../f" in
                    if Nl_rt_eio.mtime_opt e <> None || Nl_rt_eio.modified_opt e <> None || Nl_rt_eio.load_opt e <> None then
                      failwith "an _opt is Some on the root escape ../f"))));
  Run.register "rt.eio: Path.realpath results" (fun () ->
    under (fun env ->
        with_fs_fixture (fun d ->
            Run.eq ~show:show_rows (rows_with [ "realpath "; "root realpath " ] (fs_rows env d)) (rows_with [ "realpath "; "root realpath " ] (fs_expected ())));
        (* an existing name under the unit cwd, never created here *)
        match Nl_rt_eio.realpath_res (Eio.Path.( / ) (Eio.Stdenv.cwd env) ".") with
        | Ok s -> Run.eq ~show:Fun.id s (Unix.realpath ".")
        | Error e -> failwith ("realpath_res of cwd: " ^ show_fs e)));
  Run.register "rt.eio: Path.load re-raises a cancellation" (fun () ->
    let dir = Testlib.temp_dir "nl_load_res_cancel" "" in
    let fifo = Filename.concat dir "f" in
    Unix.mkfifo fifo 0o600;
    let keep = Unix.openfile fifo [ O_RDWR ] 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close keep; Sys.remove fifo; Sys.rmdir dir)
      (fun () ->
        under (fun env ->
            let outcome = ref "none" in
            Eio.Fiber.first
              (fun () ->
                try
                  ignore (Nl_rt_eio.load_res (Eio.Path.( / ) (Eio.Stdenv.fs env) fifo));
                  outcome := "returned"
                with Eio.Cancel.Cancelled _ as e ->
                  outcome := "cancelled";
                  raise e)
              (fun () -> Eio.Fiber.yield ());
            Run.eq ~show:Fun.id !outcome "cancelled")));
  Run.register "rt.eio: fs errors agree on both backends" (fun () ->
    root_skip "fs errors agree on both backends";
    with_fs_fixture (fun d ->
        let posix = Eio_posix.run (fun env -> fs_rows (env :> Eio_unix.Stdenv.base) d) in
        Run.eq ~show:show_rows posix (fs_expected ());
        match
          Eio_linux.run
            ~fallback:(fun (`Msg m) -> print_endline ("rt.eio: eio_linux row skipped: " ^ m); None)
            (fun env -> Some (fs_rows (env :> Eio_unix.Stdenv.base) d))
        with
        | None -> ()
        | Some linux -> Run.eq ~show:show_rows linux posix))

(* under?, temp-file, unlink, temp-dir. Fixtures in a fresh temp dir; the cwd is never written *)
let native_of (p : Nl_rt_eio.path) = Eio.Path.native_exn p

let sp_under (env : Eio_unix.Stdenv.base) d =
  let dir : Nl_rt_eio.path = Eio.Path.( / ) (Eio.Stdenv.fs env) d in
  let show = function None -> "None" | Some p -> "Some " ^ native_of p in
  List.iter (fun s -> Run.eq ~show (Nl_rt_eio.under_opt dir s) None) [ ""; "/f"; "a/../f"; ".."; "a/.."; "a\000b"; "a/b\000" ];
  List.iter
    (fun (s, want) -> Run.eq ~show:Fun.id (show (Nl_rt_eio.under_opt dir s)) ("Some " ^ want))
    [ ("f", d ^ "/f"); ("./f", d ^ "/f"); ("a//b/", d ^ "/a/b"); (".", d); ("a..b", d ^ "/a..b") ];
  Out_channel.with_open_bin (Filename.concat d "f") (fun oc -> output_string oc "F");
  Eio.Switch.run (fun sw ->
      match Nl_rt_eio.open_dir_opt sw dir with
      | None -> failwith "open_dir_opt"
      | Some root -> (
          match Nl_rt_eio.under_opt root "./f" with
          | None -> failwith "under_opt root ./f"
          | Some p -> Run.eq ~show:Fun.id (Eio.Path.load p) "F"))

let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

let sp_backend = ref "eio_main"

let sp_temp (env : Eio_unix.Stdenv.base) d =
  let dir : Nl_rt_eio.path = Eio.Path.( / ) (Eio.Stdenv.fs env) d in
  let make p = match Nl_rt_eio.temp_file_res p ~prefix:"nl-t-" ~suffix:".png" with Ok q -> q | Error e -> failwith ("temp_file_res: " ^ show_fs e) in
  let check q =
    let n = native_of q in
    Run.eq ~show:Fun.id (Filename.dirname n) d;
    let b = Filename.basename n in
    if not (String.length b = 15 && String.starts_with ~prefix:"nl-t-" b && String.ends_with ~suffix:".png" b
            && String.for_all is_hex (String.sub b 5 6)) then failwith ("temp name: " ^ b);
    let st = Unix.stat n in
    Run.eq ~show:(Printf.sprintf "%o") st.Unix.st_perm 0o600;
    Run.eq ~show:string_of_int st.Unix.st_size 0;
    b
  in
  let q1 = make dir and q2 = make dir in
  let b1 = check q1 and b2 = check q2 in
  if b1 = b2 then failwith "two temp files share a name";
  let listing () = List.sort compare (Array.to_list (Sys.readdir d)) in
  let before = listing () in
  List.iter
    (fun (prefix, suffix) ->
      Run.eq ~show:show_res (Nl_rt_eio.temp_file_res dir ~prefix ~suffix) (Error (Nl_rt_eio.Unexpected "temp-file: bad affix")))
    [ ("a/", ""); ("", "/b"); ("a\000", ""); ("", "\000") ];
  Run.eq ~show:(String.concat ",") (listing ()) before;
  Run.eq ~show:show_res (Nl_rt_eio.unlink_res q1) (Ok ());
  Run.eq ~show:show_res (Nl_rt_eio.unlink_res q1) (Error Nl_rt_eio.No_entry);
  Run.eq ~show:show_res (Nl_rt_eio.unlink_res q2) (Ok ());
  Unix.mkdir (Filename.concat d "sd") 0o700;
  (match Nl_rt_eio.unlink_res (Eio.Path.( / ) dir "sd") with
   | Error ((Nl_rt_eio.Errno _ | Nl_rt_eio.Denied _) as e) -> print_endline ("rt.eio: unlink of a dir under " ^ !sp_backend ^ ": " ^ show_fs e)
   | r -> failwith ("unlink of a dir: " ^ show_res r));
  Eio.Switch.run (fun sw ->
      match Nl_rt_eio.open_dir_opt sw dir with
      | None -> failwith "open_dir_opt"
      | Some root ->
          let q = make root in
          if not (Sys.file_exists (Filename.concat d (Filename.basename (native_of q)))) then failwith "root temp file missing";
          Run.eq ~show:show_res (Nl_rt_eio.unlink_res q) (Ok ());
          Run.eq ~show:show_res (Nl_rt_eio.unlink_res q) (Error Nl_rt_eio.No_entry));
  Run.eq ~show:(String.concat ",") (listing ()) [ "sd" ]

let show_attempt = function `Made -> "Made" | `Taken -> "Taken" | `Failed e -> "Failed " ^ show_fs e

let sp_attempt (env : Eio_unix.Stdenv.base) d =
  let q : Nl_rt_eio.path = Eio.Path.( / ) (Eio.Path.( / ) (Eio.Stdenv.fs env) d) "fixed" in
  Run.eq ~show:show_attempt (Nl_rt_eio.temp_attempt q) `Made;
  Run.eq ~show:show_attempt (Nl_rt_eio.temp_attempt q) `Taken

let with_sp_dir f = let d = fresh_dir () in Fun.protect ~finally:(fun () -> rm_rf d) (fun () -> f d)
let sp_all env = List.iter (fun row -> with_sp_dir (row env)) [ sp_under; sp_temp; sp_attempt ]

let init_path_temp () =
  Run.register "rt.eio: Path.under? refuses escapes" (fun () -> under (fun env -> with_sp_dir (sp_under env)));
  Run.register "rt.eio: Path.temp-file and unlink" (fun () -> under (fun env -> with_sp_dir (sp_temp env)));
  Run.register "rt.eio: Path.temp-file retries a collision" (fun () -> under (fun env -> with_sp_dir (sp_attempt env)));
  Run.register "rt.eio: Stdenv.temp-dir is the host temp dir" (fun () ->
    let orig = Filename.get_temp_dir_name () in
    Fun.protect ~finally:(fun () -> Filename.set_temp_dir_name orig) (fun () ->
        under (fun env ->
            let t () = native_of (Nl_rt_eio.temp_dir env) in
            if Filename.is_relative orig then Run.eq ~show:Fun.id (t ()) "/tmp" else Run.eq ~show:Fun.id (t ()) orig;
            Filename.set_temp_dir_name "rel";
            Run.eq ~show:Fun.id (t ()) "/tmp";
            Filename.set_temp_dir_name "";
            Run.eq ~show:Fun.id (t ()) "/tmp")));
  Run.register "rt.eio: under?, temp-file and unlink agree on both backends" (fun () ->
    Fun.protect ~finally:(fun () -> sp_backend := "eio_main") (fun () ->
        sp_backend := "eio_posix";
        Eio_posix.run (fun env -> sp_all (env :> Eio_unix.Stdenv.base));
        sp_backend := "eio_linux";
        Eio_linux.run
          ~fallback:(fun (`Msg m) -> print_endline ("rt.eio: eio_linux row skipped: " ^ m))
          (fun env -> sp_all (env :> Eio_unix.Stdenv.base))))

(* Stdenv.stderr writes one whole line to fd 2; Stdenv.getenv? reads a name through the test's own env
   table (getenv_opt_with), never the process env; an empty value is None *)
let init_stderr_getenv () =
  Run.register "rt.eio: Stdenv.stderr writes one line to fd 2" (fun () ->
    let f = Testlib.temp_file "nl_stderr" ".txt" in
    let fd = Unix.openfile f [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
    let saved = Unix.dup Unix.stderr in
    Fun.protect
      ~finally:(fun () -> Unix.dup2 saved Unix.stderr; Unix.close saved; Unix.close fd)
      (fun () ->
        Unix.dup2 fd Unix.stderr;
        under (fun env -> Nl_rt_eio.copy_string "route item-detail: Query\n" (Nl_rt_eio.stderr env)));
    let got = In_channel.with_open_bin f In_channel.input_all in
    Sys.remove f;
    Run.eq ~show:Fun.id got "route item-detail: Query\n");
  Run.register "rt.eio: Stdenv.getenv? reads the test's own table; unset and empty are None" (fun () ->
    let table = [ ("APP_NOTIFY_ADDR", "notify@example.test"); ("EMPTY", "") ] in
    let getenv n = List.assoc_opt n table in
    let show = function Some s -> "Some " ^ s | None -> "None" in
    Run.eq ~show (Nl_rt_eio.getenv_opt_with ~getenv "APP_NOTIFY_ADDR") (Some "notify@example.test");
    Run.eq ~show (Nl_rt_eio.getenv_opt_with ~getenv "EMPTY") None;
    Run.eq ~show (Nl_rt_eio.getenv_opt_with ~getenv "ABSENT") None);
  (* the shim itself over the real process env, read only, never set: HOME agrees with
     Sys.getenv_opt whatever it returns (unset or empty is None, so the row holds when a harness unsets HOME),
     and a name nothing sets is None *)
  Run.register "rt.eio: Stdenv.getenv? reads the process env: HOME agrees, an unset name is None" (fun () ->
    let show = function Some s -> "Some <" ^ string_of_int (String.length s) ^ " bytes>" | None -> "None" in
    let home = match Sys.getenv_opt "HOME" with Some "" | None -> None | v -> v in
    under (fun env ->
      Run.eq ~show (Nl_rt_eio.getenv_opt env "HOME") home;
      Run.eq ~show (Nl_rt_eio.getenv_opt env "NL_TEST_UNSET_VARIABLE_X") None))

let init_extras () =
  Run.register "rt.eio: kind?, link-kind? and size? on a file, a directory, symlinks, a FIFO, a socket, a missing path" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      (* the socket in a short fixed parent: sun_path holds 108 bytes, and TMPDIR may be long *)
      let sd = Filename.temp_dir ~temp_dir:"/tmp" "nlsk" "" in
      Fun.protect ~finally:(fun () -> rm_rf d; rm_rf sd) (fun () ->
          let on n = Filename.concat d n in
          let at n = Eio.Path.( / ) (Eio.Stdenv.fs env) (on n) in
          Out_channel.with_open_bin (on "f") (fun oc -> output_string oc "hello");
          Unix.mkdir (on "sub") 0o700;
          Unix.symlink "f" (on "lf");
          Unix.symlink "sub" (on "ld");
          Unix.symlink "nope" (on "dangling");
          Unix.mkfifo (on "fifo") 0o600;
          let s = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
          Fun.protect ~finally:(fun () -> Unix.close s) (fun () -> Unix.bind s (Unix.ADDR_UNIX (Filename.concat sd "s")));
          let at n = if n = "sock" then Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat sd "s") else at n in
          let k n = show_kind (Nl_rt_eio.kind_opt (at n)) and l n = show_kind (Nl_rt_eio.link_kind_opt (at n)) in
          List.iter
            (fun (n, kind, link) ->
              Run.eq ~show:Fun.id (n ^ " " ^ k n) (n ^ " " ^ kind);
              Run.eq ~show:Fun.id (n ^ " " ^ l n) (n ^ " " ^ link))
            [ ("f", "File", "File"); ("sub", "Directory", "Directory"); ("lf", "File", "Symlink"); ("ld", "Directory", "Symlink");
              ("dangling", "None", "Symlink"); ("fifo", "Special", "Special"); ("sock", "Special", "Special"); ("missing", "None", "None") ];
          let size n = match Nl_rt_eio.size_opt (at n) with Some k -> string_of_int k | None -> "None" in
          Run.eq ~show:Fun.id (size "f") "5";
          Run.eq ~show:Fun.id (size "lf") "5";
          Run.eq ~show:Fun.id (size "missing") "None";
          Run.eq ~show:Fun.id (size "dangling") "None")));
  Run.register "rt.eio: read-range at 0, mid, across the end, at the end, past the end, missing; a directory is Unreadable" (fun () ->
    under (fun env ->
      let d = fresh_dir () in
      Fun.protect ~finally:(fun () -> rm_rf d) (fun () ->
          let at n = Eio.Path.( / ) (Eio.Stdenv.fs env) (Filename.concat d n) in
          Out_channel.with_open_bin (Filename.concat d "f") (fun oc -> output_string oc "0123456789");
          let rr offset len = show_range (Nl_rt_eio.read_range (at "f") ~offset ~len) in
          Run.eq ~show:Fun.id (rr 0 10) {|Ok "0123456789"|};
          Run.eq ~show:Fun.id (rr 0 4) {|Ok "0123"|};
          Run.eq ~show:Fun.id (rr 3 4) {|Ok "3456"|};
          Run.eq ~show:Fun.id (rr 7 10) {|Ok "789"|};
          Run.eq ~show:Fun.id (rr 10 5) {|Ok ""|};
          Run.eq ~show:Fun.id (rr 50 5) {|Ok ""|};
          Run.eq ~show:Fun.id (show_range (Nl_rt_eio.read_range (at "missing") ~offset:0 ~len:5)) "Absent";
          let big = String.init 300_000 (fun i -> Char.chr (i mod 251)) in
          Out_channel.with_open_bin (Filename.concat d "big") (fun oc -> output_string oc big);
          Run.eq (Nl_rt_eio.read_range (at "big") ~offset:100_001 ~len:150_000 = Ok (String.sub big 100_001 150_000)) true;
          let unreadable = function Error (Nl_rt_eio.Unreadable _) -> "Unreadable" | r -> show_range r in
          Run.eq ~show:Fun.id (unreadable (Nl_rt_eio.read_range (Eio.Path.( / ) (Eio.Stdenv.fs env) d) ~offset:0 ~len:5)) "Unreadable";
          if Unix.geteuid () = 0 then print_endline "rt.eio: read-range on a 0o000 file skipped (running as root)"
          else begin
            Out_channel.with_open_bin (Filename.concat d "locked") (fun oc -> output_string oc "secret");
            Unix.chmod (Filename.concat d "locked") 0o000;
            (match Nl_rt_eio.read_range (at "locked") ~offset:0 ~len:5 with
             | Error (Nl_rt_eio.Unreadable m) ->
               Run.eq ~show:Fun.id (String.sub m 0 (min 27 (String.length m))) "Eio.Io Fs Permission_denied"
             | r -> Run.eq ~show:Fun.id (show_range r) "Unreadable")
          end)));
  Run.register "rt.eio: with-timeout? fires, returns Some, skips f on a zero or negative duration, lets f's exception out" (fun () ->
    under (fun env ->
      let c = Eio.Stdenv.clock env in
      let slept = ref false in
      Run.eq (Nl_rt_eio.with_timeout_opt c 20_000 (fun () -> Nl_rt_eio.clock_sleep c 200_000; slept := true; 1)) None;
      Run.eq !slept false;
      Run.eq (Nl_rt_eio.with_timeout_opt c 1_000_000 (fun () -> 7)) (Some 7);
      let called = ref 0 in
      Run.eq (Nl_rt_eio.with_timeout_opt c 0 (fun () -> incr called; 1)) None;
      Run.eq (Nl_rt_eio.with_timeout_opt c (-5) (fun () -> incr called; 1)) None;
      Run.eq ~show:string_of_int !called 0;
      Run.eq ~show:Fun.id (Testlib.abort_of (fun () -> Nl_rt_eio.with_timeout_opt c 1_000_000 (fun () -> Nl_rt.abort "boom"))) "boom"));
  Run.register "rt.eio: Fiber.map keeps list order, runs concurrently, max_fibers 1 runs in turn, an abort cancels the rest" (fun () ->
    under (fun env ->
      let c = Eio.Stdenv.clock env in
      let finished = ref [] in
      let step x = Nl_rt_eio.clock_sleep c (x * 20_000); finished := x :: !finished; x * 2 in
      Run.eq ~show:(fun l -> String.concat ";" (List.map string_of_int l)) (Nl_rt_eio.fiber_map step [ 3; 2; 1 ]) [ 6; 4; 2 ];
      Run.eq ~show:(fun l -> String.concat ";" (List.map string_of_int l)) (List.rev !finished) [ 1; 2; 3 ];
      finished := [];
      Run.eq (Nl_rt_eio.fiber_map ~max_fibers:1 step [ 3; 2; 1 ]) [ 6; 4; 2 ];
      Run.eq (List.rev !finished) [ 3; 2; 1 ];
      Run.eq (Nl_rt_eio.fiber_map step []) [];
      let done_ = ref 0 in
      let m =
        Testlib.abort_of (fun () ->
            Nl_rt_eio.fiber_map (fun x -> if x = 2 then Nl_rt.abort "two" else (Nl_rt_eio.clock_sleep c 1_000_000; incr done_; x)) [ 1; 2; 3 ])
      in
      Run.eq ~show:Fun.id m "two";
      Run.eq ~show:string_of_int !done_ 0));
  init_path_results ();
  init_path_temp ();
  init_stderr_getenv ()
