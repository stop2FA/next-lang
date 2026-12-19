(* Eio filesystem surface and the Hashtbl additions (capability modules). *)

let emit s =
  match Nl.Emit_file.file ~runtime_checks:false (Testlib.tast_file ~name:"t" s) with
  | Ok o -> o.ml
  | Error ds -> failwith (Nl.Diag.code (List.hd ds) ^ ": " ^ (List.hd ds).message)
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false
let contains hay needle = if not (has hay needle) then failwith (Printf.sprintf "expected %S in:\n%s" needle hay)

let items =
  "(fn f ((env : Eio.env) (p : Eio.path)) : unit\n\
  \  (let ((a (Eio.Stdenv.fs env)) (b (Eio.Stdenv.cwd env)) (c (Eio.Path.join p \"x\")) (d (Eio.Path.native p))\n\
  \        (e (Eio.Path.load? p)) (g (Eio.Path.save p \"s\")) (h (Eio.Path.append p \"s\")) (i (Eio.Path.mtime? p))\n\
  \        (j (Eio.Path.is-file p)) (k (Eio.Path.is-directory p)) (l (Eio.Path.mkdirs p)) (m (Eio.Path.read-dir p)) (n (Eio.Path.rmtree p))\n\
  \        (o (Eio.Path.load p)) (q (Eio.Path.mtime p)) (r (Eio.Path.modified p)) (s (Eio.Path.realpath p))\n\
  \        (td (Eio.Stdenv.temp-dir env)) (u (match (Eio.Path.under? p \"x\") ((Some _) 0) (None 1)))\n\
  \        (tf (match (Eio.Path.temp-file td ~prefix:\"a\" ~suffix:\"b\") ((Ok _) 0) ((Error _) 1))) (ul (Eio.Path.unlink p))\n\
  \        (t (match o ((Ok _) 0) ((Error Eio.Path.No-entry) 1) ((Error Eio.Path.Not-dir) 2) ((Error (Eio.Path.Denied _)) 3)\n\
  \                    ((Error (Eio.Path.Outside _)) 4) ((Error (Eio.Path.Errno _)) 5) ((Error (Eio.Path.Unexpected _)) 6))))\n\
  \    ()))\n"

let init () =
  Run.register "eio fs: every Path item types" (fun () ->
    Run.eq ~show:(String.concat ",") (Testlib.codes items) []);
  Run.register "eio fs: direct items emit without shim" (fun () ->
    let o = emit "(fn f ((env : Eio.env) (p : Eio.path)) : unit (let ((a (Eio.Stdenv.fs env)) (d (Eio.Path.native p))) ()))\n" in
    contains o "Eio.Stdenv.fs env"; contains o "Eio.Path.native p");
  Run.register "eio fs: shim items emit Nl_rt_eio names" (fun () ->
    let o = emit items in
    List.iter (contains o) [ "Nl_rt_eio.load_opt"; "Nl_rt_eio.mtime_opt"; "Nl_rt_eio.join"; "Nl_rt_eio.rmtree"; "Nl_rt_eio.load_res";
        "Nl_rt_eio.mtime_res"; "Nl_rt_eio.modified_res"; "Nl_rt_eio.realpath_res"; "Nl_rt_eio.temp_dir";
        "Nl_rt_eio.under_opt"; "Nl_rt_eio.temp_file_res"; "Nl_rt_eio.unlink_res"; "Nl_rt_eio.No_entry"; "Nl_rt_eio.Not_dir";
        "Nl_rt_eio.Denied"; "Nl_rt_eio.Outside"; "Nl_rt_eio.Errno"; "Nl_rt_eio.Unexpected" ]);
  Run.register "eio fs: Hashtbl additions emit Stdlib" (fun () ->
    let o = emit "(fn f ((t : (Hashtbl.t int int))) : unit\n  (let ((a (Hashtbl.filter-map-inplace (lambda ((k : int) (v : int)) (Some v)) t)) (b (Hashtbl.copy t)) (c (Hashtbl.reset t))) ()))\n" in
    List.iter (contains o) [ "Hashtbl.filter_map_inplace"; "Hashtbl.copy"; "Hashtbl.reset" ]);
  (* load-max, Stream and Lazy emit through their shims *)
  Run.register "eio fs: load-max, Stream and Lazy emit shims" (fun () ->
    let o =
      emit
        "(fn f ((env : Eio.env) (p : Eio.path)) : unit\n\
        \  (let ((r (Eio.Path.load-max p ~max:8)) (s (Stream.make 2)) (a (Stream.try-add? s 1)) (b (Stream.try-take? s)) (n (Stream.length s))\n\
        \        (u (Eio.Stream.add s 2)) (v (Eio.Stream.take s)) (c (Lazy.cell (lambda ((x : unit)) 1))) (w (Lazy.force c))\n\
        \        (e (match r ((Ok _) 0) ((Error Eio.Path.Too-large) 1) ((Error Eio.Path.Absent) 2) ((Error (Eio.Path.Unreadable _)) 3))))\n\
        \    ()))\n"
    in
    List.iter (contains o)
      [ "Nl_rt_eio.load_max"; "Nl_rt_eio.Too_large"; "Nl_rt_eio.Absent"; "Nl_rt_eio.stream_make"; "Nl_rt_eio.stream_try_add";
        "Nl_rt_eio.stream_try_take"; "Nl_rt_eio.stream_length"; "Nl_rt_eio.stream_add"; "Nl_rt_eio.stream_take";
        "Nl_rt.Lazy_cell.cell"; "Nl_rt.Lazy_cell.force" ])
