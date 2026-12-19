(* nl build: the stamp (check order, canonical JSON, sum file) and the build/* codes. *)
let init () = ()

module S = Nl.Stamp
module Source = Nl.Source

let write p s =
  let rec mk d = if not (Sys.file_exists d) then (mk (Filename.dirname d); Sys.mkdir d 0o755) in
  mk (Filename.dirname p);
  Out_channel.with_open_bin p (fun oc -> output_string oc s)

(* a served tree DIR/served holding a.mjs and sub/b.mjs, with its sources under DIR/root *)
let make ?(compiler = "c1") () =
  let dir = Testlib.temp_dir "nl-build" "" in
  write (dir ^ "/a.mjs") "a";
  write (dir ^ "/sub/b.mjs") "b";
  write (dir ^ "/root/app.nl") "(main)";
  write (dir ^ "/root/lib/x.nli") "x";
  let root = dir ^ "/root" in
  let inputs =
    [ ("app.nl", Source.observe (root ^ "/app.nl")); ("lib/x.nli", Source.observe (root ^ "/lib/x.nli"));
      ("lib/x.ml", Source.observe (root ^ "/lib/x.ml")) ]
  in
  (* the sources live under DIR/root here, so the sum would list them; keep them out by moving the tree *)
  let served = dir ^ "/served" in
  Sys.mkdir served 0o755;
  write (served ^ "/a.mjs") "a";
  write (served ^ "/sub/b.mjs") "b";
  let sum = S.sum_lines ~dir:served in
  Out_channel.with_open_bin (served ^ "/" ^ S.sum_name) (fun oc -> output_string oc sum);
  let tools = [ ("dune", "d1"); ("melc", "m1") ] and flags = [ "--name"; "app" ] in
  let t =
    { S.schema = 1; nl = "0.0"; compiler; target = "melange"; tools; runtime_digest = "rd"; entry = "../root/app.nl";
      root = "../root"; flags; inputs;
      source_digest = S.source_digest ~compiler ~flags ~tools ~runtime_digest:"rd" ~inputs;
      tree_digest = S.tree_digest ~sum }
  in
  write (served ^ "/" ^ S.stamp_name) (S.to_json t);
  (served, root, t)

let show = function
  | Ok _ -> "Ok"
  | Error S.No_stamp -> "No_stamp"
  | Error (S.Tree_modified p) -> "Tree_modified " ^ p
  | Error S.Compiler_changed -> "Compiler_changed"
  | Error (S.Stale p) -> "Stale " ^ p

let chk ?(c = "c1") d = match S.check ~dir:d ~compiler:c with Ok _ -> Ok () | Error e -> Error e
let showu r = show (Result.map (fun () -> ()) (Result.map_error Fun.id r))

let expect name r want = Run.eq ~show:(fun r -> showu r) r want |> ignore; ignore name

let read_file p = In_channel.with_open_bin p In_channel.input_all
let append p s = Out_channel.with_open_gen [ Open_append; Open_binary ] 0o644 p (fun oc -> output_string oc s)

(* a no-op source edit (a renamed local, not an appended comment): [a] occurs once in [p] *)
let rename_local p a b =
  let t = In_channel.with_open_bin p In_channel.input_all in
  match Str.search_forward (Str.regexp_string a) t 0 with
  | exception Not_found -> failwith (p ^ ": no " ^ a)
  | i ->
      (match Str.search_forward (Str.regexp_string a) t (i + 1) with
       | exception Not_found -> ()
       | _ -> failwith (p ^ ": " ^ a ^ " occurs twice"));
      Out_channel.with_open_bin p (fun oc -> output_string oc (String.sub t 0 i ^ b ^ String.sub t (i + String.length a) (String.length t - i - String.length a)))

let () =
  Run.register "build: stamp round-trip" (fun () ->
      let _, _, t = make () in
      let j = S.to_json t in
      assert (S.of_json j = Some t);
      assert (S.to_json t = j);
      assert (not (String.contains j '\n'));
      assert (not (String.contains j ' '));
      let keys = match Yojson.Safe.from_string j with `Assoc l -> List.map fst l | _ -> [] in
      assert (keys = List.sort compare keys));
  Run.register "build: fresh tree checks Ok" (fun () ->
      let d, _, t = make () in
      assert (S.check ~dir:d ~compiler:"c1" = Ok t));
  Run.register "build: modified file" (fun () ->
      let d, _, _ = make () in
      append (d ^ "/a.mjs") "x";
      expect "m" (chk d) (Error (S.Tree_modified "a.mjs")));
  Run.register "build: unlisted file" (fun () ->
      let d, _, _ = make () in
      write (d ^ "/extra.mjs") "e";
      expect "u" (chk d) (Error (S.Tree_modified "extra.mjs")));
  Run.register "build: missing stamp" (fun () ->
      let d, _, _ = make () in
      expect "n" (chk (d ^ "/sub")) (Error S.No_stamp);
      write (d ^ "/" ^ S.stamp_name) "{not json";
      expect "c" (chk d) (Error S.No_stamp));
  Run.register "build: compiler changed" (fun () ->
      let d, _, _ = make () in
      expect "cc" (chk ~c:"c2" d) (Error S.Compiler_changed));
  Run.register "build: stale input" (fun () ->
      let d, root, _ = make () in
      write (root ^ "/lib/x.nli") "changed";
      expect "s" (chk d) (Error (S.Stale "lib/x.nli"));
      Sys.remove (root ^ "/lib/x.nli");
      expect "d" (chk d) (Error (S.Stale "lib/x.nli"));
      let d, root, _ = make () in
      write (root ^ "/lib/x.ml") "now";
      expect "a" (chk d) (Error (S.Stale "lib/x.ml"));
      let d, root, _ = make () in
      write (root ^ "/lib/x.nli") "changed";
      write (root ^ "/app.nl") "changed";
      expect "short" (chk d) (Error (S.Stale "app.nl")));
  Run.register "build: order" (fun () ->
      let d, root, _ = make () in
      write (root ^ "/lib/x.nli") "changed";
      append (d ^ "/a.mjs") "x";
      expect "o" (chk d) (Error (S.Tree_modified "a.mjs")));
  Run.register "build: messages" (fun () ->
      let d = "/tmp/nl-build-abc123" in
      List.iter
        (fun (f, code) ->
          let dg = S.diag ~dir:d f in
          assert (dg.Nl.Diag.code = code);
          let m = dg.Nl.Diag.message in
          assert (String.length m <= 160);
          assert (not (String.contains m '\n'));
          assert (m.[String.length m - 1] <> '.');
          assert (dg.Nl.Diag.primary.span.file = d ^ "/nl-build.json");
          ignore (Nl.Codes.lookup code))
        [ (S.No_stamp, "build/no-stamp"); (S.Tree_modified "sub/b.mjs", "build/tree-modified");
          (S.Compiler_changed, "build/compiler-changed"); (S.Stale "lib/x.nli", "build/stale-tree") ];
      List.iter
        (fun c -> assert (let p, s, _ = Nl.Codes.lookup c in p = Nl.Codes.Build && s = Nl.Codes.Error))
        [ "build/bad-argument"; "build/not-a-tree"; "build/target-unsupported" ]);
  Run.register "build: sum verifies" (fun () ->
      if Sys.command "command -v sha256sum >/dev/null 2>&1" = 0 then begin
        let d, _, _ = make () in
        assert (Sys.command (Printf.sprintf "cd %s && sha256sum -c nl-build.sum >/dev/null 2>&1" (Filename.quote d)) = 0)
      end)

(* ---- tree assembly, page, swap ---- *)
module T = Nl.Tree

let fake_out () =
  let o = Testlib.temp_dir "nl-build-out" "" in
  write (o ^ "/bin/main.mjs") "import '../src/x.mjs'; import 'melange/caml.mjs';\n";
  write (o ^ "/src/x.mjs") "export const x = 1;\n";
  List.iter (fun p -> write (o ^ "/node_modules/" ^ p ^ "/a.mjs") ("// " ^ p ^ "\n")) [ "melange"; "melange.js"; "nl_rt.mel" ];
  o

let mk_stamp ~tree_digest =
  { S.schema = 1; nl = "0.0"; compiler = "c1"; target = "melange"; tools = []; runtime_digest = "rd";
    entry = "e.nl"; root = "."; flags = []; inputs = [];
    source_digest = S.source_digest ~compiler:"c1" ~flags:[] ~tools:[] ~runtime_digest:"rd" ~inputs:[]; tree_digest }

let args ?(mount = "./") ?(page = T.Default) ?assets ?(tracked = false) d =
  { T.serve_dir = d; mount; page; assets; tracked; name = "app"; project = None }

let fresh_dir () = Testlib.temp_dir "nl-build-serve" "" ^ "/site"
let r8_of o = String.sub (T.runtime_digest ~out:o) 0 8
let ok = function Ok x -> x | Error d -> failwith d.Nl.Diag.message
let code = function Error d -> d.Nl.Diag.code | Ok _ -> "ok"
let asm ?(s8 = "deadbeef") a o = T.assemble a ~out:o ~stamp:mk_stamp ~s8
let ls d = List.sort compare (Array.to_list (Sys.readdir d))
let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

let () =
  Run.register "build: layout" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm (args d) o);
      let r8 = r8_of o in
      assert (ls d = [ ".gitignore"; "b-deadbeef"; "importmap.json"; "index.html"; "nl-build.json"; "nl-build.sum"; "rt-" ^ r8 ]);
      assert (read_file (d ^ "/b-deadbeef/bin/main.mjs") = read_file (o ^ "/bin/main.mjs"));
      assert (Sys.file_exists (d ^ "/b-deadbeef/src/x.mjs"));
      assert (Sys.file_exists (d ^ "/rt-" ^ r8 ^ "/melange/a.mjs"));
      assert (Sys.file_exists (d ^ "/rt-" ^ r8 ^ "/nl_rt.mel/a.mjs")));
  Run.register "build: import map" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm (args d) o);
      let r8 = r8_of o in
      let keys_vals f =
        match Yojson.Safe.from_string (read_file f) with
        | `Assoc [ ("imports", `Assoc l) ] -> List.map (fun (k, v) -> (k, Yojson.Safe.Util.to_string v)) l
        | _ -> failwith "shape"
      in
      let kv = keys_vals (d ^ "/importmap.json") in
      assert (List.sort compare (List.map fst kv) = [ "melange.js/"; "melange/"; "nl_rt.mel/" ]);
      List.iter (fun (k, v) -> assert (v = "./rt-" ^ r8 ^ "/" ^ k)) kv;
      let d2 = fresh_dir () in
      ok (asm (args ~mount:"/app/" d2) o);
      List.iter (fun (_, v) -> assert (String.starts_with ~prefix:"/app/" v)) (keys_vals (d2 ^ "/importmap.json")));
  Run.register "build: page" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm (args d) o);
      let html = read_file (d ^ "/index.html") in
      assert (contains html "<script type=\"importmap\">");
      assert (contains html "src=\"./b-deadbeef/bin/main.mjs\"");
      assert (contains html "<div id=\"nl-app\"></div>" && contains html "<title>app</title>");
      let tdir = Testlib.temp_dir "nl-build-tpl" "" in
      write (tdir ^ "/one.html") "<html><head><!-- nl:head --></head><body>hi</body></html>";
      write (tdir ^ "/zero.html") "<html></html>";
      write (tdir ^ "/two.html") "<!-- nl:head --><!-- nl:head -->";
      let d3 = fresh_dir () in
      ok (asm (args ~page:(T.Template (tdir ^ "/one.html")) d3) o);
      let h = read_file (d3 ^ "/index.html") in
      assert (contains h "<head><script type=\"importmap\">" && contains h "</script></head><body>hi</body>");
      assert (not (contains h "nl:head"));
      List.iter
        (fun f -> let dd = fresh_dir () in
          assert (code (asm (args ~page:(T.Template (tdir ^ "/" ^ f)) dd) o) = "build/bad-argument");
          assert (not (Sys.file_exists dd)))
        [ "zero.html"; "two.html"; "missing.html" ]);
  Run.register "build: tracked" (fun () ->
      let o = fake_out () in
      let d = fresh_dir () in
      ok (asm (args ~tracked:true d) o);
      assert (not (Sys.file_exists (d ^ "/.gitignore")));
      let d = fresh_dir () in
      ok (asm (args d) o);
      assert (read_file (d ^ "/.gitignore") = "*\n"));
  Run.register "build: swap keeps one build" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm ~s8:"11111111" (args d) o);
      ok (asm ~s8:"22222222" (args d) o);
      assert (List.filter (fun n -> String.starts_with ~prefix:"b-" n) (ls d) = [ "b-22222222" ]);
      assert (not (Sys.file_exists (d ^ ".tmp")) && not (Sys.file_exists (d ^ ".old")));
      assert (code (T.validate_args (args d)) = "ok"));
  Run.register "build: not-a-tree" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      write (d ^ "/user.txt") "mine";
      assert (code (asm (args d) o) = "build/not-a-tree");
      assert (ls d = [ "user.txt" ] && read_file (d ^ "/user.txt") = "mine");
      assert (not (Sys.file_exists (d ^ ".tmp")));
      (* an empty existing dir is fine *)
      let e = fresh_dir () in
      Sys.mkdir e 0o755;
      ok (asm (args e) o));
  Run.register "build: symlink dir" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      Sys.mkdir (Filename.dirname d ^ "/real") 0o755;
      Unix.symlink (Filename.dirname d ^ "/real") d;
      assert (code (asm (args d) o) = "build/bad-argument");
      (* a symlink inside out *)
      let o2 = fake_out () and d2 = fresh_dir () in
      Unix.symlink "/etc/hostname" (o2 ^ "/src/link.mjs");
      assert (code (asm (args d2) o2) = "build/bad-argument");
      assert (not (Sys.file_exists d2) && not (Sys.file_exists (d2 ^ ".tmp"))));
  Run.register "build: assets" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      let a = Testlib.temp_dir "nl-build-assets" "" in
      write (a ^ "/style.css") "body{}";
      write (a ^ "/img/i.svg") "<svg/>";
      ok (asm (args ~assets:a d) o);
      assert (read_file (d ^ "/assets/style.css") = "body{}" && Sys.file_exists (d ^ "/assets/img/i.svg"));
      let d2 = fresh_dir () in
      write (d2 ^ "/assets/x") "x";
      assert (code (T.validate_args (args ~assets:(d2 ^ "/assets") d2)) = "build/bad-argument");
      assert (code (T.validate_args (args ~mount:"new/" d2)) = "build/bad-argument"));
  Run.register "build: fresh after assemble" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm (args d) o);
      assert (S.check ~dir:d ~compiler:"c1" = Ok (mk_stamp ~tree_digest:(S.tree_digest ~sum:(read_file (d ^ "/" ^ S.sum_name))))))

let () =
  Run.register "build: failed assemble keeps old tree" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm ~s8:"11111111" (args d) o);
      let snap () = (ls d, S.sum_lines ~dir:d, read_file (d ^ "/" ^ S.stamp_name)) in
      let before = snap () in
      let o2 = fake_out () in
      Unix.symlink "/etc/hostname" (o2 ^ "/src/link.mjs");
      assert (code (asm ~s8:"22222222" (args d) o2) = "build/bad-argument");
      assert (snap () = before);
      assert (not (Sys.file_exists (d ^ ".tmp")) && not (Sys.file_exists (d ^ ".old")));
      (* a symlinked file inside a package: refused, the tree stays *)
      let o3 = fake_out () in
      write (o3 ^ "/src/y.mjs") "y";
      Unix.symlink "/etc/hostname" (o3 ^ "/node_modules/melange/l.mjs");
      assert (code (asm ~s8:"33333333" (args d) o3) = "build/bad-argument");
      assert (snap () = before));
  Run.register "build: trailing slash dir" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm ~s8:"11111111" (args (d ^ "/")) o);
      ok (asm ~s8:"22222222" (args (d ^ "//")) o);
      assert (List.filter (fun n -> String.starts_with ~prefix:"b-" n) (ls d) = [ "b-22222222" ]);
      assert (not (Sys.file_exists (d ^ "/.tmp")) && not (Sys.file_exists (d ^ ".tmp")));
      assert (S.check ~dir:d ~compiler:"c1" <> Error S.No_stamp);
      Sys.mkdir (Filename.dirname d ^ "/real") 0o755;
      let l = Filename.dirname d ^ "/lnk" in
      Unix.symlink (Filename.dirname d ^ "/real") l;
      assert (code (asm (args (l ^ "/")) o) = "build/bad-argument");
      assert (code (T.validate_args (args "/")) = "build/bad-argument"));
  Run.register "build: symlinked package dir" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      let real = Testlib.temp_dir "nl-build-pkg" "" in
      write (real ^ "/a.mjs") "a";
      Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote (o ^ "/node_modules/melange"))) |> ignore;
      Unix.symlink real (o ^ "/node_modules/melange");
      assert (code (asm (args d) o) = "build/bad-argument");
      assert (not (Sys.file_exists d));
      let a = Testlib.temp_dir "nl-build-assets" "" and r = Testlib.temp_dir "nl-build-r" "" in
      Unix.symlink r (a ^ "/sub");
      assert (code (asm (args ~assets:a d) (fake_out ())) = "build/bad-argument");
      assert (code (T.validate_args (args ~mount:"/a\"b/" d)) = "build/bad-argument"))

(* ---- orchestration, CLI, traced siblings ---- *)
module B = Nl.Build

let exe () = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe"

(* [nl ARGS] run in [dir]: exit code and the combined output *)
let nl_in dir args =
  let log = Testlib.temp_file "nl-build-log" ".txt" in
  let cmd = Filename.quote_command (exe ()) args ~stdout:log ~stderr:log in
  let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote dir) cmd) in
  (code, read_file log)

let tool_missing () =
  List.find_opt (fun t -> Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" t) <> 0) [ "melc"; "node" ]

let with_mel name f =
  match tool_missing () with Some t -> Printf.printf "SKIP mel: %s: %s not on PATH\n" name t | None -> f ()

let rec files_rel d rel =
  let full = if rel = "" then d else Filename.concat d rel in
  if Sys.is_directory full then
    List.concat_map (fun n -> files_rel d (if rel = "" then n else rel ^ "/" ^ n)) (List.sort compare (Array.to_list (Sys.readdir full)))
  else [ rel ]

(* every file of a tree with its bytes *)
let snapshot d = List.map (fun r -> (r, read_file (Filename.concat d r))) (files_rel d "")

(* a work dir holding a copy of the ui page program as main.nl *)
let ui_work () =
  let w = Testlib.temp_dir "nl-build-ui" "" in
  write (w ^ "/main.nl") (read_file (Filename.concat (Run.repo_root ()) "nl/tests/unit/build-ui/main.nl"));
  w

let build_ok w =
  let c, out = nl_in w [ "build"; "--format"; "text"; "main.nl"; "--serve-dir"; "www" ] in
  if c <> 0 then failwith ("nl build failed:\n" ^ out)

let b_dir d = match List.filter (fun n -> String.starts_with ~prefix:"b-" n) (ls d) with [ b ] -> b | l -> failwith ("b- dirs: " ^ String.concat "," l)
let stamp_of d = match S.of_json (read_file (d ^ "/" ^ S.stamp_name)) with Some t -> t | None -> failwith "stamp"

(* the bare-specifier prefixes of every import statement in the .mjs files under [d] *)
let bare_prefixes d =
  let prefixes = Hashtbl.create 7 in
  List.iter
    (fun r ->
      if Filename.check_suffix r ".mjs" then begin
        let s = read_file (Filename.concat d r) in
        let key = "from \"" in
        let kl = String.length key and n = String.length s in
        let i = ref 0 in
        while !i + kl <= n do
          if String.sub s !i kl = key then begin
            let j = !i + kl in
            (match String.index_from_opt s j '"' with
            | Some e ->
                let spec = String.sub s j (e - j) in
                if Filename.check_suffix spec ".mjs" && e + 1 < n && s.[e + 1] = ';' && spec.[0] <> '.' && spec.[0] <> '/' then (
                  match String.index_opt spec '/' with
                  | Some k -> Hashtbl.replace prefixes (String.sub spec 0 (k + 1)) ()
                  | None -> failwith ("bare specifier without a path: " ^ spec))
            | None -> ());
            i := j
          end
          else incr i
        done
      end)
    (files_rel d "");
  List.sort compare (Hashtbl.fold (fun k () a -> k :: a) prefixes [])

let () =
  Run.register "build: relative paths" (fun () ->
      let eq a b = Run.eq ~show:Fun.id a b in
      eq (B.relative ~from:"/a/b" "/a/b/c.nl") "c.nl";
      eq (B.relative ~from:"/a/b" "/a/x/y.nli") "../x/y.nli";
      eq (B.relative ~from:"/a/b/www" "/a/b") "..";
      eq (B.relative ~from:"/a/b" "/a/b") ".";
      eq (B.relative ~from:"/" "/a") "a");
  Run.register "build: schema other than 1 is no stamp" (fun () ->
      let d, _, t = make () in
      let j = S.to_json { t with S.schema = 2 } in
      assert (S.of_json j = None);
      write (d ^ "/" ^ S.stamp_name) j;
      expect "s" (chk d) (Error S.No_stamp));
  Run.register "build: messages clip long paths" (fun () ->
      let long = "/" ^ String.concat "/" (List.init 40 (fun i -> Printf.sprintf "dir%02d" i)) in
      let long = String.sub long 0 200 in
      let ip = String.sub long 1 199 ^ "x" in
      List.iter
        (fun (f, tail) ->
          let m = (S.diag ~dir:long f).Nl.Diag.message in
          if String.length m > 160 then failwith (Printf.sprintf "%d bytes: %s" (String.length m) m);
          if not (String.ends_with ~suffix:tail m) then failwith (Printf.sprintf "no remedy: %s" m))
        [ (S.No_stamp, "`"); (S.Tree_modified ip, "written only by `nl build`"); (S.Compiler_changed, "run `nl build` again"); (S.Stale ip, "run `nl build` again") ]);
  Run.register "build: sibling probe is traced" (fun () ->
      let d = Testlib.temp_dir "nl-build-sib" "" in
      write (d ^ "/x.nli") "(val a : int)\n";
      write (d ^ "/app.nl") "(import X (ocaml \"x.nli\"))\n(fn f () : int X.a)\n";
      let file = d ^ "/app.nl" in
      let opts = { (Nl.Driver.default_opts ()) with refine = false } in
      let r, trace =
        Source.tracing (fun () ->
            let a, _ = Nl.Driver.check_and_emit_opts opts ~file (Nl.Driver.read_bytes file) in
            match a.tast with
            | Some f -> Nl.Tools.sibling_sources ~file ~own:"app" f.imports
            | None -> failwith "no tast")
      in
      (match r with Ok [] -> () | _ -> failwith "siblings");
      let obs p = List.assoc_opt (Source.trace_path (d ^ "/" ^ p)) trace in
      assert (obs "x.ml" = Some Source.Absent);
      assert (obs "x.mli" = Some Source.Absent);
      assert (match obs "x.nli" with Some (Source.File _) -> true | _ -> false));
  Run.register "build: project dir refusals" (fun () ->
      let w = Testlib.temp_dir "nl-build-pdir" "" in
      write (w ^ "/app.nl") "(fn f () : int 1)\n";
      write (w ^ "/own/keep.txt") "mine";
      write (w ^ "/proj/dune-project") "(lang dune 3.0)\n";
      write (w ^ "/proj/src/precious.ml") "let x = 1\n";
      write (w ^ "/p2/" ^ T.project_marker) T.project_marker_text;
      write (w ^ "/p2/css/x.css") "x";
      let run args = nl_in w ([ "build"; "--format"; "text"; "app.nl"; "--serve-dir"; "www" ] @ args) in
      let refused args what =
        let c, out = run args in
        if c <> 1 || not (contains out "build/bad-argument") || not (contains out what) then
          failwith (Printf.sprintf "%s: exit %d: %s" (String.concat " " args) c out)
      in
      refused [ "--project"; "www/p" ] "overlaps the serve dir";
      refused [ "--project"; "." ] "overlaps the serve dir";
      refused [ "--project"; "own" ] "was not written by `nl build`";
      (* a user's own dune project: refused, not wiped *)
      refused [ "--project"; "proj" ] "`proj` exists and was not written by `nl build`; name an empty project directory";
      refused [ "--project"; "p2"; "--assets"; "p2/css" ] "inside the serve or project dir";
      assert (read_file (w ^ "/own/keep.txt") = "mine");
      assert (read_file (w ^ "/proj/src/precious.ml") = "let x = 1\n");
      assert (read_file (w ^ "/proj/dune-project") = "(lang dune 3.0)\n");
      assert (not (Sys.file_exists (w ^ "/www")));
      (* the ocaml target, and a melange file without main: refused before any write *)
      let c, out = run [ "--target"; "ocaml" ] in
      assert (c = 1 && contains out "build/target-unsupported");
      let c, out = run [] in
      if c <> 1 || not (contains out "defines no melange main; a served tree needs (fn main ((env : Ui.env))") then failwith out;
      assert (not (Sys.file_exists (w ^ "/www")) && not (Sys.file_exists (w ^ "/www.build"))));
  Run.register "build: --check refuses every build flag" (fun () ->
      let w = Testlib.temp_dir "nl-build-chk" "" in
      List.iter
        (fun args ->
          let c, out = nl_in w ([ "build"; "--check"; "www" ] @ args) in
          if c <> 2 then failwith (Printf.sprintf "%s: exit %d: %s" (String.concat " " args) c out))
        [ [ "--target"; "ocaml" ]; [ "--target"; "melange" ]; [ "--runtime-checks" ]; [ "--no-refine" ]; [ "--no-cache" ];
          [ "--budget"; "3" ]; [ "--deny-assume" ]; [ "--deny-unsafe" ]; [ "--strict" ]; [ "--tracked" ]; [ "--name"; "x" ];
          [ "--mount"; "/a/" ]; [ "--page"; "p.html" ]; [ "--assets"; "a" ]; [ "--project"; "p" ]; [ "--serve-dir"; "e" ];
          [ "app.nl" ] ];
      let c, out = nl_in w [ "build"; "--check"; "www"; "--format"; "text"; "--deterministic"; "--max-diagnostics"; "5" ] in
      if c <> 1 || not (contains out "build/no-stamp") then failwith out);
  Run.register "build: a tool that cannot run is refused before any write" (fun () ->
      let w = Testlib.temp_dir "nl-build-tool" "" in
      write (w ^ "/app.nl") "(fn main ((_ : Ui.env)) : unit ())\n";
      Sys.mkdir (w ^ "/pbin") 0o755;
      let link t = Sys.command (Printf.sprintf "p=$(command -v %s) && ln -s \"$p\" %s" t (Filename.quote (w ^ "/pbin/" ^ t))) = 0 in
      if link "ocamlformat" && link "dune" then begin
        let log = w ^ "/log" in
        let cmd =
          Printf.sprintf "cd %s && PATH=%s %s > %s 2>&1" (Filename.quote w) (Filename.quote (w ^ "/pbin"))
            (Filename.quote_command (exe ()) [ "build"; "--format"; "text"; "--no-refine"; "app.nl"; "--serve-dir"; "www" ])
            (Filename.quote log)
        in
        let c = Sys.command cmd in
        let out = read_file log in
        if c <> 1 || not (contains out "`melc --version` could not run; install Melange or fix PATH") then failwith out;
        assert (not (Sys.file_exists (w ^ "/www")) && not (Sys.file_exists (w ^ "/www.build")))
      end);
  Run.register "build: a sibling that appears later makes the tree stale" (fun () ->
      let d = Testlib.temp_dir "nl-build-sib2" "" in
      write (d ^ "/src/x.nli") "(val a : int)\n";
      write (d ^ "/src/app.nl") "(import X (ocaml \"x.nli\"))\n(fn f () : int X.a)\n";
      let file = d ^ "/src/app.nl" in
      let opts = { (Nl.Driver.default_opts ()) with refine = false } in
      let _, trace =
        Source.tracing (fun () ->
            let a, _ = Nl.Driver.check_and_emit_opts opts ~file (Nl.Driver.read_bytes file) in
            match a.tast with Some f -> ignore (Nl.Tools.sibling_sources ~file ~own:"app" f.imports) | None -> failwith "no tast")
      in
      let root = T.norm (d ^ "/src") and served = d ^ "/www" in
      write (served ^ "/index.html") "x";
      let sum = S.sum_lines ~dir:served in
      write (served ^ "/" ^ S.sum_name) sum;
      let inputs = List.sort compare (List.map (fun (p, o) -> (B.relative ~from:root (T.norm p), o)) trace) in
      let t =
        { S.schema = 1; nl = "0.0"; compiler = "c1"; target = "melange"; tools = []; runtime_digest = "rd"; entry = "../src/app.nl";
          root = B.relative ~from:(T.norm served) root; flags = []; inputs;
          source_digest = S.source_digest ~compiler:"c1" ~flags:[] ~tools:[] ~runtime_digest:"rd" ~inputs; tree_digest = S.tree_digest ~sum }
      in
      write (served ^ "/" ^ S.stamp_name) (S.to_json t);
      expect "fresh" (chk served) (Ok ());
      write (d ^ "/src/x.ml") "let a = 1\n";
      expect "stale" (chk served) (Error (S.Stale "x.ml")));
  Run.register "build: full build" (fun () ->
      with_mel "full build" (fun () ->
          let w = ui_work () in
          build_ok w;
          let d = w ^ "/www" in
          let t = stamp_of d in
          let s8 = String.sub t.source_digest 0 8 and r8 = String.sub t.runtime_digest 0 8 in
          Run.eq ~show:(String.concat ",") (ls d)
            [ ".gitignore"; "b-" ^ s8; "importmap.json"; "index.html"; "nl-build.json"; "nl-build.sum"; "rt-" ^ r8 ];
          assert (Sys.file_exists (Printf.sprintf "%s/b-%s/bin/main.mjs" d s8));
          assert (Sys.is_directory (Printf.sprintf "%s/b-%s/src" d s8));
          assert (read_file (d ^ "/.gitignore") = "*\n");
          assert (read_file (w ^ "/www.build/" ^ T.project_marker) = T.project_marker_text);
          (* every package dune emitted is copied and mapped *)
          let nm = ls (w ^ "/www.build/_build/default/bin/out/node_modules") in
          Run.eq ~show:(String.concat ",") (ls (d ^ "/rt-" ^ r8)) nm;
          List.iter (fun p -> assert (List.mem p nm)) [ "melange"; "melange.js"; "nl_rt.mel" ];
          assert (read_file (w ^ "/www.build/.gitignore") = "*\n");
          Run.eq ~show:Fun.id t.entry "../main.nl";
          Run.eq ~show:Fun.id t.root "..";
          assert (List.mem_assoc "main.nl" t.inputs);
          assert (List.for_all (fun (p, _) -> Filename.is_relative p) t.inputs);
          let keys =
            match Yojson.Safe.from_string (read_file (d ^ "/importmap.json")) with
            | `Assoc [ ("imports", `Assoc kv) ] -> List.map fst kv
            | _ -> failwith "importmap.json shape"
          in
          Run.eq ~show:(String.concat ",") (List.sort compare keys) (List.sort compare (List.map (fun p -> p ^ "/") nm));
          let used = bare_prefixes (d ^ "/b-" ^ s8) in
          if used = [] then failwith "no bare specifiers found: the scan is broken";
          List.iter (fun k -> if not (List.mem k keys) then failwith ("import map lacks " ^ k)) used;
          (match S.check ~dir:d ~compiler:t.compiler with Ok _ -> () | Error f -> failwith (show (Error f)));
          let c, out = nl_in w [ "build"; "--format"; "text"; "--check"; "www" ] in
          if c <> 0 then failwith ("--check: " ^ out)));
  Run.register "build: deterministic" (fun () ->
      with_mel "deterministic" (fun () ->
          let w = ui_work () in
          build_ok w;
          let before = snapshot (w ^ "/www") in
          build_ok w;
          let after = snapshot (w ^ "/www") in
          Run.eq ~show:(fun l -> String.concat "," (List.map fst l)) (List.map (fun (r, _) -> (r, "")) after)
            (List.map (fun (r, _) -> (r, "")) before);
          List.iter2 (fun (r, a) (_, b) -> if a <> b then failwith ("differs: " ^ r)) before after));
  Run.register "build: source edit" (fun () ->
      with_mel "source edit" (fun () ->
          let w = ui_work () in
          build_ok w;
          let d = w ^ "/www" in
          let b1 = b_dir d and s1 = (stamp_of d).source_digest in
          rename_local (w ^ "/main.nl") "(let ((t (+ (. w ticks) 1))) (tuple {w with ticks t running (< t 3)} []))"
            "(let ((t2 (+ (. w ticks) 1))) (tuple {w with ticks t2 running (< t2 3)} []))";
          let c, out = nl_in w [ "build"; "--format"; "text"; "--check"; "www" ] in
          assert (c = 1 && contains out "build/stale-tree" && contains out "main.nl");
          build_ok w;
          let b2 = b_dir d in
          assert (b1 <> b2 && (stamp_of d).source_digest <> s1);
          assert (not (Sys.file_exists (d ^ "/" ^ b1)))));
  Run.register "build: failed build keeps the tree" (fun () ->
      with_mel "failed build keeps the tree" (fun () ->
          let w = ui_work () in
          build_ok w;
          let before = snapshot (w ^ "/www") in
          write (w ^ "/x.nli") "(val a : int)\n";
          write (w ^ "/x.ml") "let a = 1\n\nlet b = (1 +\n";
          write (w ^ "/main.nl") ("(import X (ocaml \"x.nli\"))\n" ^ read_file (w ^ "/main.nl"));
          let c, out = nl_in w [ "build"; "--format"; "text"; "main.nl"; "--serve-dir"; "www" ] in
          if c <> 1 || not (contains out "emit/ocaml-error") then failwith (Printf.sprintf "exit %d: %s" c out);
          assert (snapshot (w ^ "/www") = before);
          assert (not (Sys.file_exists (w ^ "/www.tmp")))))

let () =
  Run.register "build: symlinked FILE" (fun () ->
      with_mel "symlinked FILE" (fun () ->
          let w = Testlib.temp_dir "nl-build-link" "" in
          write (w ^ "/real/main.nl") (read_file (Filename.concat (Run.repo_root ()) "nl/tests/unit/build-ui/main.nl"));
          Unix.symlink "real/main.nl" (w ^ "/main.nl");
          build_ok w;
          let t = stamp_of (w ^ "/www") in
          Run.eq ~show:Fun.id t.root "../real";
          Run.eq ~show:Fun.id t.entry "../real/main.nl";
          assert (List.mem_assoc "main.nl" t.inputs);
          let c, out = nl_in w [ "build"; "--format"; "text"; "--check"; "www" ] in
          if c <> 0 then failwith ("--check: " ^ out)))

(* ---- `nl test` refuses a stale known tree ---- *)

(* a served tree SERVED (one file, its sum, a stamp) whose inputs are [inputs], relative to ROOT *)
let stamp_tree ?(compiler = Nl.Compiler_id.id ()) ?(entry = "e.nl") ~served ~root inputs =
  write (served ^ "/index.html") "x";
  let sum = S.sum_lines ~dir:served in
  write (served ^ "/" ^ S.sum_name) sum;
  let inputs = List.map (fun p -> (p, Source.observe (root ^ "/" ^ p))) inputs in
  write (served ^ "/" ^ S.stamp_name)
    (S.to_json
       { S.schema = 1; nl = "0.0"; compiler; target = "melange"; tools = []; runtime_digest = "rd"; entry;
         root = B.relative ~from:(T.norm served) (T.norm root); flags = []; inputs;
         source_digest = S.source_digest ~compiler ~flags:[] ~tools:[] ~runtime_digest:"rd" ~inputs;
         tree_digest = S.tree_digest ~sum })

(* the compiler id of the nl binary the CLI tests run (Compiler_id.id is this test binary's) *)
let main_id () =
  let sha = Nl.Compiler_id.sha in
  sha (String.concat Nl.Compiler_id.sep [ "nl"; "0.0"; Lazy.force Nl.Compiler_id.prelude_digest; sha (read_file (exe ())) ])

let in_dir d f =
  let here = Sys.getcwd () in
  Sys.chdir d;
  Fun.protect ~finally:(fun () -> Sys.chdir here) f

let code_of = function Some (d : Nl.Diag.t) -> d.code | None -> "none"

let () =
  Run.register "build: discover" (fun () ->
      let w = Testlib.temp_dir "nl-build-disc" "" in
      write (w ^ "/app.nl") "(fn f () : int 1)\n";
      write (w ^ "/other.nl") "(fn g () : int 1)\n";
      stamp_tree ~served:(w ^ "/x") ~root:w [ "app.nl" ];
      stamp_tree ~served:(w ^ "/y") ~root:w [ "other.nl" ];
      stamp_tree ~served:(w ^ "/x/z") ~root:w [ "app.nl" ];
      write (w ^ "/bad/" ^ S.stamp_name) "{not json";
      Unix.symlink "x" (w ^ "/l");
      stamp_tree ~served:w ~root:w [ "app.nl" ];
      let show = String.concat "," in
      Run.eq ~show (B.discover ~cwd:w ~file:(w ^ "/app.nl")) [ "."; "x" ];
      Run.eq ~show (B.discover ~cwd:w ~file:(w ^ "/other.nl")) [ "y" ];
      Run.eq ~show (B.discover ~cwd:w ~file:(w ^ "/missing.nl")) []);
  Run.register "build: inputs, not entry" (fun () ->
      let w = Testlib.temp_dir "nl-build-inputs" "" in
      write (w ^ "/page.nl") "(fn main () : unit ())\n";
      write (w ^ "/lib.nl") "(fn f () : int 1)\n";
      write (w ^ "/other.nl") "(fn g () : int 1)\n";
      stamp_tree ~entry:"../page.nl" ~served:(w ^ "/www") ~root:w [ "lib.nl"; "page.nl" ];
      in_dir w (fun () ->
          let g ?(serve_dirs = []) ?(serve_check = true) file = code_of (B.guard ~serve_dirs ~serve_check ~file) in
          Run.eq ~show:(String.concat ",") (B.discover ~cwd:"." ~file:"lib.nl") [ "www" ];
          Run.eq ~show:Fun.id (g "lib.nl") "none";
          rename_local "lib.nl" "(fn f () : int 1)" "(fn f () : int (let ((one 1)) one))";
          Run.eq ~show:Fun.id (g "lib.nl") "build/stale-tree";
          Run.eq ~show:Fun.id (g "page.nl") "build/stale-tree";
          Run.eq ~show:Fun.id (g ~serve_check:false "lib.nl") "none";
          (* a tree that does not list FILE is ignored; one named explicitly is checked whatever it lists *)
          Run.eq ~show:Fun.id (g "other.nl") "none";
          Run.eq ~show:Fun.id (g ~serve_dirs:[ "www" ] "other.nl") "build/stale-tree";
          Run.eq ~show:Fun.id (g ~serve_dirs:[ "nowhere" ] "other.nl") "build/no-stamp";
          Run.eq ~show:Fun.id (g ~serve_dirs:[ "nowhere" ] ~serve_check:false "other.nl") "none"));
  Run.register "build: guard refuses" (fun () ->
      let w = Testlib.temp_dir "nl-build-guard" "" in
      write (w ^ "/app.nl") "(fn double ((n : int)) : int (* n 2))\n\n(test \"double of two\" (= (double 2) 4))\n";
      stamp_tree ~compiler:(main_id ()) ~served:(w ^ "/t") ~root:w [ "app.nl" ];
      rename_local (w ^ "/app.nl") "((n : int)) : int (* n 2)" "((m : int)) : int (* m 2)";
      let c, out = nl_in w [ "test"; "--format"; "text"; "--deterministic"; "app.nl" ] in
      if c <> 1 || not (contains out "build/stale-tree") || not (contains out "app.nl") || contains out "double of two" then
        failwith (Printf.sprintf "guard: exit %d: %s" c out);
      let c, out = nl_in w [ "test"; "--format"; "text"; "--deterministic"; "--no-serve-check"; "app.nl" ] in
      if c <> 0 || not (contains out "double of two") then failwith (Printf.sprintf "no-serve-check: exit %d: %s" c out);
      (* the stamp is over the source bytes, not its forms: a whitespace-only edit is stale too *)
      stamp_tree ~compiler:(main_id ()) ~served:(w ^ "/t") ~root:w [ "app.nl" ];
      append (w ^ "/app.nl") "\n";
      let c, out = nl_in w [ "test"; "--format"; "text"; "--deterministic"; "app.nl" ] in
      if c <> 1 || not (contains out "build/stale-tree") then failwith (Printf.sprintf "whitespace edit: exit %d: %s" c out))

(* ---- swap leftovers, page and asset placement, package copies, symlinks ---- *)
let () =
  Run.register "build: swap leftovers" (fun () ->
      let o = fake_out () in
      (* nl's own leftovers (empty, or holding a stamp) are removed *)
      let d = fresh_dir () in
      write (d ^ ".old/nl-build.json") "{}";
      write (d ^ ".old/x.mjs") "x";
      Sys.mkdir (d ^ ".tmp") 0o755;
      ok (asm (args d) o);
      assert (not (Sys.file_exists (d ^ ".old")) && not (Sys.file_exists (d ^ ".tmp")));
      (* a user's own .old / .tmp: refused before any write, untouched *)
      List.iter
        (fun suffix ->
          let d = fresh_dir () in
          write (d ^ suffix ^ "/backup.txt") "precious";
          let r = asm (args d) o in
          assert (code r = "build/not-a-tree");
          (match r with
          | Error dg -> assert (contains dg.Nl.Diag.message "was not written by `nl build`; remove it or name another serve dir")
          | Ok () -> ());
          assert (read_file (d ^ suffix ^ "/backup.txt") = "precious");
          assert (not (Sys.file_exists d)))
        [ ".old"; ".tmp" ];
      let d = fresh_dir () in
      assert (code (T.validate_args { (args d) with project = Some (d ^ ".tmp") }) = "build/bad-argument");
      assert (code (T.validate_args { (args d) with project = Some (d ^ ".old/") }) = "build/bad-argument"));
  Run.register "build: page and assets placement" (fun () ->
      let d = fresh_dir () in
      write (d ^ "/shell.html") "<!-- nl:head -->";
      write (d ^ ".build/" ^ T.project_marker) T.project_marker_text;
      write (d ^ ".build/shell.html") "<!-- nl:head -->";
      List.iter
        (fun t -> assert (code (T.validate_args (args ~page:(T.Template t) d)) = "build/bad-argument"))
        [ d ^ "/shell.html"; d ^ ".build/shell.html" ];
      (* assets holding DIR or PDIR *)
      let parent = Filename.dirname d in
      assert (code (T.validate_args (args ~assets:parent d)) = "build/bad-argument");
      let p2 = Testlib.temp_dir "nl-build-p2" "" in
      let d2 = p2 ^ "/www" in
      assert (code (T.validate_args { (args ~assets:p2 (Testlib.temp_dir "nl-build-s" "" ^ "/site")) with project = Some d2 })
              = "build/bad-argument"));
  Run.register "build: every package is copied and mapped" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      write (o ^ "/node_modules/melange-json/j.mjs") "export const j = 1;\n";
      ok (asm (args d) o);
      let r8 = r8_of o in
      assert (Sys.file_exists (d ^ "/rt-" ^ r8 ^ "/melange-json/j.mjs"));
      assert (contains (read_file (d ^ "/importmap.json")) ("\"melange-json/\":\"./rt-" ^ r8 ^ "/melange-json/\""));
      assert (contains (read_file (d ^ "/index.html")) "\"melange-json/\"");
      (* the runtime digest covers it *)
      let o2 = fake_out () in
      assert (r8_of o2 <> r8));
  Run.register "build: a symlink in the tree is reported, not followed" (fun () ->
      let o = fake_out () and d = fresh_dir () in
      ok (asm (args d) o);
      Unix.symlink "." (d ^ "/self");
      Run.eq ~show (S.check ~dir:d ~compiler:"c1") (Error (S.Tree_modified "self"));
      assert (not (contains (S.sum_lines ~dir:d) "self/")));
  Run.register "build: a hand-edited stamp is tree-modified" (fun () ->
      let d, root, t = make () in
      write (root ^ "/app.nl") "(edited)";
      let t' = { t with S.inputs = List.map (fun (p, o) -> if p = "app.nl" then (p, Source.observe (root ^ "/app.nl")) else (p, o)) t.inputs } in
      write (d ^ "/" ^ S.stamp_name) (S.to_json t');
      expect "edited" (chk d) (Error (S.Tree_modified S.stamp_name)));
  Run.register "build: check prints fresh" (fun () ->
      with_mel "check prints fresh" (fun () ->
          let w = ui_work () in
          build_ok w;
          let t = stamp_of (w ^ "/www") in
          let c, out = nl_in w [ "build"; "--format"; "text"; "--check"; "www" ] in
          Run.eq ~show:Fun.id out (Printf.sprintf "`www`: fresh (stamp %s)\n" (String.sub t.source_digest 0 8));
          assert (c = 0)));
  Run.register "build: a required melange library is mapped" (fun () ->
      with_mel "a required melange library is mapped" (fun () ->
          if Sys.command "ocamlfind list 2>/dev/null | grep -q '^melange-json '" <> 0 then
            print_endline "SKIP mel: melange-json not installed (the full build checks keys = node_modules)"
          else begin
            let w = Testlib.temp_dir "nl-build-json" "" in
            write (w ^ "/j.nli") "(val n : int)\n";
            write (w ^ "/j.ml") "let n = String.length (Melange_json.to_string (Melange_json.To_json.int 3))\n";
            write (w ^ "/main.nl")
              "(require melange-json)\n(import J (ocaml \"j.nli\"))\n(fn main ((_ : Ui.env)) : unit (if (= J.n 1) () ()))\n";
            build_ok w;
            let d = w ^ "/www" in
            let t = stamp_of d in
            let keys =
              match Yojson.Safe.from_string (read_file (d ^ "/importmap.json")) with
              | `Assoc [ ("imports", `Assoc kv) ] -> List.map fst kv
              | _ -> failwith "importmap.json shape"
            in
            assert (List.mem "melange-json/" keys);
            let used = bare_prefixes (d ^ "/b-" ^ String.sub t.source_digest 0 8) in
            assert (List.mem "melange-json/" used);
            List.iter (fun k -> if not (List.mem k keys) then failwith ("import map lacks " ^ k)) used;
            let c, out = nl_in w [ "build"; "--format"; "text"; "--check"; "www" ] in
            if c <> 0 then failwith out
          end))
