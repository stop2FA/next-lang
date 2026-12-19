(* nl build --native. The runtime-id guard both ways against fake findlib directories made in a temp
   dir (an installed nl_rt is never touched or relied on), the id's recomputation from nl/rt, the CLI's
   refusals before any write, and a build that goes through (OCAMLPATH at this checkout's install tree, as the e2e
   harness sets it). The end-to-end run of the printed executable is the e2e case build-native. *)

module N = Nl.Native

let write p s =
  let rec mk d = if not (Sys.file_exists d) then (mk (Filename.dirname d); Sys.mkdir d 0o755) in
  mk (Filename.dirname p);
  Out_channel.with_open_bin p (fun oc -> output_string oc s)

let read p = In_channel.with_open_bin p In_channel.input_all
let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false

(* a fake findlib directory: [lib]/nl_rt/META, and [lib]/nl_rt/runtime-id when [id] is given *)
let fake ?id () =
  let lib = Testlib.temp_dir "nl-fake-findlib" "" in
  write (Filename.concat lib "nl_rt/META") "description = \"fake\"\n";
  Option.iter (fun i -> write (Filename.concat lib "nl_rt/runtime-id") i) id;
  lib

let show = function
  | N.Matches d -> "Matches " ^ d
  | Differs { dir; installed } -> Printf.sprintf "Differs %s %s" dir (Option.value installed ~default:"-")
  | Absent l -> "Absent " ^ String.concat ":" l

let exe () = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe"
let install_lib () = Filename.concat (Run.repo_root ()) "nl/_build/install/default/lib"

(* [nl ARGS] in [dir] with OCAMLPATH=[ocamlpath] and no dune variables of an enclosing build: exit code and output *)
let nl_in ~ocamlpath dir args =
  let log = Testlib.temp_file "nl-native-log" ".txt" in
  let cmd = Filename.quote_command (exe ()) args ~stdout:log ~stderr:log in
  let code =
    Sys.command
      (Printf.sprintf "cd %s && env -u INSIDE_DUNE -u DUNE_ROOT -u DUNE_BUILD_DIR -u DUNE_SOURCEROOT OCAMLPATH=%s %s" (Filename.quote dir)
         (Filename.quote ocamlpath) cmd)
  in
  (code, read log)

let hello = "(fn main ((env : Eio.env)) : unit (Eio.Flow.copy_string \"hello\\n\" (Eio.Stdenv.stdout env)))\n"

let init () =
  Run.register "build-native: the verdict matches, differs, lacks an id, or finds no nl_rt" (fun () ->
    let expected = Nl.Rt_id.digest in
    let good = fake ~id:expected () and bad = fake ~id:"0123456789abcdef" () and old = fake () in
    let none = Testlib.temp_dir "nl-fake-empty" "" in
    Run.eq ~show (N.verdict ~expected [ good ]) (N.Matches good);
    Run.eq ~show (N.verdict ~expected [ bad ]) (N.Differs { dir = bad; installed = Some "0123456789abcdef" });
    Run.eq ~show (N.verdict ~expected [ old ]) (N.Differs { dir = old; installed = None });
    Run.eq ~show (N.verdict ~expected [ none ]) (N.Absent [ none ]);
    Run.eq ~show (N.verdict ~expected []) (N.Absent []);
    (* the first directory holding nl_rt decides, as findlib's search does; one without nl_rt is passed over *)
    Run.eq ~show (N.verdict ~expected [ none; bad; good ]) (N.Differs { dir = bad; installed = Some "0123456789abcdef" });
    Run.eq ~show (N.verdict ~expected [ none; good; bad ]) (N.Matches good);
    (* a trailing newline in the file is not a difference *)
    let nl_end = fake ~id:(expected ^ "\n") () in
    Run.eq ~show (N.verdict ~expected [ nl_end ]) (N.Matches nl_end));
  Run.register "build-native: the search is OCAMLPATH's entries, then the switch's lib" (fun () ->
    Run.eq ~show:(String.concat ":") (N.search_dirs ~ocamlpath:(Some "a::b") ~default:(Some "d")) [ "a"; "b"; "d" ];
    Run.eq ~show:(String.concat ":") (N.search_dirs ~ocamlpath:(Some "") ~default:(Some "d")) [ "d" ];
    Run.eq ~show:(String.concat ":") (N.search_dirs ~ocamlpath:None ~default:None) []);
  Run.register "build-native: the refusal messages are one line of at most 160 bytes and name the fix" (fun () ->
    let expected = Nl.Rt_id.digest in
    List.iter
      (fun v ->
        match N.message ~expected v with
        | None -> failwith "no message"
        | Some m ->
            if String.length m > 160 || String.contains m '\n' || m.[String.length m - 1] = '.' || not (has m "opam reinstall nl_rt") then
              failwith (Printf.sprintf "%d: %s" (String.length m) m))
      [ N.Differs { dir = String.make 120 'x'; installed = Some "ffff" }; N.Differs { dir = "/l"; installed = None };
        N.Absent [ String.make 120 'y' ]; N.Absent [] ];
    Run.eq (N.message ~expected (N.Matches "/l")) None;
    let p, s, _ = Nl.Codes.lookup "build/runtime-mismatch" in
    assert (p = Nl.Codes.Build && s = Nl.Codes.Error));
  Run.register "build-native: the runtime-id is BLAKE2b-256 over the native runtime's sources, and the install tree carries it" (fun () ->
    (* recomputed from the source tree nl/rt (never from what dune has materialised in _build): every
       .ml, .mli and dune file but the melange runtime mel/, by path relative to nl/rt, plus https/https_origin.ml,
       which nl/rt/https/dune copies from nl/lib/https. Any other file but a .md note fails here by name, and a new
       subdirectory the rule in nl/rt/dune does not list changes this digest and not the embedded one, so either
       change fails this test until the rule hashes it. *)
    let root = Filename.concat (Run.repo_root ()) "nl/rt" in
    let rec walk rel =
      let dir = if rel = "" then root else Filename.concat root rel in
      List.concat_map
        (fun n ->
          let r = if rel = "" then n else rel ^ "/" ^ n in
          if Sys.is_directory (Filename.concat dir n) then if r = "mel" then [] else walk r
          else if n = "dune" || Filename.check_suffix n ".ml" || Filename.check_suffix n ".mli" then [ r ]
          else if Filename.check_suffix n ".md" then []
          else failwith ("nl/rt/" ^ r ^ ": a file the runtime-id does not hash; extend nl/rt/dune and gen/gen_rt_id.ml"))
        (Array.to_list (Sys.readdir dir))
    in
    let files =
      List.map (fun r -> (r, Filename.concat root r)) (walk "")
      @ [ ("https/https_origin.ml", Filename.concat (Run.repo_root ()) "nl/lib/https/https_origin.ml") ]
    in
    let b = Buffer.create 65536 in
    List.iter
      (fun (r, p) ->
        let s = read p in
        Buffer.add_string b (r ^ "\000" ^ string_of_int (String.length s) ^ "\000" ^ s))
      (List.sort compare files);
    Run.eq ~show:Fun.id (Digest.BLAKE256.to_hex (Digest.BLAKE256.string (Buffer.contents b))) Nl.Rt_id.digest;
    Run.eq ~show:Fun.id (String.trim (read (Filename.concat (install_lib ()) "nl_rt/runtime-id"))) Nl.Rt_id.digest);
  (* dune's copy of https_origin.ml starts with a line directive naming its path from the workspace root;
     the id must not depend on where the workspace is rooted *)
  Run.register "build-native: the runtime-id ignores a leading line directive" (fun () ->
    let gen = Filename.concat (Run.repo_root ()) "nl/_build/default/gen/gen_rt_id.exe" in
    let body = "let x = 1\n" in
    let id first =
      let d = Testlib.temp_dir "nl-rt-id" "" in
      write (Filename.concat d "https/o.ml") (first ^ body);
      let out = Filename.concat d "id" in
      let cmd = Printf.sprintf "cd %s && %s https/o.ml > %s" (Filename.quote d) (Filename.quote gen) (Filename.quote out) in
      if Sys.command cmd <> 0 then failwith cmd;
      read out
    in
    let a = id "# 1 \"lib/https/o.ml\"\n" and b = id "# 1 \"nl/lib/https/o.ml\"\n" in
    Run.eq ~show:Fun.id a b;
    Run.eq ~show:Fun.id a (id "");
    if id "# 2 \"x\"\nlet y = 2\n" = a then failwith "a different body gave the same id");
  Run.register "build-native: a different or missing runtime-id is refused before anything is written" (fun () ->
    let w = Testlib.temp_dir "nl-native" "" in
    write (Filename.concat w "main.nl") hello;
    List.iter
      (fun (lib, what) ->
        let c, out = nl_in ~ocamlpath:lib w [ "build"; "--native"; "--format"; "text"; "main.nl"; "--out"; "out" ] in
        if c <> 1 || not (has out "build/runtime-mismatch") || not (has out what) || not (has out "opam reinstall nl_rt") then
          failwith (Printf.sprintf "exit %d: %s" c out);
        if Sys.file_exists (Filename.concat w "out") then failwith "out written")
      [ (fake ~id:"0123456789abcdef" (), "runtime-id 01234567, expected "); (fake (), "runtime-id absent, expected ") ]);
  Run.register "build-native: usage errors and a file without main" (fun () ->
    let w = Testlib.temp_dir "nl-native-use" "" in
    write (Filename.concat w "main.nl") hello;
    write (Filename.concat w "lib.nl") "(fn f ((x : int)) : int x)\n";
    let lib = install_lib () in
    List.iter
      (fun args ->
        let c, out = nl_in ~ocamlpath:lib w ([ "build"; "--native"; "main.nl" ] @ args) in
        if c <> 2 then failwith (Printf.sprintf "%s: exit %d: %s" (String.concat " " args) c out))
      [ []; [ "--out"; "o"; "--serve-dir"; "s" ]; [ "--out"; "o"; "--target"; "melange" ]; [ "--out"; "o"; "--tracked" ];
        [ "--out"; "o"; "--check"; "s" ] ];
    let c, out = nl_in ~ocamlpath:lib w [ "build"; "--native"; "--format"; "text"; "lib.nl"; "--out"; "o" ] in
    if c <> 1 || not (has out "build/bad-argument") || not (has out "defines no main") then failwith out);
  Run.register "build-native: a program builds and its executable's path is printed" (fun () ->
    let w = Testlib.temp_dir "nl-native-ok" "" in
    write (Filename.concat w "main.nl") hello;
    let c, out = nl_in ~ocamlpath:(install_lib ()) w [ "build"; "--native"; "--format"; "text"; "main.nl"; "--out"; "out" ] in
    if c <> 0 then failwith out;
    let exe = String.trim out in
    Run.eq ~show:Fun.id exe (Filename.concat (Nl.Tree.norm (Filename.concat w "out")) "_build/default/bin/main.exe");
    let log = Testlib.temp_file "nl-native-run" ".txt" in
    Run.eq (Sys.command (Filename.quote_command exe [] ~stdout:log)) 0;
    Run.eq ~show:Fun.id (read log) "hello\n";
    (* json: the exe in the result object *)
    let c, out = nl_in ~ocamlpath:(install_lib ()) w [ "build"; "--native"; "--format"; "json"; "main.nl"; "--out"; "out" ] in
    if c <> 0 || not (has out (Printf.sprintf "\"exe\":%S" exe)) then failwith out)
