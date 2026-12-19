(* SPDX-License-Identifier: MIT *)
(* The dune project around emitted modules (11 §5, §7): file contents only, plus [write].
   Library lists are sorted and [nl_rt] is always present, so the output is deterministic. *)

let libraries libs = String.concat " " (List.sort_uniq String.compare libs)

(* The files every project shares: dune-project, the root dune, the opam file and .ocamlformat. [lang]
   (default [`D3_0]): [`D3_8] is a melange project's (dune 3.8 and the melange extension). *)
let common ?(lang = `D3_0) ~name ~opam_deps () =
  let dune_project, dune_ver, opam_deps =
    match lang with
    | `D3_0 -> (Printf.sprintf "(lang dune 3.0)\n\n(name %s)\n" name, "3.0", opam_deps)
    | `D3_8 -> (Printf.sprintf "(lang dune 3.8)\n(using melange 0.1)\n\n(name %s)\n" name, "3.8", "melange" :: opam_deps)
  in
  [ ("dune-project", dune_project);
    (* warnings stay visible but never fail the build (emitted code may bind unused names) *)
    ("dune", "(env\n (_\n  (flags (:standard -warn-error -a))))\n");
    (".ocamlformat", "version = 0.28.1\nprofile = default\nmargin = 80\n");
    ( name ^ ".opam",
      Printf.sprintf
        "opam-version: \"2.0\"\nname: %S\ndepends: [\n  \"ocaml\" {= \"5.2.0\"}\n  \"dune\" {>= %S}\n  \"ocamlformat\" {with-dev-setup & = \"0.28.1\"}\n%s]\n"
        name dune_ver
        (String.concat ""
           (List.map (Printf.sprintf "  %S\n")
              (* a findlib name to its opam package (melange.js -> melange), unique after the cut *)
              (List.sort_uniq String.compare (List.map (fun l -> List.hd (String.split_on_char '.' l)) opam_deps)))) ) ]

let src_dune ~name ~requires =
  ("src/dune", Printf.sprintf "(library\n (name %s)\n (libraries %s))\n" name (libraries ("nl_rt" :: requires)))

let project ~name ~requires ~has_main : (string * string) list =
  let c = common ~name ~opam_deps:(if has_main then "eio_main" :: requires else requires) () in
  [ List.nth c 0; List.nth c 1; src_dune ~name ~requires ]
  @ (if has_main then
       [ ("bin/dune", Printf.sprintf "(executable\n (name main)\n (libraries %s))\n" (libraries [ name; "eio_main"; "nl_rt" ])) ]
     else [])
  @ [ List.nth c 2; List.nth c 3 ]

(* A melange project: the library in melange mode over nl_rt.mel, and bin/
   the melange.emit stanza (alias mel, ES modules) whether or not the file has [main] (the library still
   emits, bin/out/src/<mod>.mjs); [has_main] only decides whether Tools adds bin/main.ml, whose output
   _build/default/bin/out/bin/main.mjs is the entry the page loads. Warning 106 (an unpolyfilled
   primitive) fails the build. *)
let melange_project ~name ~requires ~has_main:_ : (string * string) list =
  let c = common ~lang:`D3_8 ~name ~opam_deps:requires () in
  [ List.nth c 0;
    ("dune", "(env\n (_\n  (flags (:standard -warn-error -a))\n  (melange.compile_flags (:standard -warn-error -a+106))))\n");
    ( "src/dune",
      Printf.sprintf "(library\n (name %s)\n (modes melange)\n (libraries %s)\n (preprocess (pps melange.ppx)))\n" name
        (libraries ("nl_rt.mel" :: requires)) );
    ( "bin/dune",
      Printf.sprintf
        "(melange.emit\n (target out)\n (alias mel)\n (libraries %s)\n (module_systems (es6 mjs))\n (preprocess (pps melange.ppx)))\n"
        name );
    List.nth c 2; List.nth c 3 ]

(* A project for [nl test]: the library holds [modules] (base file name, .ml, .mli), and
   test/run.exe is the runner. Tests register at module initialisation, so the runner links
   the whole library (-linkall). *)
let test_project ~name ~requires ~modules : (string * string) list =
  let c = common ~name ~opam_deps:requires () in
  [ List.nth c 0; List.nth c 1; src_dune ~name ~requires ]
  @ List.concat_map
      (fun (base, ml, mli) ->
        ("src/" ^ base ^ ".ml", ml) :: (match mli with Some s -> [ ("src/" ^ base ^ ".mli", s) ] | None -> []))
      modules
  @ [ ( "test/dune",
        Printf.sprintf "(executable\n (name run)\n (libraries %s)\n (link_flags (-linkall)))\n"
          (libraries [ name; "nl_rt" ]) );
      ("test/run.ml", "let () = Nl_rt.Test.main ()\n"); List.nth c 2; List.nth c 3 ]

(* The OCaml path of module [m] seen from bin/main.ml: a library whose only module has the
   library's own name is not wrapped by dune, so [m] is reached directly. *)
let main_entry ~lib m = if String.capitalize_ascii lib = m then m else String.capitalize_ascii lib ^ "." ^ m

let rec mkdir_p d =
  if d <> "" && d <> "." && d <> "/" && not (Sys.file_exists d) then (
    mkdir_p (Filename.dirname d);
    Sys.mkdir d 0o755)

let write ~dir files =
  List.iter
    (fun (rel, contents) ->
      let path = Filename.concat dir rel in
      mkdir_p (Filename.dirname path);
      Out_channel.with_open_bin path (fun oc -> output_string oc contents))
    files
