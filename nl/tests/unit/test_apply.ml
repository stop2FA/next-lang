(* Driver.apply_fixes (10 §1, §3): edits by reader path on the pre-expansion tree. *)
let read s = Nl.Reader.read_string ~file:"a.nl" s
let fix edits = { Nl.Diag.title = "t"; applicability = Machine; kind = None; cls = Local; edits }
let rep path replace = Nl.Diag.Replace { file = "a.nl"; path; replace }
let ins path insert_after = Nl.Diag.Insert_after { file = "a.nl"; path; insert_after }
let del path = Nl.Diag.Delete { file = "a.nl"; path }
let apply src fixes = let r, ids = Nl.Driver.apply_fixes (read src) fixes in (Nl.Fmt.format r, ids)

let init () =
  Run.register "apply: edits of one fix apply at the original paths" (fun () ->
    (* the insert after child 1 does not shift the replace of child 2 *)
    Run.eq (apply "(f a b c)" [ ("id1", fix [ ins [ 0; 1 ] "x y"; rep [ 0; 2 ] "(g 1)" ]) ])
      ("(f a x y (g 1) c)\n", [ "id1" ]));
  Run.register "apply: a later fix whose path is gone is skipped" (fun () ->
    Run.eq (apply "(f (g 1) 2)" [ ("d", fix [ del [ 0; 1 ] ]); ("r", fix [ rep [ 0; 1; 1 ] "3" ]) ]) ("(f 2)\n", [ "d" ]);
    (* a node replaced by an earlier fix is gone too; a node that only moved is still found *)
    Run.eq (apply "(f (g 1) 2)" [ ("r1", fix [ rep [ 0; 1 ] "h" ]); ("r2", fix [ rep [ 0; 1; 1 ] "3" ]); ("r3", fix [ rep [ 0; 2 ] "4" ]) ])
      ("(f h 4)\n", [ "r1"; "r3" ]));
  Run.register "apply: top-level edits, re-pathing" (fun () ->
    let r, ids = Nl.Driver.apply_fixes (read "(f 1)\n\n(g 2)\n") [ ("i", fix [ ins [ 0 ] "(h 3)" ]); ("d", fix [ del [ 1 ] ]) ] in
    Run.eq ids [ "i"; "d" ];
    Run.eq (Nl.Fmt.format r) "(f 1)\n\n(h 3)\n";
    Run.eq (List.map (fun (t : Nl.Sexp.top) -> t.form.path) r.tops) [ [ 0 ]; [ 1 ] ];
    (match (List.nth r.tops 1).form.node with
     | List (_, [ _; k ]) -> Run.eq k.path [ 1; 1 ]
     | _ -> failwith "shape"));
  Run.register "apply: unreadable text is skipped, closers-only inserts are already done" (fun () ->
    Run.eq (apply "(f 1)" [ ("bad", fix [ rep [ 0; 1 ] "(" ]) ]) ("(f 1)\n", []);
    Run.eq (apply "(f 1" [ ("close", fix [ ins [ 0; 1 ] ")" ]) ]) ("(f 1)\n", [ "close" ]));
  Run.register "apply: a fix id is reported once" (fun () ->
    Run.eq (snd (apply "(f 1 2)" [ ("x", fix [ rep [ 0; 1 ] "3" ]); ("x", fix [ rep [ 0; 2 ] "4" ]) ])) [ "x" ])

let () = ignore init
let init () =
  init ();
  Run.register "apply: whitespace is not a closers-only insert" (fun () ->
    Run.eq (Nl.Driver.closers_only ")) ") true;
    Run.eq (Nl.Driver.closers_only " ") false;
    Run.eq (Nl.Driver.closers_only "") false;
    (* a whitespace-only insert reads as nothing and is skipped *)
    Run.eq (apply "(f 1)" [ ("ws", fix [ ins [ 0; 1 ] "  " ]) ]) ("(f 1)\n", []))

let () = ignore init
let init () =
  init ();
  Run.register "apply: only reader errors without a machine fix block rewriting" (fun () ->
    let mk code = Nl.Diag.make ~code ~span:Nl.Loc.dummy ~path:[ 0 ] "m" in
    Run.eq (Nl.Driver.reader_blocks [ mk "total/todo" ]) false;
    Run.eq (Nl.Driver.reader_blocks [ mk "parse/bad-literal" ]) true;
    Run.eq (Nl.Driver.reader_blocks (read "(f 1").diags) false)

(* the expander takes the file, also where nl apply re-expands to trust a fix
   (Driver.coordinates_agree); a machine fix after a sql-queries form is applied *)
let () = ignore init
let init () =
  init ();
  Run.register "apply: a machine fix in a file with sql-queries is trusted" (fun () ->
    let d = Testlib.temp_dir "nl-apply" "" in
    let path = Filename.concat d "a.nl" in
    (* a relative import, so only the file nl apply was given resolves the policy *)
    let root = Run.repo_root () in
    let rd f = In_channel.with_open_bin (Filename.concat root f) In_channel.input_all in
    let cp f = Out_channel.with_open_bin (Filename.concat d f) (fun oc -> output_string oc (rd ("examples/nli/" ^ f))) in
    cp "sql-build-db.nli";
    cp "sql-build-schema.json";
    let src =
      "(import Notes-db (ocaml \"sql-build-db.nli\"))\n\n"
      ^ "(sql-queries Notes-db.notes (principal Who) (query notebook-rename (update b \"notebooks\" (set (\"title\" (param title))) (where (= (col b \"notebook_id\") (param notebook-id))))))\n\n"
      ^ "(fn f ((x : int)) : int (match x (_ 1) (0 2)))\n"
    in
    Out_channel.with_open_bin path (fun oc -> output_string oc src);
    let r = Nl.Reader.read_string ~file:path src in
    let a = Nl.Driver.analyse ~file:path src in
    (match List.filter_map (fun (d : Nl.Diag.t) -> if d.code = "total/redundant-arm" then Nl.Driver.first_machine d else None) a.diags with
     | [ f ] -> Run.eq (Nl.Driver.coordinates_agree r ~file:path ~module_name:"A" f) true
     | _ -> failwith ("want one total/redundant-arm, got: " ^ String.concat "; " (List.map (fun (d : Nl.Diag.t) -> d.code) a.diags)));
    let ids, skipped = Nl.Driver.apply_file { (Nl.Driver.default_opts ()) with refine = false } path in
    Run.eq (List.length ids) 1;
    Run.eq (List.length skipped) 0;
    let out = In_channel.with_open_bin path In_channel.input_all in
    let has s sub = let n = String.length sub in let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in go 0 in
    if not (has out "(_ 1)") || has out "(0 2)" then failwith ("not applied:\n" ^ out))
