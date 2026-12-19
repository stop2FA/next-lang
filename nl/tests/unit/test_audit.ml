(* nl audit --partial: partial listing and transitive callers. *)

let strs = Run.eq ~show:(fun l -> "[" ^ String.concat "; " l ^ "]")

let src =
  "(module M (fn loop ((n : int)) : int (partial \"server loop\") (loop n)) (fn serve ((n : int)) : int (loop n)))\n\
   (fn top ((n : int)) : int (M.serve n))\n\
   (fn main () : int (top 1))\n\
   (fn other ((n : int)) : int n)\n"

let init () =
  Run.register "audit: transitive callers are sorted and closed" (fun () ->
    let f = Testlib.tast_file ~name:"audit" src in
    let g = Nl.Total.call_graph f in
    strs (List.map fst g) [ "M.loop"; "M.serve"; "main"; "other"; "top" ];
    strs (List.assoc "M.serve" g) [ "M.loop" ];
    strs (Nl.Total.callers g "M.loop") [ "M.serve"; "main"; "top" ];
    strs (Nl.Total.callers g "other") []);
  Run.register "audit: partials list qualified names and reasons" (fun () ->
    let a = Nl.Driver.analyse ~file:"a.nl" src in
    let ps = Nl.Total.partials a.core in
    strs (List.map (fun (n, _, _, r) -> n ^ "=" ^ r) ps) [ "M.loop=server loop" ])

(* nl audit --refine: assume sites, refined .nli items used,
   budget exhaustions. *)
let refine_src =
  "(fn scale ((n : int)) : int\n\
  \  (do (assume (> n 0)) (/ 100 n)))\n\
   (fn first ((a : (array int)) (l : (list int))) : int\n\
  \  (if (> (Array.length a) 1) (+ (Array.get! a 0) (+ (Array.get! a 1) (List.length l))) 0))\n"

let init_refine () =
  Run.register "audit: nli_refined counts the distinct refined .nli items used" (fun () ->
    let src = "(fn f ((a : (array int)) (l : (list int))) : int (+ (Array.get! a 0) (+ (Array.get! a 1) (List.length l))))" in
    let a = Nl.Driver.analyse ~file:"t.nl" src in
    Run.eq a.trust.nli_refined 2;
    strs (List.map (fun (n, _, _) -> n) (Nl.Trust.nli_uses (Option.get a.tast))) [ "Array.get!"; "List.length" ];
    Run.eq (Nl.Driver.analyse ~file:"t.nl" "(fn f ((l : (list int))) : int (List.hd l))").trust.nli_refined 0);
  Run.register "audit: --refine lists assume, nli and timeout entries in span order" (fun () ->
    if Sys.command "command -v z3 >/dev/null 2>&1" <> 0 then print_endline "  (skipped: z3 not on PATH)"
    else begin
      let dir = Testlib.temp_dir "nlaudit" "" in
      let file = Filename.concat dir "refine.nl" in
      Out_channel.with_open_bin file (fun oc -> output_string oc refine_src);
      let opts = { (Nl.Driver.default_opts ()) with cache = false } in
      let show (e : Nl.Tools.refine_entry) = Printf.sprintf "%s %d:%d %s" e.kind e.span.start.line e.span.start.col e.text in
      (match Nl.Tools.refine_entries opts file with
      | Ok es ->
          strs (List.map show es)
            [ "assume 2:7 (assume (> n 0))";
              "nli 4:11 (val Array.length : (-> (a : (array e)) {n : int | (= n (alen a))}))";
              "nli 4:34 (val Array.get! : (-> (a : (array e)) (i : {i : int | (and (<= 0 i) (< i (alen a)))}) e))";
              "nli 4:71 (val List.length : (-> (l : (list a)) {n : int | (= n (len l))}))" ]
      | Error _ -> failwith "refine audit failed");
      match Nl.Tools.refine_entries { opts with budget = Some 1 } file with
      | Ok es -> strs (List.sort_uniq compare (List.map (fun (e : Nl.Tools.refine_entry) -> e.kind) es)) [ "assume"; "nli"; "timeout" ];
          Run.eq
            (List.find_map (fun (e : Nl.Tools.refine_entry) -> if e.kind = "timeout" then Some (show e) else None) es)
            (Some "timeout 2:31 precondition of argument 2 of /")
      | Error _ -> failwith "a budget exhaustion is listed, not an error"
    end)

(* a bodiless .nli lemma is an assumed item of the ledger *)
let init_lemma () =
  Run.register "audit: --refine lists a .nli lemma the file calls" (fun () ->
    if Sys.command "command -v z3 >/dev/null 2>&1" <> 0 then print_endline "  (skipped: z3 not on PATH)"
    else
      let file = Filename.concat (Run.repo_root ()) "nl/tests/unit/refine/lemma/nli-lemma.nl" in
      let opts = { (Nl.Driver.default_opts ()) with cache = false } in
      match Nl.Tools.refine_entries opts file with
      | Ok es ->
          Run.eq ~show:(String.concat "; ")
            (List.map (fun (e : Nl.Tools.refine_entry) -> Printf.sprintf "%s %d:%d %s" e.kind e.span.start.line e.span.start.col e.text) es)
            [ "lemma 4:8 lemma `dbl_ge` from `nli-lemma.nli`" ]
      | Error _ -> failwith "refine audit failed");
  Run.register "audit: --refine lists a (pure) unrefined .nli item a lemma reaches" (fun () ->
    if Sys.command "command -v z3 >/dev/null 2>&1" <> 0 then print_endline "  (skipped: z3 not on PATH)"
    else
      let file = Filename.concat (Run.repo_root ()) "nl/tests/unit/refine/lemma/nli-pure.nl" in
      let opts = { (Nl.Driver.default_opts ()) with cache = false } in
      match Nl.Tools.refine_entries opts file with
      | Ok es ->
          Run.eq ~show:(String.concat "; ")
            (List.map (fun (e : Nl.Tools.refine_entry) -> Printf.sprintf "%s %d:%d %s" e.kind e.span.start.line e.span.start.col e.text) es)
            [ "nli 2:48 (val P.pure1 : (-> int int) (pure))" ]
      | Error _ -> failwith "refine audit failed")

(* nl audit --catch lists every imported user .nli item carrying a
   (catch ..) kind, used or not; trust.nli_catch counts them per import, summed over files *)
let catch_nli =
  {|(val getenv : (-> string (result string (| Not_found))) (shim "Sys.getenv") (catch Not_found))
(val find-opt : (-> string (option string)) (shim "Fx_stub.find") (catch))
(val parse : (-> string (result int string)) (shim "Fx_stub.parse") (catch string))
(val pop : (-> int (result int (| Not_found Empty))) (shim "Fx_stub.pop") (catch Not_found (Empty "Queue.Empty")))
(val lookup : (-> string (result int (| Not_found (Abc string)))) (shim "Fx_stub.lookup") (catch Not_found (Abc "Zz.Abc")))
(val read : (-> string (result string (| (Io string) (Fs_not_found string)))) (shim "Fx_stub.read") (catch Io Fs_not_found) (target ocaml))
(val plain : (-> int int) (shim "Fx_stub.plain"))
|}

let catch_nl = {|(import K (ocaml "k.nli"))
(fn env ((s : string)) : (result string (| Not_found)) (K.getenv s))
|}

(* k2.nl spells the import ./k.nli: the rows name one normalised .nli *)
let catch_fixture =
  [ ("audit-catch/k.nli", catch_nli); ("audit-catch/k.nl", catch_nl);
    ("audit-catch/k2.nl", {|(import K (ocaml "./k.nli"))
(fn two () : int 2)
|});
    ("audit-catch/bad.nl", {|(import K (ocaml "k.nli"))
(fn f () : string 1)
|}) ]

let with_catch_fixture f =
  List.iter (fun (p, s) -> Nl.Source.set_overlay p s) catch_fixture;
  Fun.protect ~finally:(fun () -> List.iter (fun (p, _) -> Nl.Source.remove_overlay p) catch_fixture) f

let audit_catch format files = Nl.Out.capture (fun () -> Nl.Tools.audit_catch { (Nl.Driver.default_opts ()) with format } files)

let catch_json =
  [ {|{"audit":"catch","nli":"audit-catch/k.nli","item":"find-opt","kind":"option","tags":[],"exceptions":[]}|};
    {|{"audit":"catch","nli":"audit-catch/k.nli","item":"getenv","kind":"row","tags":["Not_found"],"exceptions":["Stdlib.Not_found"]}|};
    {|{"audit":"catch","nli":"audit-catch/k.nli","item":"lookup","kind":"row","tags":["Abc","Not_found"],"exceptions":["Zz.Abc","Stdlib.Not_found"]}|};
    {|{"audit":"catch","nli":"audit-catch/k.nli","item":"parse","kind":"string","tags":[],"exceptions":[]}|};
    {|{"audit":"catch","nli":"audit-catch/k.nli","item":"pop","kind":"row","tags":["Empty","Not_found"],"exceptions":["Queue.Empty","Stdlib.Not_found"]}|};
    {|{"audit":"catch","nli":"audit-catch/k.nli","item":"read","kind":"row","tags":["Fs_not_found","Io"],"exceptions":["Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _)","Eio.Io"]}|} ]

let init_catch () =
  Run.register "audit: --catch lists each catch item of the imported .nli files, tags and exceptions paired" (fun () ->
    with_catch_fixture (fun () ->
      let p = "audit-catch/k.nl" in
      let a = Nl.Driver.analyse ~file:p (Nl.Driver.read_bytes p) in
      strs (List.map Nl.Diag.code (List.filter Nl.Diag.is_error a.diags)) [];
      Run.eq a.trust.nli_catch 6;
      let code, out = audit_catch Nl.Driver.Json [ p ] in
      Run.eq code 0;
      strs (String.split_on_char '\n' (String.trim out)) catch_json;
      let code, out = audit_catch Nl.Driver.Text [ p ] in
      Run.eq code 0;
      strs (String.split_on_char '\n' (String.trim out))
        [ "option audit-catch/k.nli find-opt";
          "row audit-catch/k.nli getenv Not_found=Stdlib.Not_found";
          "row audit-catch/k.nli lookup Abc=Zz.Abc Not_found=Stdlib.Not_found";
          "string audit-catch/k.nli parse";
          "row audit-catch/k.nli pop Empty=Queue.Empty Not_found=Stdlib.Not_found";
          "row audit-catch/k.nli read Fs_not_found=Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) Io=Eio.Io" ]));
  Run.register "audit: --catch over two files importing one .nli: rows once, nli_catch summed per file" (fun () ->
    with_catch_fixture (fun () ->
      let files = [ "audit-catch/k.nl"; "audit-catch/k2.nl" ] in
      let trust =
        List.fold_left (fun t p -> Nl.Diag.add_trust t (Nl.Driver.analyse ~file:p (Nl.Driver.read_bytes p)).trust) Nl.Diag.no_trust files
      in
      Run.eq trust.nli_catch 12;
      let code, out = audit_catch Nl.Driver.Json files in
      Run.eq code 0;
      strs (String.split_on_char '\n' (String.trim out)) catch_json));
  Run.register "audit: --catch on a file with an error prints the diagnostics and exits 1" (fun () ->
    with_catch_fixture (fun () ->
      let code, out = audit_catch Nl.Driver.Json [ "audit-catch/bad.nl" ] in
      Run.eq code 1;
      Run.contains out {|"code":"type/mismatch"|}));
  Run.register "audit: nli_catch is 0 without catch items" (fun () ->
    Run.eq (Nl.Driver.analyse ~file:"t.nl" "(fn f ((l : (list int))) : int (List.length l))").trust.nli_catch 0)
