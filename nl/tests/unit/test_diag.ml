let init () = ()
let sp = Nl.Loc.{ file = "a.nl"; start = { off = 88; line = 5; col = 9 }; stop = { off = 89; line = 5; col = 10 } }
let d = Nl.Diag.make ~code:"parse/bad-literal" ~span:sp ~path:[2;5;2] "malformed literal"
let () = Run.register "diag: json shape" (fun () ->
  let j = Nl.Diag.to_json d in
  let open Yojson.Safe.Util in
  Run.eq (member "schema" j |> to_int) 1;
  Run.eq (member "code" j |> to_string) "parse/bad-literal";
  Run.eq (member "severity" j |> to_string) "error";
  Run.eq (member "span" j |> member "path" |> to_list |> List.map to_int) [2;5;2];
  Run.eq (member "span" j |> member "end_col" |> to_int) 10;
  Run.eq (String.length (member "root_cause_id" j |> to_string)) 6;
  Run.eq (member "counterexample" j) `Null)
let () = Run.register "diag: text" (fun () ->
  Run.eq (Nl.Diag.to_text d) "a.nl:5:9 error parse/bad-literal: malformed literal")
let () = Run.register "diag: ordering" (fun () ->
  let mk code file off = Nl.Diag.make ~code ~span:Nl.Loc.{ sp with file; start = { sp.start with off } } ~path:[0] "m" in
  let l = [mk "type/mismatch" "a.nl" 0; mk "parse/bad-literal" "b.nl" 0; mk "parse/bad-literal" "a.nl" 9; mk "parse/bad-literal" "a.nl" 3] in
  Run.eq (List.map (fun d -> Nl.Diag.(code d, (d.primary.span.file), d.primary.span.start.off)) (Nl.Diag.sort l))
    [("parse/bad-literal","a.nl",3); ("parse/bad-literal","a.nl",9); ("parse/bad-literal","b.nl",0); ("type/mismatch","a.nl",0)])
let open_ = Yojson.Safe.Util.member
let sp2 = Nl.Loc.{ file = "b.nl"; start = { off = 3; line = 1; col = 4 }; stop = { off = 6; line = 1; col = 7 } }
let () = Run.register "diag: root cause id pinned and distinct" (fun () ->
  Run.eq (Nl.Diag.root_cause_id ~code:"x/y" ~path:[1;2]) "9fe3c1";
  assert (Nl.Diag.root_cause_id ~code:"x/y" ~path:[1;3] <> "9fe3c1");
  assert (Nl.Diag.root_cause_id ~code:"x/z" ~path:[1;2] <> "9fe3c1"))
let () = Run.register "diag: optional fields omitted vs present" (fun () ->
  let j = Nl.Diag.to_json d in
  List.iter (fun k -> Run.eq (open_ k j) `Null) ["expected"; "actual"; "env"; "missing"; "secondary"];
  let d2 = Nl.Diag.make ~code:"type/mismatch" ~span:sp ~path:[1] ~expected:"int" ~actual:"bool" ~missing:["A"]
    ~secondary:[ (sp2, [0], "second"); (sp, [1], "first") ] ~env:[("n", "int", Some sp2, None, None); ("m", "bool", None, None, None)] "m" in
  let j = Nl.Diag.to_json d2 in
  Run.eq (open_ "expected" j) (`String "int");
  Run.eq (open_ "actual" j) (`String "bool");
  Run.eq (open_ "missing" j) (`List [`String "A"]);
  (* secondary sorted by file then offset: a.nl before b.nl *)
  (match open_ "secondary" j with
   | `List [a; b] -> Run.eq (open_ "label" a) (`String "first"); Run.eq (open_ "label" b) (`String "second")
   | _ -> failwith "secondary");
  (match open_ "env" j with
   | `List [a; b] ->
       Run.eq (open_ "name" a) (`String "n");
       Run.eq (open_ "type" a) (`String "int");
       Run.eq (open_ "path" (open_ "span" a)) `Null;
       Run.eq (open_ "start" (open_ "span" a)) (`Int 3);
       Run.eq (open_ "span" b) `Null
   | _ -> failwith "env"))
let () = Run.register "diag: env capped at 8" (fun () ->
  let env = List.init 12 (fun i -> (string_of_int i, "int", None, None, None)) in
  let j = Nl.Diag.to_json (Nl.Diag.make ~code:"type/mismatch" ~span:sp ~path:[0] ~env "m") in
  Run.eq (List.length (Yojson.Safe.Util.to_list (open_ "env" j))) 8)
let () = Run.register "diag: terse omits explanation" (fun () ->
  assert (open_ "explanation" (Nl.Diag.to_json d) <> `Null);
  Run.eq (open_ "explanation" (Nl.Diag.to_json ~terse:true d)) `Null)
let () = Run.register "diag: fixes json three edit shapes, related" (fun () ->
  let open Nl.Diag in
  let fx = { title = "t"; applicability = Machine; kind = None; cls = Structural;
    edits = [ Replace { file = "a.nl"; path = [1]; replace = "(x)" };
              Insert_after { file = "a.nl"; path = [2]; insert_after = "(y)" };
              Delete { file = "a.nl"; path = [3] } ] } in
  let d2 = make ~code:"type/mismatch" ~span:sp ~path:[1] ~fixes:[fx; { fx with applicability = Maybe; kind = None; cls = Cross_file; edits = [] };
    { fx with applicability = Hint; kind = None; cls = Local; edits = [] }] ~see:["type/ambiguous"] "m" in
  let j = to_json d2 in
  (match open_ "fixes" j with
   | `List [f1; f2; f3] ->
       Run.eq (open_ "applicability" f1) (`String "machine-applicable");
       Run.eq (open_ "class" f1) (`String "structural");
       Run.eq (open_ "edits" f1) (Yojson.Safe.from_string
         {|[{"file":"a.nl","path":[1],"replace":"(x)"},{"file":"a.nl","path":[2],"insert_after":"(y)"},{"file":"a.nl","path":[3],"delete":true}]|});
       Run.eq (open_ "applicability" f2) (`String "maybe");
       Run.eq (open_ "class" f2) (`String "cross-file");
       Run.eq (open_ "applicability" f3) (`String "hint");
       Run.eq (open_ "class" f3) (`String "local")
   | _ -> failwith "fixes");
  Run.eq (open_ "related" j) (Yojson.Safe.from_string {|{"doc":"nl-docs#type/mismatch","see":["type/ambiguous"]}|});
  Run.eq (open_ "fixes" (to_json d)) (`List []);
  Run.eq (to_text d2) "a.nl:5:9 error type/mismatch: m\n  fix: t\n  fix: t\n  fix: t")
let () = Run.register "diag: stage and origin" (fun () ->
  let d2 = Nl.Diag.make ~code:"type/mismatch" ~span:sp ~path:[1] "m" in
  let d2 = { d2 with primary = { d2.primary with stage = `Expanded; origin = Some ("mac", [4;1]) } } in
  let s = open_ "span" (Nl.Diag.to_json d2) in
  Run.eq (open_ "stage" s) (`String "expanded");
  Run.eq (open_ "origin" s) (Yojson.Safe.from_string {|{"macro":"mac","call_path":[4,1]}|});
  Run.eq (open_ "stage" (open_ "span" (Nl.Diag.to_json d))) `Null;
  Run.eq (open_ "origin" (open_ "span" (Nl.Diag.to_json d))) `Null)
let () = Run.register "diag: message normalised" (fun () ->
  let m s = (Nl.Diag.make ~code:"type/mismatch" ~span:sp ~path:[0] s).message in
  Run.eq (m "foo.") "foo";
  Run.eq (m "foo..") "foo.";
  let long = String.make 200 'a' in
  (* the cap is 160 bytes including the 3-byte ellipsis *)
  Run.eq (m long) (String.make 157 'a' ^ "\xe2\x80\xa6");
  Run.eq (String.length (m long)) 160;
  Run.eq (m (String.make 160 'a')) (String.make 160 'a'))
(* the cut never splits a UTF-8 scalar *)
let () = Run.register "diag: long message cut at a scalar boundary" (fun () ->
  let m s = (Nl.Diag.make ~code:"type/mismatch" ~span:sp ~path:[0] s).message in
  let cut = m (String.make 156 'a' ^ String.concat "" (List.init 10 (fun _ -> "\xc3\xa9"))) in
  Run.eq cut (String.make 156 'a' ^ "\xe2\x80\xa6");
  Run.eq (String.is_valid_utf_8 cut) true;
  let cut = m (String.make 155 'a' ^ String.concat "" (List.init 10 (fun _ -> "\xc3\xa9"))) in
  Run.eq cut (String.make 155 'a' ^ "\xc3\xa9\xe2\x80\xa6");
  if String.length cut > 160 then failwith "over 160 bytes")
let () = Run.register "diag: sort tie-break and internal last" (fun () ->
  let mk code = Nl.Diag.make ~code ~span:sp ~path:[0] "m" in
  let ice = { (mk "type/mismatch") with code = "internal/ice" } in
  let l = [ ice; mk "parse/bad-literal"; mk "parse/bad-form"; mk "type/mismatch" ] in
  Run.eq (List.map Nl.Diag.code (Nl.Diag.sort l)) ["parse/bad-form"; "parse/bad-literal"; "type/mismatch"; "internal/ice"];
  Run.eq (Nl.Diag.phase ice) "internal")
let () = Run.register "diag: truncate and summary" (fun () ->
  let l = [d; d; d] in
  let k, n = Nl.Diag.truncate ~max:2 l in
  Run.eq (List.length k, n) (2, 1);
  let k, n = Nl.Diag.truncate ~max:5 l in
  Run.eq (List.length k, n) (3, 0);
  Run.eq (Nl.Diag.summary_json ~errors:1 ~warnings:2 ~suppressed:3
              ~trust:{ Nl.Diag.assumed = 4; nli_refined = 5; partial = 6; unsafe_sendable = 0; audited = 0; lint_allowed = 0; provenance = 0; paid = 0; nli_catch = 0; sql_unchecked = 0; sql_skipped = 0; sql_hand = 0; sql_built_unproved = 0 } ~truncated:true ~ok:false ())
    (Yojson.Safe.from_string
       {|{"summary":{"errors":1,"warnings":2,"suppressed":3,"trust":{"assumed":4,"nli_refined":5,"partial":6,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":true,"ok":false}}|});
  Run.eq (Nl.Diag.summary_json ~errors:0 ~warnings:0 ~suppressed:0 ~contracts:(3, 2, 1) ~truncated:false ~ok:true ())
    (Yojson.Safe.from_string {|{"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":3,"contracted":2,"refined_types":1},"truncated":false,"ok":true}}|});
  Run.eq (Nl.Diag.trust_text { Nl.Diag.no_trust with assumed = 1; partial = 2 }) " (trust: 1 assumed, 2 partial)";
  Run.eq (Nl.Diag.trust_text Nl.Diag.no_trust) "";
  (* nli_catch absent at 0, after paid when present *)
  Run.eq (Nl.Diag.trust_text { Nl.Diag.no_trust with paid = 1; nli_catch = 2 }) " (trust: 1 paid, 2 nli_catch)";
  Run.eq (Yojson.Safe.to_string (Nl.Diag.trust_json { Nl.Diag.no_trust with paid = 1; nli_catch = 2 }))
    {|{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0,"paid":1,"nli_catch":2}|};
  Run.eq (Yojson.Safe.to_string (Nl.Diag.trust_json { Nl.Diag.no_trust with nli_catch = 3 }))
    {|{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0,"nli_catch":3}|};
  Run.eq (Nl.Diag.add_trust { Nl.Diag.no_trust with nli_catch = 1 } { Nl.Diag.no_trust with nli_catch = 2 }).nli_catch 3;
  Run.eq (Nl.Diag.summary_json ~errors:0 ~warnings:0 ~suppressed:0 ~truncated:false ~elapsed_ms:7 ~ok:true ())
    (Yojson.Safe.from_string {|{"summary":{"errors":0,"warnings":0,"suppressed":0,"trust":{"assumed":0,"nli_refined":0,"partial":0,"unsafe_sendable":0,"audited":0,"lint_allowed":0,"provenance":0},"contracts":{"fns":0,"contracted":0,"refined_types":0},"truncated":false,"elapsed_ms":7,"ok":true}}|}))
let () = Run.register "codes: used codes registered, unknown raises" (fun () ->
  List.iter (fun c -> ignore (Nl.Codes.lookup c))
    ["parse/unbalanced-paren"; "parse/bad-literal"; "parse/unexpected-atom"; "parse/duplicate-binder";
     "parse/not-canonical"; "parse/bad-form"; "type/mismatch"];
  (match Nl.Codes.lookup "nope/x" with exception Invalid_argument _ -> () | _ -> failwith "should raise");
  List.iter (fun (c, _, _, e) -> assert (String.contains c '/'); assert (e <> "")) Nl.Codes.all)
let () = Run.register "diag: unsafe_sites JSON order" (fun () ->
  let d = Nl.Diag.make ~code:"send/unsendable-capture" ~span:sp ~path:[2;5;2] ~env:[("x", "(ref int)", None, None, None)]
      ~unsafe_sites:[ (sp2, [1; 2], "(ref int)", "captured by branch a") ] "m" in
  (match Nl.Diag.to_json d with
  | `Assoc l ->
      Run.eq (List.map fst l) ["schema"; "code"; "severity"; "message"; "explanation"; "span"; "env"; "unsafe_sites"; "fixes"; "related"; "root_cause_id"]
  | _ -> failwith "object");
  Run.eq (open_ "unsafe_sites" (Nl.Diag.to_json d))
    (Yojson.Safe.from_string
       {|[{"span":{"file":"b.nl","start":3,"end":6,"line":1,"col":4,"end_line":1,"end_col":7,"path":[1,2]},"type":"(ref int)","reason":"captured by branch a"}]|});
  let l = Nl.Diag.locate (fun p -> if p = [1; 2] then Some ("m", [0]) else None) d in
  match open_ "unsafe_sites" (Nl.Diag.to_json l) with
  | `List [ o ] -> Run.eq (open_ "span" o |> open_ "stage") (`String "expanded")
  | _ -> failwith "locate")
let () = Run.register "codes: the eleven send codes" (fun () ->
  List.iter (fun c ->
    let p, s, _ = Nl.Codes.lookup ("send/" ^ c) in
    assert (p = Nl.Codes.Send);
    assert (s = (if c = "par-in-fiber" then Nl.Codes.Warning else Nl.Codes.Error)))
    ["unsendable-capture"; "local-arrow"; "not-sendable-type"; "lock-escape"; "sig-grade"; "forbidden-import";
     "missing-audit"; "unsafe-reason"; "unsafe-denied"; "par-in-fiber"; "mode-mismatch"];
  let _, _, e = Nl.Codes.lookup "send/unsendable-capture" in
  Run.eq e "A parallel branch runs on another domain, so everything it captures must be sendable; (ref a) is always local.")
let () = Run.register "codes: lint/env-name-literal is a lint warning" (fun () ->
  match Nl.Codes.lookup "lint/env-name-literal" with
  | Nl.Codes.Lint, Nl.Codes.Warning, e -> assert (e <> "")
  | _ -> failwith "lint/env-name-literal")
let () = Run.register "codes: the GADT and escape type codes" (fun () ->
  List.iter (fun c ->
    match Nl.Codes.lookup c with
    | Nl.Codes.Type, Nl.Codes.Error, _ -> ()
    | _ -> failwith c)
    ["type/gadt-existential"; "type/gadt-result-head"; "type/gadt-refined-index"; "type/gadt-not-abstract"; "type/escape"])
(* the seven built-query codes, all sql errors with an explanation *)
let () = Run.register "codes: the seven sql/build codes" (fun () ->
  let names = ["policy"; "duplicate"; "shape"; "type"; "table"; "write"; "shadowed"] in
  List.iter (fun c ->
    match Nl.Codes.lookup ("sql/build-" ^ c) with
    | Nl.Codes.Sql, Nl.Codes.Error, e -> assert (e <> "")
    | _ -> failwith c)
    names;
  Run.eq ~show:string_of_int
    (List.length (List.filter (fun (c, _, _, _) -> String.starts_with ~prefix:"sql/build-" c) Nl.Codes.all)) (List.length names))

(* spec 10 and the registry name the same codes. Every registered code is named in a
   list item of spec 10 (a bullet or a numbered item); every code a list item names (`phase/name` in backticks, the
   phase one of the registry's) is registered *)
let () = Run.register "codes: spec 10 names every registered code, and registers every code it names" (fun () ->
  let spec = In_channel.with_open_bin (Filename.concat (Run.repo_root ()) "spec/10-diagnostics.md") In_channel.input_all in
  let registered = List.map (fun (c, _, _, _) -> c) Nl.Codes.all in
  let phases = List.sort_uniq compare (List.map Nl.Codes.phase_of_code registered) in
  let item l =
    let l = String.trim l in
    String.starts_with ~prefix:"- " l || String.starts_with ~prefix:"* " l
    || (String.length l > 2 && l.[0] >= '0' && l.[0] <= '9' && (match String.index_opt l '.' with Some i -> i < 4 && i + 1 < String.length l && l.[i + 1] = ' ' | None -> false))
  in
  (* the backticked `phase/name` tokens of one line *)
  let codes_of l =
    let parts = String.split_on_char '`' l in
    List.filteri (fun i _ -> i mod 2 = 1) parts
    |> List.filter (fun t ->
           match String.index_opt t '/' with
           | Some i ->
               List.mem (String.sub t 0 i) phases && i + 1 < String.length t
               && String.for_all (function 'a' .. 'z' | '0' .. '9' | '-' -> true | _ -> false) (String.sub t (i + 1) (String.length t - i - 1))
           | None -> false)
  in
  let named = List.sort_uniq compare (List.concat_map (fun l -> if item l then codes_of l else []) (String.split_on_char '\n' spec)) in
  let unnamed = List.filter (fun c -> not (List.mem c named)) registered in
  if unnamed <> [] then failwith ("registered, not named in a spec 10 item: " ^ String.concat " " unnamed);
  let unknown = List.filter (fun c -> not (List.mem c registered)) named in
  if unknown <> [] then failwith ("named in spec 10, not registered: " ^ String.concat " " unknown))

(* ---- contract coverage ---- *)
let contracts_a = "(fn f ((x : int)) : int (requires (> x 0)) x)\n(fn g ((x : int)) : int x)\n"
let contracts_b =
  "(module M\n  (sig\n    (type t)\n    (measure v ((x : t)) : int)\n    (invariant ((x : t)) (>= (v x) 0))\n    (val mk : (-> int (result t (| Neg))))\n    (val get : (-> t int)))\n  (type t (record (n : int)))\n  (measure v ((x : t)) : int (match x ({n} n)))\n  (fn mk ((n : int)) : (result t (| Neg))\n    (if (< n 0) (Error Neg) (Ok {n n})))\n  (fn get ((x : t)) : int (v x)))\n"
let contracts_c = "(measure m ((x : (list int))) : int (match x ([] 0) ((:: _ t) 1)))\n(test \"t\" true)\n"
let () = Run.register "contracts: hand counts" (fun () ->
  let c src = Nl.Contracts.of_file (Testlib.tast_file ~name:"c" src) in
  let show (k : Nl.Contracts.t) = Printf.sprintf "{fns=%d; contracted=%d; refined_types=%d}" k.fns k.contracted k.refined_types in
  Run.eq ~show (c contracts_a) { fns = 2; contracted = 1; refined_types = 0 };
  Run.eq ~show (c contracts_b) { fns = 2; contracted = 1; refined_types = 1 };
  Run.eq ~show (c (contracts_b ^ "(fn client ((x : M.t)) : int 0)\n")) { fns = 3; contracted = 2; refined_types = 1 };
  Run.eq ~show (c contracts_c) { fns = 0; contracted = 0; refined_types = 0 };
  Run.eq ~show (c "(fn h ((x : {v : int | (> v 0)})) : int x)\n(type pos {v : int | (> v 0)})\n(type r (record (a : {v : int | (> v 0)}) (b : int)))\n(type plain (record (c : int)))\n")
    { fns = 1; contracted = 1; refined_types = 2 };
  (* a (derive ..) clause's fns are not counted; [Driver.analyse] passes the expansion site *)
  let d src = (Nl.Driver.analyse ~file:"d.nl" src).contracts in
  Run.eq ~show (d "(type p (record (x : int)) (derive show eq compare))\n(fn f ((x : {n : int | (>= n 0)})) : int x)\n")
    { fns = 1; contracted = 1; refined_types = 0 };
  Run.eq ~show (d "(module M (type p (record (x : int)) (derive show eq)) (fn g ((x : p)) : int (. x x)))\n")
    { fns = 1; contracted = 0; refined_types = 0 };
  (* an inline functor-parameter signature's invariant is a refined type *)
  Run.eq ~show
    (d "(functor F ((X : (sig (type t) (measure m ((x : t)) : int) (invariant ((x : t)) (>= (m x) 0)) (val get : (-> t int)))))\n  (fn f ((y : X.t)) : int (X.get y)))\n")
    { fns = 1; contracted = 0; refined_types = 1 })
let () = Run.register "contracts: text only under strict" (fun () ->
  let d = Testlib.temp_dir "nl-contracts" "" in
  let f = Filename.concat d "a.nl" in
  Out_channel.with_open_bin f (fun oc -> output_string oc contracts_a);
  let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
  let has_json fl = fl = "--format json" in
  let run flags =
    let o = Filename.concat d "out" in
    ignore (Sys.command (Printf.sprintf "%s check %s --deterministic --no-refine %s %s > %s 2>&1" (Filename.quote exe) (if has_json flags then "" else "--format text") flags (Filename.quote f) (Filename.quote o)));
    In_channel.with_open_bin o In_channel.input_all
  in
  let has s sub = try ignore (Str.search_forward (Str.regexp_string sub) s 0); true with Not_found -> false in
  let plain = run "" and strict = run "--strict" in
  Run.eq (has plain "contracts:") false;
  Run.eq (has strict "contracts: 1/2 fns, 0 refined types\n") true;
  (* JSON always carries the object *)
  let j = run "--format json" in
  Run.eq (has j {|"contracts":{"fns":2,"contracted":1,"refined_types":0}|}) true)
