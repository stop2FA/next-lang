(* lint/bool-pair, lint/unrefined-int, (lint-allow NAME "reason"). *)

let lint_diags ?(strict = true) src =
  List.filter (fun (d : Nl.Diag.t) -> Nl.Diag.phase d = "lint") (Testlib.diags ~strict src)

let lcodes ?strict src = List.map Nl.Diag.code (lint_diags ?strict src)
let contains s sub = try ignore (Str.search_forward (Str.regexp_string sub) s 0); true with Not_found -> false

let seven_bools = "(record (compact : bool) (archived : bool) (a : bool) (b : bool) (c : bool) (d : bool) (e : bool))"

let init () =
  Run.register "lint: bool-pair record" (fun () ->
    let src = "(type settings " ^ seven_bools ^ ")" in
    (match lint_diags src with
    | [ d ] ->
        Run.eq d.code "lint/bool-pair";
        Run.eq (contains d.message "has 7 bool fields") true;
        Run.eq (contains d.message "128 states") true;
        Run.eq (List.map (fun (f : Nl.Diag.fix) -> (f.kind, f.applicability, f.edits)) d.fixes)
          [ (Some "rewrite_hint", Nl.Diag.Hint, []) ]
    | ds -> failwith (Printf.sprintf "expected one lint, got %d" (List.length ds)));
    Run.eq (List.map Nl.Diag.code (lint_diags ~strict:false src)) [ "lint/bool-pair" ];
    Run.eq (Testlib.codes src) [ "lint/bool-pair" ];
    (* above 10 the count is written 2^n *)
    let many = String.concat " " (List.init 11 (fun i -> Printf.sprintf "(f%d : bool)" i)) in
    match lint_diags ("(type big (record " ^ many ^ "))") with
    | [ d ] -> Run.eq (contains d.message "2^11 states") true
    | _ -> failwith "big record");
  Run.register "lint: bool-pair fn and ctor" (fun () ->
    Run.eq (lcodes "(fn f ((a : bool) (b : bool)) : int 0)") [ "lint/bool-pair" ];
    Run.eq (lcodes "(type t (| (C bool bool)))") [ "lint/bool-pair" ];
    Run.eq (lcodes "(fn g ((a : bool)) : int 0)") [];
    Run.eq (lcodes "(type t (| (C bool int) D))") [];
    (* a variant fires once per declaration, naming the other offending constructors *)
    (match lint_diags "(type t (| (C bool bool) (D bool bool) E))" with
     | [ d ] -> Run.eq (contains d.message "`C` has 2 bool payload positions" && contains d.message "(so do `D`)") true
     | ds -> failwith (Printf.sprintf "variant: %d lints" (List.length ds)));
    Run.eq (lcodes "(type t (| (Count int) (Total int)))") [];
    Run.eq (lcodes "(fn h ((a : {b : bool | (= b b)}) (c : bool)) : int 0)") [ "lint/bool-pair" ]);
  Run.register "lint: bool-pair sig and body once" (fun () ->
    let src =
      "(module M (sig (type t (record (a : bool) (b : bool))) (val mk : (-> bool bool t)))\n\
      \  (type t (record (a : bool) (b : bool)))\n\
      \  (fn mk ((x : bool) (y : bool)) : t {a x b y}))"
    in
    let ds = lint_diags src in
    Run.eq (List.map (fun (d : Nl.Diag.t) -> d.code) ds) [ "lint/bool-pair"; "lint/bool-pair" ];
    Run.eq (List.length (List.filter (fun (d : Nl.Diag.t) -> contains d.message "`t` has") ds)) 1;
    Run.eq (List.length (List.filter (fun (d : Nl.Diag.t) -> contains d.message "`mk` has") ds)) 1);
  (* a type declared only in a named sig is not linted (the body type is, once: the test above) *)
  Run.register "lint: sig-only type not linted" (fun () ->
    Run.eq (lcodes "(sig S (type t (record (a : bool) (b : bool))) (val f : (-> int int)))") []);
  Run.register "lint: unrefined-int names" (fun () ->
    List.iter (fun n -> Run.eq (n, Nl.Lint.name_matches n) (n, true)) [ "qty"; "unit_price"; "price_cents"; "count"; "Qty" ];
    List.iter (fun n -> Run.eq (n, Nl.Lint.name_matches n) (n, false)) [ "page"; "message"; "syntax"; "n"; "x"; "unitPrice"; "lineTotal"; "num"; "number"; "pos"; "offset"; "total"; "idx" ];
    Run.eq (List.length Nl.Lint.vocabulary) 20);
  Run.register "lint: unrefined-int record mix" (fun () ->
    let ds = lint_diags "(type t (record (qty : {q : int | (> q 0)}) (other : int)))" in
    Run.eq (List.map (fun (d : Nl.Diag.t) -> d.code) ds) [ "lint/unrefined-int" ];
    (* the declaration right after the name, so the 200-byte cap cannot cut it *)
    Run.eq (contains (List.hd ds).message "`other : int` (field of t) is unbounded") true;
    Run.eq (lcodes "(type t (record (a : int) (b : int)))") [];
    Run.eq (lcodes "(type t (record (price : int)))") [ "lint/unrefined-int" ];
    Run.eq (lcodes "(fn f ((qty : int) (x : int)) : int 0)") [ "lint/unrefined-int" ];
    Run.eq (List.map Nl.Diag.code (lint_diags ~strict:false "(type t (record (price : int)))")) [ "lint/unrefined-int" ]);
  Run.register "lint: unused-allow, an allow that suppresses nothing" (fun () ->
    Run.eq (lcodes ("(type settings (lint-allow bool-pair \"legacy\") " ^ seven_bools ^ ")")) [];
    Run.eq (lcodes ~strict:false ("(type settings (lint-allow bool-pair \"legacy\") " ^ seven_bools ^ ")")) [];
    (match lint_diags ~strict:false "(type t (lint-allow bool-pair \"stale\") (record (a : int)))" with
     | [ d ] ->
         Run.eq d.code "lint/unused-allow";
         Run.eq d.message "lint-allow bool-pair suppresses nothing here: remove it";
         Run.eq d.primary.span.start.line 1
     | ds -> failwith (Printf.sprintf "expected one lint, got %d" (List.length ds)));
    Run.eq (lcodes "(fn f ((a : int)) : int (lint-allow bool-pair \"r\") 0)") [ "lint/unused-allow" ];
    Run.eq (lcodes "(fn f ((a : bool) (b : bool)) : int (lint-allow bool-pair \"r\") 0)") [];
    Run.eq (lcodes "(val v : int (lint-allow unrefined-int \"r\") 1)") [ "lint/unused-allow" ];
    Run.eq (lcodes "(type t (record (name : string (lint-allow unrefined-int \"no-op\"))))") [ "lint/unused-allow" ];
    Run.eq (lcodes "(type t (record (qty : int (lint-allow unrefined-int \"r\"))))") [];
    Run.eq (List.mem "lint/unused-allow" (List.map Nl.Diag.code (Testlib.diags ~strict:true "(fn f () : int (lint-allow bool-pair \"r\") (+ 1 \"x\"))"))) false);
  Run.register "lint: lint-allow suppresses and counts" (fun () ->
    let src = "(type settings (lint-allow bool-pair \"legacy\") " ^ seven_bools ^ ")" in
    Run.eq (lcodes src) [];
    let a = Nl.Driver.analyse ~strict:true ~file:"t.nl" src in
    Run.eq a.trust.lint_allowed 1;
    Run.eq (lcodes "(type settings (lint-allow unrefined-int \"x\") (record (a : bool) (b : bool)))") [ "lint/bool-pair"; "lint/unused-allow" ];
    (* an allow that suppresses nothing is not counted, with or without --strict *)
    Run.eq (Nl.Driver.analyse ~strict:true ~file:"t.nl" "(type settings (lint-allow unrefined-int \"x\") (record (a : bool) (b : bool)))").trust.lint_allowed 0;
    Run.eq (Nl.Driver.analyse ~file:"t.nl" src).trust.lint_allowed 1;
    Run.eq (lcodes "(fn f ((a : bool) (b : bool)) : int (lint-allow bool-pair \"r\") 0)") [];
    let r = Nl.Expand.expand_program ~file:"t.nl" ~known_globals:[] ~module_name:"T"
        (Nl.Reader.read_string ~file:"t" "(type t (lint-allow nope \"r\") (record (a : int)))").tops in
    Run.eq (List.map Nl.Diag.code r.Nl.Expand.diags) [ "expand/bad-form" ];
    let d = List.hd r.Nl.Expand.diags in
    Run.eq d.message "`nope` is not a lint; see 10 §4";
    let m = (List.hd d.fixes).title in
    Run.eq (contains m "bool-pair" && contains m "unrefined-int") true);
  (* a lint-allow after the tydef is misplaced: the type's own parse/bad-form, whose shape names
     the accepted attribute position *)
  Run.register "lint: misplaced lint-allow is the type's bad-form" (fun () ->
    match Testlib.diags ~strict:true "(type t (record (a : bool) (b : bool)) (lint-allow bool-pair \"after\"))" with
    | [ d ] ->
        Run.eq d.code "parse/bad-form";
        Run.eq (contains d.message "malformed `type`") true;
        Run.eq (contains d.message "(lint-allow ..)*") true
    | ds -> failwith (Printf.sprintf "expected one diagnostic, got %d" (List.length ds)))

let strs = Run.eq

let init_fields () =
  let reg = Run.register in
  reg "lint: default fires on record field" (fun () -> strs (lcodes ~strict:false "(type t (record (qty : int)))") [ "lint/unrefined-int" ]);
  reg "lint: default silent on fn param" (fun () -> strs (lcodes ~strict:false "(fn f ((qty : int)) : int qty)") []);
  reg "lint: strict still fires on fn param" (fun () -> strs (lcodes "(fn f ((qty : int)) : int qty)") [ "lint/unrefined-int" ]);
  reg "lint: payload by constructor name does not hit" (fun () -> strs (lcodes "(type tok (| (Num int) Plus))") []);
  reg "lint: bool-pair payload still hits" (fun () -> strs (lcodes ~strict:false "(type face (| (Face bool bool)))") [ "lint/bool-pair" ]);
  reg "lint: dropped words" (fun () ->
    strs (lcodes "(type t (record (num : int) (pos : int) (offset : int) (total : int) (idx : int) (number : int)))") []);
  reg "lint: camelCase does not match" (fun () -> strs (lcodes "(type t (record (lineCount : int)))") []);
  reg "lint: word_ prefix matches" (fun () -> strs (lcodes "(type t (record (count_max : int)))") [ "lint/unrefined-int" ]);
  reg "lint: field-level allow suppresses and counts once" (fun () ->
    let a =
      Nl.Driver.analyse ~strict:false ~file:"t.nl"
        "(type t (record (qty : int (lint-allow unrefined-int \"free-form\")) (price : int (lint-allow unrefined-int \"x\")) (name : string (lint-allow unrefined-int \"no-op\"))))"
    in
    strs (List.map Nl.Diag.code a.diags) [ "lint/unused-allow" ];
    strs a.trust.lint_allowed 2);
  reg "lint: field-level allow on a bool field" (fun () ->
    let a = Nl.Driver.analyse ~strict:false ~file:"t.nl" "(type t (record (a : bool (lint-allow bool-pair \"r\")) (b : bool)))" in
    strs (List.map Nl.Diag.code a.diags) [];
    strs a.trust.lint_allowed 1);
  reg "lint: field-level allow only suppresses its own field" (fun () ->
    strs (lcodes ~strict:false "(type t (record (qty : int (lint-allow unrefined-int \"r\")) (price : int)))") [ "lint/unrefined-int" ]);
  reg "lint: field lint-allow beside deriver attributes" (fun () ->
    let a = Nl.Driver.analyse ~strict:false ~file:"t.nl" "(type t (record (qty : int (opaque) (lint-allow unrefined-int \"r\"))) (derive eq show))" in
    strs (List.map Nl.Diag.code a.diags) [];
    strs a.trust.lint_allowed 1);
  reg "lint: malformed field lint-allow" (fun () ->
    let r = Nl.Expand.expand_program ~file:"t.nl" ~known_globals:[] ~module_name:"T"
        (Nl.Reader.read_string ~file:"t" "(type t (record (a : int (lint-allow nope \"r\"))))").tops in
    strs (List.map Nl.Diag.code r.Nl.Expand.diags) [ "expand/bad-form" ];
    match Testlib.diags ~strict:false "(type t (record (a : int (lint-allow unrefined-int))))" with
    | [ d ] -> strs d.code "expand/bad-form"; strs (contains d.message "record field") true
    | ds -> failwith (Printf.sprintf "expected one diagnostic, got %d" (List.length ds)))

let init_prov () =
  let tmpdir files =
    let d = Testlib.temp_dir "nl-lint" "" in
    List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
    d
  in
  (* [nli] imported as [modname] by an otherwise empty program *)
  let req modname nli =
    (* the file's own types are declared: a bare lowercase name is a type variable (provenance-audit
       clause (e), 11 §6) *)
    let nli = if String.length nli >= 5 && String.sub nli 0 5 = "(type" then nli else "(type t opaque)\n(type request opaque)\n(type error opaque)\n" ^ nli in
    let d = tmpdir [ ("x.nli", nli) ] in
    let ds = snd (Testlib.run ~send:false ~file:(Filename.concat d "t.nl") (Printf.sprintf "(import %s (ocaml \"x.nli\"))\n" modname)) in
    List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/unmarked-request") ds
  in
  Run.register "lint: unmarked-request fires on a request-library val returning string" (fun () ->
    (match req "Http.Header" "(val get : (-> t string (option string)))" with
     | [ d ] -> Run.eq ~show:Fun.id d.message "`Http.Header.get` returns request-derived text as `string`; declare it `Req.text`"
     | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
    Run.eq (List.length (req "Cohttp_eio.Server" "(val path : (-> t string))")) 1;
    Run.eq (List.length (req "Uri" "(val query : (-> t (list (tuple string (list string)))))")) 1;
    Run.eq (List.length (req "Uri" "(val to-string : (-> t string))")) 1;
    Run.eq (List.length (req "Dream" "(val param : (-> t string (result string error)))")) 1;
    Run.eq (List.length (req "Http.Header" "(val get : (-> t string (option Req.text)))")) 0;
    Run.eq (List.length (req "Uri" "(val of-string : (-> Req.text t))")) 0;
    (* parameters may be string; other modules are not request libraries *)
    Run.eq (List.length (req "Mylib" "(val get : (-> t string (option string)))")) 0;
    Run.eq (List.length (req "Uri" "(val make : (-> string t))")) 0;
    (* through the file's own types (a record holding a string) *)
    Run.eq (List.length (req "Http.Header" "(type t opaque)\n(type hv (record (v : string)))\n(val getr : (-> t hv))")) 1;
    Run.eq (List.length (req "Http.Header" "(type t opaque)\n(type hv (record (v : Req.text)))\n(val getr : (-> t hv))")) 0;
    (* any string-like leaf, with the fix text per leaf *)
    Run.eq ~show:string_of_int (List.length (req "Cohttp.Request" "(val body : (-> request char))")) 1;
    (match req "Cohttp.Request" "(val body : (-> request Yojson.Safe.t))" with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message "`Cohttp.Request.body` returns request-derived text as `string`; declare it `Req.json`";
         Run.eq ~show:Fun.id (List.hd d.fixes).title "declare the result Req.json"
     | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
    (match req "Cohttp.Request" "(val body : (-> request Sexp.t))" with
     | [ d ] -> Run.eq ~show:Fun.id (List.hd d.fixes).title "declare the result Req.text"
     | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
    (* default on: fires without --strict, and is not suppressible *)
    let d = tmpdir [ ("x.nli", "(type t opaque)\n(val get : (-> t string))"); ("t.nl", "(import Http (ocaml \"x.nli\"))\n") ] in
    let a = Nl.Driver.analyse ~strict:false ~file:(Filename.concat d "t.nl") "(import Http (ocaml \"x.nli\"))\n" in
    Run.eq (List.map Nl.Diag.code (List.filter (fun (d : Nl.Diag.t) -> Nl.Diag.phase d = "lint") a.diags)) [ "lint/unmarked-request" ]);
  Run.register "lint: phantom-alias" (fun () ->
    let ph src = List.filter (fun c -> c = "lint/phantom-alias") (lcodes ~strict:false src) in
    (match lint_diags ~strict:false "(type (money p) int)" with
     | [ d ] ->
         Run.eq d.code "lint/phantom-alias";
         Run.eq ~show:Fun.id d.message "`p` is unused in an alias, so `(money a)` and `(money b)` are the same type; make `money` abstract in a `sig` to keep the index"
     | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
    Run.eq (ph "(type (pair2 a b) (tuple a a))") [ "lint/phantom-alias" ];
    Run.eq (ph "(type (box a) (list a))") [];
    Run.eq (ph "(type (box a) (record (n : int)))") [];
    Run.eq (ph "(type (box a) (| (B int)))") [];
    Run.eq (ph "(type (box a) (gadt (B ((n : int)) (box int))))") [];
    Run.eq (ph "(type (money p) (lint-allow phantom-alias \"index kept by convention\") int)") [];
    Run.eq (ph "(type (money p) (lint-allow bool-pair \"x\") int)") [ "lint/phantom-alias" ];
    let a = Nl.Driver.analyse ~strict:false ~file:"t.nl" "(type (money p) (lint-allow phantom-alias \"r\") int)" in
    Run.eq a.trust.lint_allowed 1)

let init_money () =
  let fm ?strict src = List.filter (fun c -> c = "lint/float-money") (lcodes ?strict src) in
  Run.register "lint: float-money" (fun () ->
    (match lint_diags ~strict:false "(type quote (record (price : float) (width : float)))" with
     | [ d ] ->
         Run.eq d.code "lint/float-money";
         Run.eq ~show:Fun.id d.message "`price : float` (field of quote) is a float: money and quantities carry no fact (06 §2.1); use `Decimal.ticks`, `Decimal.cents` or `Decimal.micros`";
         Run.eq (List.map (fun (f : Nl.Diag.fix) -> (f.kind, f.applicability)) d.fixes) [ (Some "rewrite_hint", Nl.Diag.Hint) ]
     | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
    Run.eq ~show:(String.concat ",") (fm ~strict:false "(fn f ((total : float)) : int 0)") [];
    Run.eq ~show:(String.concat ",") (fm ~strict:true "(fn f ((total : float)) : int 0)") [ "lint/float-money" ];
    Run.eq ~show:(String.concat ",") (fm ~strict:false "(type q (lint-allow float-money \"fixture\") (record (price : float)))") [];
    Run.eq ~show:(String.concat ",") (fm ~strict:false "(type q (record (price : float (lint-allow float-money \"fixture\"))))") [];
    let a = Nl.Driver.analyse ~strict:false ~file:"t.nl" "(type q (lint-allow float-money \"fixture\") (record (price : float)))" in
    Run.eq a.trust.lint_allowed 1;
    Run.eq ~show:(String.concat ",") (fm ~strict:false "(type Money float) (type q (record (price : Money)))") [ "lint/float-money" ];
    Run.eq ~show:(String.concat ",") (fm ~strict:false "(type money float) (type q (record (price : money)))") [ "lint/float-money" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type cents int) (type q (record (qty : cents)))") [ "lint/unrefined-int" ];
    Run.eq ~show:(String.concat ",") (fm ~strict:true "(module M (sig (val f : (-> (price : float) int))) (fn f ((price : float)) : int 0))") [ "lint/float-money" ];
    (let msg src = match Testlib.diags src |> List.filter (fun (d : Nl.Diag.t) -> d.code = "expand/bad-form") with d :: _ -> d.message | [] -> "" in
     Run.eq ~show:Fun.id (msg "(type q (lint-allow nonsense \"x\") (record (a : int)))") "`nonsense` is not a lint; see 10 §4";
     Run.eq ~show:Fun.id (msg "(type q (lint-allow float-money 3) (record (a : int)))")
       "malformed `lint-allow`: expected (lint-allow NAME \"reason\") on a type head, record field, fn or val; see 10 §4";
     (* the fix title still lists every name *)
     (match Testlib.diags "(type q (lint-allow nonsense \"x\") (record (a : int)))" |> List.filter (fun (d : Nl.Diag.t) -> d.code = "expand/bad-form") with
      | d :: _ -> Run.contains (List.hd d.fixes).title "(lint-allow unused-field \"reason\")"
      | [] -> failwith "no diag");
     Run.eq ~show:Fun.id (msg "(type q (lint-allow float-money \"x\") (record (a : int)))") "");
    Run.eq ~show:(String.concat ",") (fm ~strict:false "(type q (record (price : int)))") [];
    Run.eq ~show:(String.concat ",") (fm ~strict:false "(type q (record (unit_price : float) (pricey : float)))") [ "lint/float-money" ])

(* lint/float-time and lint/ambient-clock *)
let init_time () =
  let ft ?strict src = List.filter (fun c -> c = "lint/float-time") (lcodes ?strict src) in
  Run.register "lint: float_time_field" (fun () ->
    (match lint_diags ~strict:false "(type session (record (expires_at : float)))" with
     | [ d ] ->
         Run.eq d.code "lint/float-time";
         Run.eq ~show:Fun.id d.message
           "`expires_at : float` (field of session) is a bare number: no unit, zone or source; use `Instant.t` (a point) or `Duration.t` (a length)";
         Run.eq (List.map (fun (f : Nl.Diag.fix) -> (f.kind, f.applicability)) d.fixes) [ (Some "rewrite_hint", Nl.Diag.Hint) ]
     | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
    (* float-time takes the name from unrefined-int *)
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type t (record (created : int)))") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:false "(type t (record (created : int)))") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type t (record (at : Instant.t)))") [];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type t (record (seconds : int) (days : int)))") [];
    Run.eq ~show:(String.concat ",") (ft ~strict:false "(type stamp-f float)\n(type t (record (ts : stamp-f)))") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (ft ~strict:false "(type t (record (mtime : float) (deadline_ms : int) (updated : string)))")
      [ "lint/float-time"; "lint/float-time" ];
    (* money wins on a name in both lists *)
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type t (record (paid_at : float)))") [ "lint/float-money" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type t (record (paid_at : int)))") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(fn f ((due_at : int)) : int 0)") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type t (record (expires_at : float)))") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(fn f ((due_at : float)) : int 0)") [ "lint/float-money" ];
    Run.eq (List.length Nl.Lint.time_vocabulary) 21);
  Run.register "lint: float_time_param_strict" (fun () ->
    Run.eq ~show:(String.concat ",") (ft ~strict:false "(fn f ((timeout : float)) : int 0)") [];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(fn f ((timeout : float)) : int 0)") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(fn f ((ttl : int)) : int 0)") [ "lint/float-time" ];
    Run.eq ~show:(String.concat ",") (ft ~strict:true "(module M (sig (val f : (-> (since : float) int))) (fn f ((since : float)) : int 0))")
      [ "lint/float-time" ]);
  Run.register "lint: float_time_allow" (fun () ->
    let src = "(type q (lint-allow float-time \"legacy wire\") (record (expires_at : float)))" in
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true src) [];
    Run.eq (Nl.Driver.analyse ~strict:false ~file:"t.nl" src).trust.lint_allowed 1;
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(type q (record (at : float (lint-allow float-time \"wire\"))))") [];
    Run.eq ~show:(String.concat ",") (lcodes ~strict:true "(fn f ((timeout : float)) : int (lint-allow float-time \"x\") 0)") []);
  let tmpdir files =
    let d = Testlib.temp_dir "nl-lint" "" in
    List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
    d
  in
  let amb ?(strict = false) modname nli =
    let d = tmpdir [ ("x.nli", nli) ] in
    let ds = snd (Testlib.run ~strict ~send:false ~file:(Filename.concat d "t.nl") (Printf.sprintf "(import %s (ocaml \"x.nli\"))\n" modname)) in
    List.filter (fun (d : Nl.Diag.t) -> d.code = "lint/ambient-clock") ds
  in
  Run.register "lint: ambient_clock_nli" (fun () ->
    (match amb "Clock" "(val now : (-> unit float) (shim \"Unix.gettimeofday\"))" with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message "`now` binds `Unix.gettimeofday`, which reads the host clock, without `(effect ambient)`";
         Run.eq ~show:Fun.id (List.hd d.fixes).title "mark it, or take an `Eio.clock` and call `Eio.Clock.now`";
         Run.eq ~show:Fun.id (Filename.basename d.primary.span.file) "x.nli";
         Run.eq (List.map (fun (f : Nl.Diag.fix) -> f.kind) d.fixes) [ Some "rewrite_hint" ]
     | ds -> failwith (Printf.sprintf "expected one, got %d" (List.length ds)));
    Run.eq (List.length (amb ~strict:true "Clock" "(val now : (-> unit float) (shim \"Unix.gettimeofday\"))")) 1;
    Run.eq (List.length (amb "Clock" "(val now : (-> unit float) (shim \"Unix.gettimeofday\") (effect ambient))")) 0;
    Run.eq (List.length (amb "Unix" "(val gmtime : (-> float float) (shim \"Unix.gmtime\"))")) 0;
    (* the message stays within 160 bytes for a long name, clipped by the lint itself *)
    let long = String.make 70 'n' in
    (match amb "Clock" (Printf.sprintf "(val %s : (-> unit int) (shim \"Ptime_clock.current_tz_offset_s\"))" long) with
     | [ d ] ->
         Run.eq ~show:string_of_int (min 160 (String.length d.message)) (String.length d.message);
         Run.eq (String.ends_with ~suffix:"`(effect ambient)`" d.message) true;
         Run.contains d.message "Ptime_clock.current_tz_offset_s"
     | ds -> failwith (Printf.sprintf "long: expected one, got %d" (List.length ds)));
    (* no shim: the import path plus the name, - read as _ *)
    Run.eq (List.length (amb "Unix" "(val time : (-> unit float))")) 1;
    Run.eq (List.length (amb "Mtime_clock" "(val elapsed : (-> unit int))")) 1;
    Run.eq (List.length (amb "Ptime_clock" "(val now-d-ps : (-> unit int))")) 1;
    Run.eq (List.length (amb "Unix" "(val gmtime : (-> float float))")) 0;
    (* a dotless shim is read under its import's path (Env.nli_checked_ml_name) *)
    Run.eq (List.length (amb "Unix" "(val wall : (-> unit float) (shim \"time\"))")) 1;
    Run.eq (List.length (amb "Unix" "(val wall : (-> float float) (shim \"gmtime\"))")) 0;
    (* a dotted item keeps its submodule, [Stdlib.Sys.time], not [Stdlib.time] *)
    Run.eq (List.length (amb "Stdlib" "(val Sys.wall : (-> unit float) (shim \"time\"))")) 1;
    Run.eq (List.length (amb "Stdlib" "(val Sys.cpu : (-> unit float) (shim \"argv_len\"))")) 0;
    (* a target is normalised first, a leading Stdlib. dropped and UnixLabels read as Unix *)
    List.iter
      (fun (m, nli) ->
        (match amb m nli with
         | [ _ ] -> ()
         | ds -> failwith (Printf.sprintf "%s: expected one, got %d" nli (List.length ds)));
        Run.eq (List.length (amb m (String.sub nli 0 (String.length nli - 1) ^ " (effect ambient))"))) 0)
      [ ("Clock", "(val wall : (-> unit float) (shim \"Stdlib.Sys.time\"))");
        ("Clock", "(val wall : (-> unit float) (shim \"UnixLabels.gettimeofday\"))");
        ("Clock", "(val wall : (-> unit float) (shim \"UnixLabels.time\"))");
        ("Clock", "(val wall : (-> unit float) (shim \"Stdlib.Unix.time\"))");
        ("UnixLabels", "(val gettimeofday : (-> unit float))") ];
    (match amb "Clock" "(val wall : (-> unit float) (shim \"UnixLabels.gettimeofday\"))" with
     | [ d ] -> Run.contains d.message "`UnixLabels.gettimeofday`"
     | _ -> failwith "UnixLabels message");
    Run.eq (List.length (amb "Clock" "(val g : (-> float float) (shim \"UnixLabels.gmtime\"))")) 0;
    (* the e2e binding already carries the attribute *)
    let unix = In_channel.with_open_bin (Filename.concat (Run.repo_root ()) "nl/tests/e2e/import-unix/unix.nli") In_channel.input_all in
    Run.eq (List.length (amb "Unix" unix)) 0)

let init () =
  init ();
  init_fields ();
  init_prov ();
  init_money ();
  init_time ()

(* an allow with an empty reason is refused, so it neither suppresses nor counts *)
let () =
  Run.register "lint: (lint-allow NAME \"\") is refused: a reason is required" (fun () ->
    List.iter
      (fun src ->
        match List.filter Nl.Diag.is_error (Testlib.diags ~strict:true src) with
        | [ d ] -> Run.eq d.code "parse/bad-form"; Run.eq d.message "a reason is required"
        | ds -> failwith (Printf.sprintf "expected one error, got %d" (List.length ds)))
      [ "(fn f ((a : bool) (b : bool)) : int (lint-allow bool-pair \"\") 0)"; "(type t (lint-allow bool-pair \"\") (record (a : bool) (b : bool)))";
        "(type t (record (a : int (lint-allow unrefined-int \"\"))))" ])
