(* the (target ocaml|melange) .nli attribute, the prelude module Ui (program, fx, slot, sub, nodes, Test)
   and its checks from nl: a counter program, the once Test handle, the opaque response, the refined every,
   the core and full vocab pages. *)

let show = String.concat ","
let codes = Testlib.codes
let clean src = Run.eq ~show (codes src) []
let read path = In_channel.with_open_bin path In_channel.input_all

let parse src = Nl.Nli.parse ~prelude:false ~file:"x.nli" src

let attrs_of_one src =
  match parse src with
  | Ok [ NVal { attrs; _ } ] | Ok [ NType { attrs; _ } ] -> attrs
  | Ok _ -> failwith "expected one item"
  | Error ds -> failwith ("parse: " ^ show (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds))

let parse_error src =
  match parse src with
  | Ok _ -> failwith ("expected a parse error: " ^ src)
  | Error (d :: _) -> (d.code, d.message)
  | Error [] -> failwith "empty error"

let has hay needle = try ignore (Str.search_forward (Str.regexp_string needle) hay 0); true with Not_found -> false

(* the counter program: init, update (Inc, Dec, a load keyed by its URL's hash, its settle), view, subs *)
let counter =
  "(type msg (| Inc Dec (Fetch Url.t) (Loaded int (Outcome.t Ui.response Ui.error))))\n\
   (type world (record (n : int) (s : (Ui.slot int string))))\n\
   (fn init ((u : unit)) : (tuple world (list (Ui.fx msg))) (tuple {n 0 s Ui.Idle} []))\n\
   (fn parse ((r : Ui.response)) : (result string string) (Ok (Int.to_string (Ui.status-of r))))\n\
   (fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg)))\n\
  \  (match m\n\
  \    (Inc (tuple {w with n (+ (. w n) 1)} []))\n\
  \    (Dec (tuple {w with n (- (. w n) 1)} []))\n\
  \    ((Fetch u)\n\
  \      (match (Ui.load (. w s) (Hash.finish (Hash.fold-string Hash.init (Url.to-string u))) (Ui.request u) (lambda ((k : int) (o : (Outcome.t Ui.response Ui.error))) (Loaded k o)))\n\
  \        ((tuple s f) (tuple {w with s s} [f]))))\n\
  \    ((Loaded k o) (tuple {w with s (Ui.settle (. w s) k o parse)} []))))\n\
   (fn view ((w : world)) : (Ui.node msg)\n\
  \  (Ui.el \"div\" [] [(Ui.el \"button\" [(Ui.id \"inc\") (Ui.on-click Inc)] [(Ui.text \"+\")]) (Ui.text (Int.to_string (. w n)))]))\n\
   (fn subs ((w : world)) : (list (Ui.sub msg)) [])\n\
   (fn program ((u : unit)) : (Ui.program world msg) (Ui.make ~init:init ~update:update ~view:view ~subs:subs))\n"

let init () =
  Run.register "ui-nl: target parses" (fun () ->
    Run.eq (List.mem (Nl.Nli.Target "melange") (attrs_of_one "(val f : (-> int int) (shim \"X.f\") (pure) (target melange))\n")) true;
    Run.eq (List.mem (Nl.Nli.Target "ocaml") (attrs_of_one "(type t opaque (shim \"X.t\") (target ocaml))\n")) true;
    Run.eq ~show:Fun.id (fst (parse_error "(val f : (-> int int) (shim \"X.f\") (target web))\n")) "parse/bad-form";
    let code, msg = parse_error "(val f : (-> int int) (shim \"X.f\") (target melange) (pure))\n" in
    Run.eq ~show:Fun.id code "parse/bad-form";
    Run.eq ~show:Fun.id msg "attributes out of order or repeated");

  Run.register "ui-nl: type target stored" (fun () ->
    let root = Nl.Env.prelude () in
    let ui = Hashtbl.find root.modules "Ui" in
    let td m n = (Hashtbl.find m.Nl.Env.types n).Nl.Env.ttarget in
    let sh = function None -> "None" | Some s -> s in
    Run.eq ~show:sh (td ui "env") (Some "melange");
    Run.eq ~show:sh (td (Hashtbl.find ui.modules "Test") "t") (Some "ocaml");
    Run.eq ~show:sh (td ui "slot") None);

  Run.register "ui-nl: prelude loads" (fun () ->
    let src = match List.assoc_opt "Ui" Nl.Nli.prelude_files with Some s -> s | None -> failwith "no prelude Ui" in
    List.iter (fun n -> if not (has src ("(val " ^ n ^ " ")) then failwith ("Ui lacks " ^ n)) [ "make"; "load"; "settle"; "Test.start" ];
    let root = Nl.Env.prelude () in
    let ht = Hashtbl.find root.modules "Hashtbl" in
    Run.eq (List.mem (Nl.Nli.Target "ocaml") (Hashtbl.find ht.values "fold").attrs) true;
    Run.eq (List.mem (Nl.Nli.Target "ocaml") (Hashtbl.find ht.values "iter").attrs) true;
    (* the text hash folds are lifted with Hash, their values per target *)
    Run.eq (List.mem (Nl.Nli.Target "ocaml") (Hashtbl.find (Hashtbl.find root.modules "Req").values "hash-fold-text").attrs) false;
    Run.eq (List.mem (Nl.Nli.Target "ocaml") (Hashtbl.find (Hashtbl.find root.modules "Html").values "hash-fold-t").attrs) false;
    Run.eq (List.mem (Nl.Nli.Target "ocaml") (Hashtbl.find (Hashtbl.find root.modules "Url").values "hash-fold-t").attrs) false);

  Run.register "ui-nl: program checks" (fun () ->
    clean counter;
    clean
      (counter
     ^ "(fn run ((u : unit)) : string\n\
       \  (let ((t0 (Ui.Test.start (program ())))\n\
       \        (t1 (Ui.Test.send t0 Inc))\n\
       \        (h (Ui.Test.html t1)))\n\
       \    (do (Ui.Test.stop t1) h)))\n\
        (test \"counter\" (= (run ()) \"<div><button id=\\\"inc\\\">+</button>1</div>\"))\n");
    (* a missing arm is still refused *)
    Run.eq ~show (List.sort_uniq compare (codes (Str.global_replace (Str.regexp_string "    (Dec (tuple {w with n (- (. w n) 1)} []))\n") "" counter)))
      [ "total/nonexhaustive" ]);

  Run.register "ui-nl: test handle once" (fun () ->
    let pre = counter in
    Run.eq ~show
      (codes (pre ^ "(fn r ((t0 : (Ui.Test.t world msg))) : string\n  (let ((t1 (Ui.Test.send t0 Inc)) (t2 (Ui.Test.send t0 Inc))) (do (Ui.Test.stop t1) (Ui.Test.stop t2) \"\")))\n"))
      [ "once/reused" ];
    clean (pre ^ "(fn r ((t0 : (Ui.Test.t world msg))) : string\n  (let ((t1 (Ui.Test.send t0 Inc))) (let ((h (Ui.Test.html t1))) (do (Ui.Test.stop t1) h))))\n");
    Run.eq ~show
      (codes (pre ^ "(fn r ((t0 : (Ui.Test.t world msg))) : string\n  (let ((t1 (Ui.Test.send t0 Inc))) (let ((h (Ui.Test.html t1))) h)))\n"))
      [ "once/dropped" ];
    let file = Filename.concat (Run.repo_root ()) "nl/tests/unit/ui/refused-test-reused.nl" in
    Run.eq ~show (codes (read file)) [ "once/reused" ]);

  Run.register "ui-nl: response opaque" (fun () ->
    Run.eq ~show (codes "(fn f ((r : Ui.response)) : int (. r status))\n") [ "type/missing-field" ];
    clean "(fn f ((u : unit)) : int (Ui.status-of (Ui.Test.response 200 (Req.of-string \"x\"))))\n");

  Run.register "ui-nl: every 0 refused" (fun () ->
    let pre = "(type msg (| Tick))\n" in
    Run.eq ~show
      (List.sort_uniq compare (Testlib.refine_codes (pre ^ "(fn s ((u : unit)) : (Ui.sub msg) (Ui.every 0 (lambda ((n : Ui.now)) Tick)))\n")))
      [ "refine/precondition" ];
    Run.eq ~show
      (List.sort_uniq compare (Testlib.refine_codes (pre ^ "(fn s ((u : unit)) : (Ui.sub msg) (Ui.every 1000 (lambda ((n : Ui.now)) Tick)))\n")))
      [];
    Run.eq ~show
      (List.sort_uniq compare (Testlib.refine_codes (pre ^ "(fn s ((u : unit)) : (Ui.fx msg) (Ui.delay -1 Tick))\n")))
      [ "refine/precondition" ]);

  Run.register "ui-nl: core page" (fun () ->
    Run.eq ~show:Fun.id (Nl_rt.Sha256.hex Nl.Vocab_core.text)
      "33a3a6f12cba0ee213b4d61a37fbefc3d42b36224a574f6f6c4cf75f6890d09c");

  Run.register "ui-nl: full page" (fun () ->
    let j = Yojson.Safe.to_string (Nl.Tools.bindings_json ()) in
    List.iter (fun n -> if not (has j ("\"" ^ n ^ "\"")) then failwith ("full page lacks " ^ n)) [ "Ui.make"; "Ui.Test.start"; "Ui.load" ]);

  (* ---------- diagnostics over Ui programs ---------- *)
  let diags src = Testlib.diags src in
  let msgs_of code src = List.filter_map (fun (d : Nl.Diag.t) -> if d.code = code then Some d.message else None) (diags src) in
  let hdr = "(type msg (| Tick))\n" in

  Run.register "ui-target: run refused" (fun () ->
    let file = Filename.concat (Run.repo_root ()) "nl/tests/unit/ui/refused-target.nl" in
    let ms = msgs_of "emit/target-unsupported" (read file) in
    (* main's Ui.env parameter is emit/target-main; Ui.run stays emit/target-unsupported *)
    Run.eq ~show (codes (read file)) [ "emit/target-main"; "emit/target-unsupported" ];
    Run.eq ~show ms [ "`Ui.run` needs `--target melange`; under the ocaml target, run the program with `Ui.Test`" ];
    Run.eq ~show (msgs_of "emit/target-main" (read file))
      [ "`main` takes `Ui.env` only under `--target melange`; an ocaml program's `main` takes `Eio.env`" ];
    Run.eq ~show (Testlib.codes ~target:Nl.Target.Melange (read file)) []);

  Run.register "ui-target: env type refused" (fun () ->
    (* a Ui.env parameter of any fn but a top-level main (that one is emit/target-main) *)
    let src = "(fn start ((env : Ui.env)) : unit (let ((_ env)) ()))\n" in
    Run.eq ~show (codes src) [ "emit/target-unsupported" ];
    Run.eq ~show (msgs_of "emit/target-unsupported" src) [ "`Ui.env` is the melange target's capability root; an ocaml program's root is `Eio.env`" ];
    let main = "(fn main ((env : Ui.env)) : unit (let ((_ env)) ()))\n" in
    Run.eq ~show (codes main) [ "emit/target-main" ];
    Run.eq ~show (msgs_of "emit/target-unsupported" main) [];
    (* another melange val: the generic message *)
    Run.eq ~show (msgs_of "emit/target-unsupported" "(fn f ((e : Ui.env)) : int (List.length (Ui.query e)))\n")
      [ "`Ui.env` is the melange target's capability root; an ocaml program's root is `Eio.env`";
        "`Ui.query` needs `--target melange`" ]);

  Run.register "ui-target: ocaml items allowed" (fun () ->
    clean
      (counter
     ^ "(fn run ((u : unit)) : string\n\
       \  (let ((t0 (Ui.Test.start (program ()))) (t1 (Ui.Test.send t0 Inc)) (h (Ui.Test.html t1))) (do (Ui.Test.stop t1) h)))\n\
        (fn total ((h : (Hashtbl.t string int))) : int (Hashtbl.fold (lambda ((k : string) (v : int) (a : int)) (+ a v)) h 0))\n"));

  Run.register "ui-target: message length" (fun () ->
    let all = msgs_of "emit/target-unsupported" (read (Filename.concat (Run.repo_root ()) "nl/tests/unit/ui/refused-target.nl"))
      @ msgs_of "emit/target-unsupported" "(fn f ((e : Ui.env)) : int (List.length (Ui.query e)))\n" in
    List.iter (fun m -> if String.length m > 160 then failwith ("too long: " ^ m)) all;
    Run.eq (all <> []) true);

  Run.register "ui-target: type item target" (fun () ->
    Run.eq ~show:Fun.id (fst (parse_error "(type t opaque (shim \"X.t\") (target web))\n")) "parse/bad-form");

  Run.register "ui-cmp: handles" (fun () ->
    List.iter
      (fun (ty, name) ->
        let src = Printf.sprintf "(fn f ((a : %s) (b : %s)) : bool (= a b))\n" ty ty in
        Run.eq ~show (codes src) [ "type/not-comparable" ];
        match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/not-comparable") (diags src) with
        | d :: _ ->
            Run.eq (has d.message ("the Ui value type Ui." ^ name)) true;
            Run.eq (has (List.hd d.fixes).title "compare the world's data, not UI values") true
        | [] -> failwith "none")
      [ ("(Ui.node unit)", "node"); ("(Ui.fx unit)", "fx"); ("Ui.request", "request"); ("Ui.now", "now"); ("Ui.response", "response"); ("Ui.form", "form") ]);

  let key_src key_ty ~settle =
    let call =
      if settle then "(Ui.settle s k o (lambda ((r : Ui.response)) (Ok \"x\")))"
      else "(Ui.load s k (Ui.request u) (lambda ((kk : " ^ key_ty ^ ") (o : (Outcome.t Ui.response Ui.error))) Tick))"
    in
    hdr ^ Printf.sprintf "(fn f ((s : (Ui.slot %s string)) (k : %s) (u : Url.t) (o : (Outcome.t Ui.response Ui.error))) : unit\n  (match %s (_ ())))\n" key_ty key_ty call
  in
  Run.register "ui-cmp: key positions" (fun () ->
    let load = key_src "(-> int int)" ~settle:false in
    Run.eq ~show (codes load) [ "type/not-comparable" ];
    Run.eq (List.exists (fun m -> has m "Ui.load cannot compare values of type" && has m "a function type") (msgs_of "type/not-comparable" load)) true;
    let st = key_src "(-> int int)" ~settle:true in
    Run.eq ~show (codes st) [ "type/not-comparable" ];
    Run.eq (List.exists (fun m -> has m "Ui.settle cannot compare") (msgs_of "type/not-comparable" st)) true;
    let once_src =
      "(type tok once (| Tok))\n" ^ key_src "tok" ~settle:false
    in
    let ms = msgs_of "type/not-comparable" once_src in
    Run.eq (List.exists (fun m -> has m "Ui.load cannot compare values of type tok: it contains the once type tok") ms) true;
    List.iter (fun ty -> Run.eq (List.mem "type/not-comparable" (codes (key_src ty ~settle:false))) false)
      [ "int"; "(tuple int string)" ];
    Run.eq (List.mem "type/not-comparable" (codes ("(type rk (record (a : int) (b : string)))\n" ^ key_src "rk" ~settle:false))) false);

  Run.register "ui-hint: string href" (fun () ->
    let fix src =
      match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/mismatch") (diags src) with
      | d :: _ -> (List.hd d.fixes).title
      | [] -> failwith ("no mismatch: " ^ src)
    in
    Run.eq (has (fix "(fn f ((u : unit)) : (Ui.attr unit) (Ui.href \"https://x\"))\n") "a URL comes from") true;
    Run.eq (has (fix "(fn f ((u : unit)) : (Ui.node unit) (Ui.html \"<b>\"))\n") "`Html.raw` is counted") true;
    Run.eq (has (fix "(fn f ((u : unit)) : (Ui.node unit) (Ui.text (Req.of-string \"x\")))\n") "`Ui.text-req`") true;
    Run.eq (has (fix "(fn f ((u : unit)) : Ui.request (Ui.request \"/x\"))\n") "a URL comes from") true);

  Run.register "ui-hint: html.raw counted once" (fun () ->
    let src = "(fn view ((u : unit)) : (Ui.node unit) (Ui.html (Html.raw \"<b>Members</b>\")))\n" in
    clean src;
    match Testlib.run ~file:"test.nl" src with
    | Some t, _ -> Run.eq (List.length (Nl.Trust.provenance_sites t)) 1
    | None, _ -> failwith "no tast");

  Run.register "ui-reserved: ui.nl" (fun () ->
    match Nl.Emit_file.module_name_reserved ~file:"ui.nl" "Ui" with
    | Some d -> Run.eq ~show:Fun.id d.code "emit/module-name-reserved"
    | None -> failwith "Ui not reserved");

  (* property bodies and named sigs are scanned *)
  Run.register "ui-target: property and sig" (fun () ->
    let prop = "(fn ok ((n : int)) : int n)\n(property \"p\" ((n Gen.int)) (let ((f (lambda ((e : Ui.env)) (Ui.hash e)))) (= n n)))\n" in
    Run.eq (List.mem "emit/target-unsupported" (codes prop)) true;
    Run.eq (List.exists (fun m -> has m "`Ui.hash` needs `--target melange`") (msgs_of "emit/target-unsupported" prop)) true;
    let sg = "(fn ok ((n : int)) : int n)\n(sig S (val go : (-> Ui.env unit)))\n" in
    Run.eq ~show (codes sg) [ "emit/target-unsupported" ]);

  (* a header name comes from the server, so it is Req.text too *)
  Run.register "ui-hint: header names are request text" (fun () ->
    clean "(fn f ((r : Ui.response)) : (list (tuple Req.text Req.text)) (Ui.headers-of r))\n";
    Run.eq ~show (codes "(fn f ((r : Ui.response)) : (list (tuple string Req.text)) (Ui.headers-of r))\n") [ "type/mismatch" ]);

  Run.register "ui-target: gadt component" (fun () ->
    let src = "(type box once (gadt (Mk ((e : Ui.env)) box)))\n" in
    Run.eq ~show (codes src) [ "emit/target-unsupported" ];
    Run.eq ~show (msgs_of "emit/target-unsupported" src) [ "`Ui.env` is the melange target's capability root; an ocaml program's root is `Eio.env`" ]);

  Run.register "ui-cmp: remaining abstract types" (fun () ->
    (* Ui.env is once, so two cannot be compared in a body without a reuse error; it is covered by the type list *)
    List.iter
      (fun (ty, name) ->
        let src = Printf.sprintf "(fn f ((a : %s) (b : %s)) : bool (= a b))\n" ty ty in
        Run.eq (List.mem "type/not-comparable" (codes src)) true;
        match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/not-comparable") (diags src) with
        | d :: _ -> Run.eq (has d.message ("the Ui value type " ^ name)) true
        | [] -> failwith "none")
      [ ("(Ui.sub unit)", "Ui.sub"); ("(Ui.attr unit)", "Ui.attr"); ("(Ui.program int unit)", "Ui.program"); ("(Ui.Test.t int unit)", "Ui.Test.t") ]);

  (* a partial Ui.load or Ui.settle hides the key from the hook, so it is refused *)
  Run.register "ui-cmp: partial load and settle" (fun () ->
    let part call =
      hdr ^ "(fn f ((s : (Ui.slot int string)) (u : Url.t)) : unit\n  (let ((ld " ^ call ^ ")) ()))\n"
    in
    let load = part "(Ui.load s)" and settle = part "(Ui.settle s)" in
    Run.eq ~show (codes load) [ "type/not-comparable" ];
    Run.eq ~show (codes settle) [ "type/not-comparable" ];
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/not-comparable") (diags load) with
     | [ d ] ->
         Run.eq ~show:Fun.id d.message "Ui.load cannot compare values of type int: it contains a key the call does not supply (a partial application)";
         Run.eq ~show:Fun.id (List.hd d.fixes).title "apply `Ui.load` to the slot and the key in one call"
     | _ -> failwith "one diagnostic");
    (match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/not-comparable") (diags settle) with
     | [ d ] -> Run.eq ~show:Fun.id (List.hd d.fixes).title "apply `Ui.settle` to the slot and the key in one call"
     | _ -> failwith "one diagnostic");
    (* two arguments or more: the ordinary hook *)
    Run.eq ~show (codes (part "(Ui.load s 1)")) []);

  Run.register "ui-cmp: tuple key with a node" (fun () ->
    let src = key_src "(tuple int (Ui.node unit))" ~settle:false in
    Run.eq (List.exists (fun m -> has m "Ui.load cannot compare values of type" && has m "Ui value type Ui.node") (msgs_of "type/not-comparable" src)) true);

  Run.register "ui-hint: unrelated mismatch" (fun () ->
    match List.filter (fun (d : Nl.Diag.t) -> d.code = "type/mismatch") (diags "(fn f ((x : int)) : string x)\n") with
    | d :: _ ->
        let t = (List.hd d.fixes).title in
        List.iter (fun n -> Run.eq (has t n) false) [ "a URL comes from"; "Html.raw"; "Ui.text-req" ]
    | [] -> failwith "no mismatch");

  (* ---------- attribute and element checks ---------- *)
  let wrap body = hdr ^ "(fn v ((xs : (list (Ui.node msg)))) : (Ui.node msg)\n  " ^ body ^ ")\n" in
  let only code src = Run.eq ~show (codes src) [ code ] in
  let one_msg code src =
    match msgs_of code src with [ m ] -> m | ms -> failwith (Printf.sprintf "%d %s messages: %s" (List.length ms) code (show ms))
  in

  Run.register "ui-check: clean" (fun () ->
    clean
      (wrap
         "(Ui.el \"div\" [(Ui.attr \"title\" \"t\") (Ui.attr \"aria-label\" \"l\") (Ui.data \"row-id\" \"1\")]\n\
         \  [(Ui.el \"p\" [] xs) (Ui.el \"button\" [] []) (Ui.el \"input\" [] []) (Ui.el \"a\" [] [])])"));

  Run.register "ui-check: tag" (fun () ->
    let src = wrap "(Ui.el \"script\" [] [])" in
    only "ui/tag-name" src;
    Run.eq ~show:Fun.id (one_msg "ui/tag-name" src)
      "`script` is not an allowed element: script iframe object embed base link meta are excluded; others need a sibling `.ml`";
    let nonlit = "the tag must be a string literal: `Ui.el` checks it against the element list" in
    let src = wrap "(let ((t \"div\")) (Ui.el t [] []))" in
    only "ui/tag-name" src;
    Run.eq ~show:Fun.id (one_msg "ui/tag-name" src) nonlit;
    (* a partial application with a non-literal tag, and a bare reference *)
    let src = wrap "(let ((t \"p\")) (Ui.el \"div\" [] (List.map (Ui.el t []) [xs])))" in
    Run.eq ~show:Fun.id (one_msg "ui/tag-name" src) nonlit;
    let src = hdr ^ "(fn mk ((u : unit)) : (-> string (list (Ui.attr msg)) (list (Ui.node msg)) (Ui.node msg)) Ui.el)\n" in
    Run.eq ~show:Fun.id (one_msg "ui/tag-name" src) nonlit;
    (* a partial application with a literal tag is clean *)
    clean (wrap "(Ui.el \"div\" [] (List.map (Ui.el \"p\" []) [xs]))"));

  Run.register "ui-check: attr" (fun () ->
    let m n = one_msg "ui/attr-name" (wrap (Printf.sprintf "(Ui.el \"div\" [(Ui.attr \"%s\" \"x\")] [])" n)) in
    only "ui/attr-name" (wrap "(Ui.el \"div\" [(Ui.attr \"href\" \"x\")] [])");
    Run.eq ~show:Fun.id (m "href") "`href` is not a plain attribute: use `Ui.href` with a `Url.t`";
    Run.eq ~show:Fun.id (m "onclick") "`onclick` is not a plain attribute: event handlers are `Ui.on-\xe2\x80\xa6` attributes";
    Run.eq ~show:Fun.id (m "style") "`style` is not a plain attribute: styles are out of scope; use `Ui.class`";
    Run.eq ~show:Fun.id (m "class") "`class` is not a plain attribute: use `Ui.class`";
    Run.eq ~show:Fun.id (m "zzz") "`zzz` is not a plain attribute: it is not in the attribute list; an attribute outside it needs a sibling `.ml`";
    Run.eq ~show:Fun.id
      (one_msg "ui/attr-name" (wrap "(let ((n \"title\")) (Ui.el \"div\" [(Ui.attr n \"x\")] []))"))
      "the attribute name must be a string literal: `Ui.attr` checks it against the attribute list";
    Run.eq ~show:Fun.id (one_msg "ui/attr-name" (wrap "(Ui.el \"div\" [(Ui.data \"Row\" \"1\")] [])"))
      "`Row` is not a data attribute name: lowercase letters, digits and `-`";
    Run.eq (List.length (msgs_of "ui/attr-name" (wrap "(let ((n \"row\")) (Ui.el \"div\" [(Ui.data n \"1\")] []))"))) 1);

  (* selected is a property, so a raw selected attribute is refused *)
  Run.register "ui-check: ui/attr-name on Ui.attr \"selected\"" (fun () ->
    let src = wrap "(Ui.el \"option\" [(Ui.attr \"selected\" \"\")] [])" in
    only "ui/attr-name" src;
    Run.eq ~show:Fun.id (one_msg "ui/attr-name" src) "`selected` is not a plain attribute: use `Ui.selected` on the option, or `Ui.select`";
    clean (wrap "(Ui.el \"option\" [(Ui.selected true)] [])");
    clean (wrap "(Ui.select [(Ui.attr \"name\" \"s\")] \"pick\" [(tuple \"a\" \"A\")] (Some \"a\"))"));

  (* `aria-` alone is not an accepted attribute prefix *)
  Run.register "ui-check: aria prefix alone" (fun () ->
    let src = wrap "(Ui.el \"div\" [(Ui.attr \"aria-\" \"x\")] [])" in
    only "ui/attr-name" src;
    Run.eq ~show:Fun.id (one_msg "ui/attr-name" src) "`aria-` needs a name after the prefix, e.g. `aria-label`";
    clean (wrap "(Ui.el \"div\" [(Ui.attr \"aria-label\" \"x\")] [])"));

  Run.register "ui-check: message length" (fun () ->
    let long = String.make 300 'x' in
    let ms =
      msgs_of "ui/tag-name" (wrap (Printf.sprintf "(Ui.el \"%s\" [] [])" long))
      @ msgs_of "ui/attr-name" (wrap (Printf.sprintf "(Ui.el \"div\" [(Ui.attr \"%s\" \"x\") (Ui.data \"%s\" \"x\")] [])" long (String.uppercase_ascii long)))
    in
    Run.eq (List.length ms) 3;
    List.iter (fun m -> if String.length m > 160 then failwith ("too long: " ^ m)) ms);

  (* ---------- Ui roots and reachability ---------- *)
  let typed src = Testlib.tast_file ~name:"test" src in
  let ui_prog =
    "(type msg (| Inc))\n\
     (type world (record (n : int)))\n\
     (type cfg (record (k : int)))\n\
     (fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (tuple w []))\n\
     (fn view-with ((c : cfg) (w : world)) : (Ui.node msg) (Ui.text \"x\"))\n\
     (fn subs ((w : world)) : (list (Ui.sub msg)) [])\n\
     (fn program ((c : cfg)) : (Ui.program world msg)\n\
    \  (let ((s subs)) (Ui.make ~init:(lambda ((u : unit)) (tuple {n 0} [])) ~update:update ~view:(view-with c) ~subs:s)))\n"
  in

  Run.register "ui-check: roots" (fun () ->
    let rs = Nl.Ui_roots.roots (typed ui_prog) in
    let role = function Nl.Ui_roots.Init -> "init" | Update -> "update" | View -> "view" | Subs -> "subs" in
    Run.eq ~show (List.map (fun (r : Nl.Ui_roots.root) -> role r.role) rs) [ "init"; "update"; "view" ];
    Run.eq ~show (List.map (fun (r : Nl.Ui_roots.root) -> show r.fns) rs) [ ""; "update"; "view-with" ];
    Run.eq ~show (List.map (fun (r : Nl.Ui_roots.root) -> string_of_bool (r.lambda <> None)) rs) [ "true"; "false"; "false" ];
    Run.eq ~show
      (List.map (fun (r : Nl.Ui_roots.root) -> match r.action with Some t -> Nl.Ty.to_string t | None -> "-") rs)
      [ "-"; "msg"; "-" ]);

  Run.register "ui-check: action types" (fun () ->
    let src =
      "(type field-msg (| Set))\n\
       (type auth-msg (| Login (Field field-msg)))\n\
       (type other (| O))\n\
       (type action (| (Auth auth-msg) Save (Keep (option other))))\n\
       (type world (record (n : int)))\n\
       (fn update ((w : world) (a : action)) : (tuple world (list (Ui.fx action))) (tuple w []))\n\
       (fn view ((w : world)) : (Ui.node action) (Ui.text \"x\"))\n\
       (fn program ((u : unit)) : (Ui.program world action)\n\
      \  (Ui.make ~init:(lambda ((u : unit)) (tuple {n 0} [])) ~update:update ~view:view ~subs:(lambda ((w : world)) [])))\n"
    in
    let f = typed src in
    let ps = Nl.Ui_roots.action_types f (Nl.Lint.decl_of f) in
    Run.eq ~show (List.map Nl.Ty.path_to_string ps) [ "action"; "auth-msg"; "field-msg"; "other" ]);

  Run.register "ui-check: reached" (fun () ->
    let src =
      "(type msg (| Inc))\n\
       (type world (record (n : int)))\n\
       (fn helper ((n : int)) : int (+ n 1))\n\
       (fn auth-update ((w : world)) : world {w with n (helper (. w n))})\n\
       (fn update ((w : world) (m : msg)) : (tuple world (list (Ui.fx msg))) (tuple (auth-update w) []))\n\
       (fn report ((w : world)) : int (helper (. w n)))\n\
       (fn view ((w : world)) : (Ui.node msg) (Ui.text \"x\"))\n\
       (fn program ((u : unit)) : (Ui.program world msg)\n\
      \  (Ui.make ~init:(lambda ((u : unit)) (tuple {n 0} [])) ~update:update ~view:view ~subs:(lambda ((w : world)) [])))\n"
    in
    let f = typed src in
    let r = Nl.Ui_roots.reached f [ Update ] in
    List.iter (fun n -> Run.eq ~show:(fun b -> n ^ " " ^ string_of_bool b) (List.mem n r) true) [ "update"; "auth-update"; "helper" ];
    Run.eq (List.mem "report" r) false;
    Run.eq (List.mem "view" r) false;
    Run.eq (List.mem "view" (Nl.Ui_roots.reached f [ View ])) true;
    Run.eq ~show (Nl.Total.reachable f [ "auth-update" ]) [ "auth-update"; "helper" ];
    (* inside: a carrier reached from a root, or a path under a root lambda *)
    Run.eq (Nl.Ui_roots.inside f [ Update ] ~carrier:[ "helper" ] ~path:[]) true;
    Run.eq (Nl.Ui_roots.inside f [ Update ] ~carrier:[ "report" ] ~path:[]) false;
    let init_path = Option.get (List.find (fun (r : Nl.Ui_roots.root) -> r.role = Init) (Nl.Ui_roots.roots f)).lambda in
    Run.eq (Nl.Ui_roots.inside f [ Init ] ~carrier:[ "program" ] ~path:(init_path @ [ 2 ])) true;
    Run.eq (Nl.Ui_roots.inside f [ Update ] ~carrier:[ "program" ] ~path:(init_path @ [ 2 ])) false);

  Run.register "ui-check: global mutable" (fun () ->
    let f =
      typed
        "(val counter : (ref int) (ref 0))\n\
         (val table : (Hashtbl.t string int) (Hashtbl.create 8))\n\
         (val limit : int 3)\n"
    in
    Run.eq (Nl.Ui_roots.global_mutable f [ "counter" ]) true;
    Run.eq (Nl.Ui_roots.global_mutable f [ "table" ]) true;
    Run.eq (Nl.Ui_roots.global_mutable f [ "limit" ]) false;
    Run.eq (Nl.Ui_roots.global_mutable f [ "nothing" ]) false);

  Run.register "ui-check: mentions" (fun () ->
    Run.eq (Nl.Ui_check.mentions (typed "(fn f ((x : int)) : int x)\n")) false;
    Run.eq (Nl.Ui_check.mentions (typed ui_prog)) true);

  Run.register "ui-check: fixtures" (fun () ->
    List.iter
      (fun (name, code) ->
        let src = read (Filename.concat (Run.repo_root ()) ("nl/tests/unit/ui/" ^ name)) in
        Run.eq ~show (codes src) [ code ])
      [ ("refused-tag-name.nl", "ui/tag-name"); ("refused-attr-name.nl", "ui/attr-name") ])

