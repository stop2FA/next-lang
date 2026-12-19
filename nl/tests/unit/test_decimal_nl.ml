(* The Decimal prelude module: registration, emission of prelude aliases as their base type, and
   the refinement verdicts of the trusted contracts. *)

let show = String.concat ","

let analyse ?(refine = true) src = Nl.Driver.analyse ~refine ~send:false ~file:"t.nl" src
let codes (a : Nl.Driver.analysis) = List.filter_map (fun (d : Nl.Diag.t) -> if List.mem d.code Testlib.gate_codes then None else Some d.code) a.diags
let clean src = Run.eq ~show (codes (analyse src)) []

let field k (j : Yojson.Safe.t) = match j with `Assoc l -> ( match List.assoc_opt k l with Some v -> v | None -> `Null) | _ -> `Null

let emit ?(runtime_checks = false) ?(mli = false) src =
  let d = Testlib.temp_dir "nl-dec" "" in
  Out_channel.with_open_bin (Filename.concat d "dd.nli") (fun oc -> output_string oc "(type cents {v : int | (<= 0 v)})\n(val half : (-> cents cents) (shim \"Dd.half\") (pure))\n");
  match (Nl.Driver.analyse ~send:false ~file:(Filename.concat d "t.nl") src).tast with
  | None -> failwith "emit: no typed file"
  | Some f -> ( match Nl.Emit_file.file ~runtime_checks f with Ok o -> if mli then Option.value ~default:"" o.mli else o.ml | Error _ -> failwith "emit")

let count hay needle =
  let n = String.length needle in
  let rec go i acc = match String.index_from_opt hay i needle.[0] with
    | None -> acc
    | Some j -> if j + n <= String.length hay && String.sub hay j n = needle then go (j + 1) (acc + 1) else go (j + 1) acc
  in
  go 0 0

(* The fn adds to x its scaling by b basis points and claims that the sum exceeds x. *)
let scaled_sum_ensures = "(ensures (> result x))"
let scaled_sum requires = "(fn scaled-sum ((x : Decimal.ticks) (b : Decimal.bp)) : int " ^ requires ^ " " ^ scaled_sum_ensures ^ " (+ x (Decimal.mul-bp-ticks x b)))\n"

let items =
  [ "parse-cents?"; "parse-pnl?"; "parse-ticks?"; "parse-micros?"; "parse-bp?"; "to-string-cents"; "to-string-pnl";
    "to-string-ticks"; "to-string-micros"; "to-string-bp"; "format"; "div-floor"; "div-ceil"; "mul-div-floor"; "mul-bp";
    "mul-bp-ticks"; "notional"; "pnl-of-cents"; "cents-of-pnl?" ]
    @ List.concat_map (fun a -> [ "pp-" ^ a; "equal-" ^ a; "compare-" ^ a; "hash-fold-" ^ a; a ^ "-to-yojson"; a ^ "-of-yojson"; a ^ "-of-req-json"; a ^ "-to-req-json"; a ^ "-to-sexp"; a ^ "-of-sexp"; "gen-" ^ a; a ^ "-to-sql"; a ^ "-of-sql" ]) [ "cents"; "pnl"; "ticks"; "micros"; "bp" ]

let init () =
  Run.register "decimal nl: prelude module lists its items" (fun () ->
    let src = List.assoc "Decimal" Nl.Nli.prelude_files in
    List.iter (fun i -> Run.contains src ("(val " ^ i ^ " ")) items;
    List.iter (fun a -> Run.contains src ("(type " ^ a ^ " {v : int")) [ "cents"; "pnl"; "ticks"; "micros"; "bp" ];
    (* every val is pure and shimmed to Nl_rt.Decimal *)
    Run.eq (count src "(pure)") (List.length items);
    Run.eq (count src "(shim \"Nl_rt.Decimal.") (List.length items);
    clean "(fn f ((s : string)) : int (match (Decimal.parse-cents? s) ((Some c) c) (None 0)))\n");
  Run.register "decimal nl: prelude aliases print as their base type" (fun () ->
    let src = "(type lot (record (qty : Decimal.micros) (rate : Decimal.ticks)))\n(fn q ((l : lot) (c : Decimal.cents)) : int (+ (. l qty) c))\n" in
    let ml = emit src in
    Run.contains ml "qty : int";
    Run.contains ml "rate : int";
    Run.contains ml "c : int";
    if count ml "Decimal." > 0 then failwith ("a prelude alias leaked:\n" ^ ml);
    let sg = "(sig S (type lot (record (qty : Decimal.micros) (rate : Decimal.ticks))) (val q : (-> lot Decimal.cents int)))\n" in
    let mli = emit ~mli:true (sg ^ src) in
    Run.contains mli "qty : int";
    Run.contains mli "-> int -> int";
    if count mli "Decimal." > 0 then failwith ("a prelude alias leaked into the mli:\n" ^ mli);
    (* a variant payload too *)
    let ml = emit "(type ev (| (Part Decimal.micros Decimal.ticks) Idle))\n(fn f ((e : ev)) : int (match e ((Part q p) (+ q p)) (Idle 0)))\n" in
    if count ml "Decimal." > 0 then failwith ("variant payload leaked:\n" ^ ml));
  Run.register "decimal nl: a user .nli alias still prints qualified" (fun () ->
    let src = "(import Dd (ocaml \"dd.nli\"))\n(type acct (record (bal : Dd.cents)))\n(fn f ((a : acct)) : int (. a bal))\n" in
    let ml = emit src in
    Run.contains ml "bal : Dd.cents");
  Run.register "decimal nl: notional_is_cents" (fun () ->
    clean "(fn n ((q : Decimal.micros) (p : Decimal.ticks)) : Decimal.cents (Decimal.notional q p))\n");
  Run.register "decimal nl: scaled_sum_unguarded_refuted" (fun () ->
    let a = analyse (scaled_sum "") in
    Run.eq ~show (codes a) [ "refine/postcondition" ];
    let d = List.find (fun (d : Nl.Diag.t) -> d.code = "refine/postcondition") a.diags in
    let ob = Option.get d.obligation and cx = Option.get d.counterexample in
    Run.eq (field "wrap_only" ob) (`Bool false);
    Run.eq (field "may_be_spurious" cx) (`Bool true);
    prerr_endline ("scaled_sum_unguarded_refuted verdict: wrap_only=false may_be_spurious=true ob=" ^ Yojson.Safe.to_string ob));
  Run.register "decimal nl: scaled_sum_guarded_proved and trust_counts" (fun () ->
    let a = analyse (scaled_sum "(requires (>= (* x b) 10000))") in
    Run.eq ~show (codes a) [];
    Run.eq a.trust.nli_refined 1);
  Run.register "decimal nl: mul_bp_share" (fun () ->
    clean "(fn s ((c : Decimal.cents) (b : {b : int | (and (<= 0 b) (<= b 10000))})) : Decimal.cents (Decimal.mul-bp c b))\n");
  Run.register "decimal nl: div_floor_contract" (fun () ->
    clean "(fn h ((a : int)) : int (ensures (<= (* result 2) a)) (Decimal.div-floor a 2))\n";
    Run.eq ~show (codes (analyse "(fn h ((a : int)) : int (Decimal.div-floor a 0))\n")) [ "refine/precondition" ]);
  Run.register "decimal nl: parse_result_refined" (fun () ->
    clean "(fn p ((s : string)) : int (ensures (<= result 1000000000000000)) (match (Decimal.parse-cents? s) ((Some c) c) (None 0)))\n");
  Run.register "decimal nl: --runtime-checks checks Decimal calls" (fun () ->
    let src = "(fn n ((q : int) (p : int)) : int (Decimal.notional q p))\n" in
    let on = emit ~runtime_checks:true src in
    if count on "Nl_rt.check" < 2 then failwith ("no checks on Decimal.notional:\n" ^ on);
    Run.eq ~show:string_of_int (count (emit src) "Nl_rt.check") 0;
    (* Boundary limitation: a refinement on an option payload result ((option cents)) is not checked
       at the call, so parse-cents? emits no result check *)
    let p = emit ~runtime_checks:true "(fn p ((s : string)) : (option int) (Decimal.parse-cents? s))\n" in
    Run.eq ~show:string_of_int (count p "Nl_rt.check") 0);
  (* twins of proved contracts with a bound widened by one, or a claim made too strong: each is refuted *)
  Run.register "decimal nl: refuted twins" (fun () ->
    let pc = [ "refine/postcondition" ] in
    Run.eq ~show (codes (analyse "(fn n ((q : Decimal.micros) (p : Decimal.ticks)) : {v : int | (<= v 999999999999999)} (Decimal.notional q p))\n")) pc;
    let share bound = "(fn s ((c : Decimal.cents) (b : {b : int | " ^ bound ^ "})) : Decimal.cents (Decimal.mul-bp c b))\n" in
    clean (share "(and (<= 0 b) (<= b 10000))");
    Run.eq ~show (codes (analyse (share "(and (<= 0 b) (<= b 10001))"))) pc;
    Run.eq ~show (codes (analyse (share "(and (<= (- 0 1) b) (<= b 10000))"))) pc;
    Run.eq ~show (codes (analyse "(fn p ((s : string)) : int (ensures (<= result 999999999999999)) (match (Decimal.parse-cents? s) ((Some c) c) (None 0)))\n")) pc;
    Run.eq ~show (codes (analyse "(fn h ((a : int)) : int (ensures (< (* result 2) a)) (Decimal.div-floor a 2))\n")) pc);
  (* (open Decimal) and an unqualified alias *)
  Run.register "decimal nl: open Decimal resolves unqualified aliases" (fun () ->
    let ml = emit "(open Decimal)\n(type lot (record (qty : micros)))\n(fn f ((l : lot)) : int (. l qty))\n" in
    Run.contains ml "qty : int";
    if count ml "micros" > 0 then failwith ("unqualified alias leaked:\n" ^ ml);
    let o = "(open Decimal)\n" in
    Run.eq ~show (codes (analyse (o ^ "(fn g ((x : int)) : micros -1)\n"))) [ "refine/postcondition" ];
    Run.eq ~show (codes (analyse (o ^ "(type lot (record (qty : micros)))\n(fn k ((x : int)) : lot {qty -5})\n"))) [ "refine/violated" ];
    clean (o ^ "(fn g ((x : micros)) : int (ensures (>= result 0)) x)\n");
    (* a type the file declares by that name wins over the opened alias *)
    clean (o ^ "(type micros (record (u : int)))\n(fn g ((x : micros)) : int (. x u))\n"));
  (* literal-operand products keep their mul term (congruence) and gain the link *)
  Run.register "decimal nl: literal operand by substitution" (fun () ->
    let d = Testlib.temp_dir "nl-mm" "" in
    let w n c = Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c) in
    let mm = "(val f : (-> (a : int) (b : int) {r : int | (= r (* a b))}) (shim \"Mm.f\") (pure))\n" in
    let src = "(import Mm (ocaml \"mm.nli\"))\n(fn g ((x : {x : int | (= x 2)}) (y : int)) : {v : int | (= v (* x y))} (Mm.f 2 y))\n(fn g3 ((y : int)) : {v : int | (= v (* 2 y))} (Mm.f 2 y))\n" in
    w "mm.nli" mm; w "t.nl" src;
    let a = Nl.Driver.analyse ~refine:true ~send:false ~file:(Filename.concat d "t.nl") src in
    Run.eq ~show (codes a) []);
  (* the links reach payload refinements and precondition goals *)
  Run.register "decimal nl: links for payloads and preconditions" (fun () ->
    clean "(fn q ((x : {x : int | (and (<= 0 x) (<= x 1000))})) : int (ensures (<= (* result 100) (* 2 x))) (match (Decimal.mul-div-floor x 2 100) ((Some r) r) (None 0)))\n";
    clean "(fn q2 ((x : {x : int | (and (<= 0 x) (<= x 1000))})) : int (ensures (<= (* result 100) (* x 2))) (match (Decimal.mul-div-floor x 2 100) ((Some r) r) (None 0)))\n";
    let d = Testlib.temp_dir "nl-mp" "" in
    let w n c = Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c) in
    w "mm.nli" "(val p : (-> (a : int) (b : {b : int | (<= (* a b) 100)}) int) (shim \"Mm.p\") (pure))\n";
    let run body =
      let src = "(import Mm (ocaml \"mm.nli\"))\n" ^ body in
      w "t.nl" src;
      codes (Nl.Driver.analyse ~refine:true ~send:false ~file:(Filename.concat d "t.nl") src)
    in
    Run.eq ~show (run "(fn a5 ((y : {y : int | (<= y 50)})) : int (Mm.p 2 y))\n") [];
    Run.eq ~show (run "(fn a6 ((y : {y : int | (<= y 51)})) : int (Mm.p 2 y))\n") [ "refine/precondition" ];
    clean "(fn p ((s : string)) : int (ensures (<= result 1000000000000000)) (match (Decimal.parse-cents? s) ((Some c) c) (None 0)))\n");
  (* per-module own-type precedence in the emitter; the most recent open wins *)
  Run.register "decimal nl: open scoping" (fun () ->
    let ml = emit "(module A (type micros (record (u : int))))\n(module B\n  (open Decimal)\n  (type lot (record (qty : micros)))\n  (fn f ((l : lot)) : int (. l qty)))\n" in
    Run.contains ml "qty : int";
    (* a type declared in the same module still wins *)
    let ml = emit "(open Decimal)\n(type micros (record (u : int)))\n(type lot (record (qty : micros)))\n(fn f ((l : lot)) : int (. (. l qty) u))\n" in
    Run.contains ml "qty : micros";
    let d = Testlib.temp_dir "nl-two" "" in
    let w n c = Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c) in
    w "d1.nli" "(type cents {v : int | (<= v 5)})\n(val z : (-> int int) (shim \"D1.z\") (pure))\n";
    w "d2.nli" "(type cents {v : int | (<= v 7)})\n(val z : (-> int int) (shim \"D2.z\") (pure))\n";
    let run post =
      let src = "(import D1 (ocaml \"d1.nli\"))\n(import D2 (ocaml \"d2.nli\"))\n(open D1)\n(open D2)\n(fn f ((x : cents)) : int (ensures (<= result " ^ post ^ ")) x)\n" in
      w "t.nl" src;
      codes (Nl.Driver.analyse ~refine:true ~send:false ~file:(Filename.concat d "t.nl") src)
    in
    Run.eq ~show (run "7") [];
    Run.eq ~show (run "5") [ "refine/postcondition" ]);
  (* a root module named like a prelude module is refused
     (parse/bad-form), so it can neither displace the prelude's alias seeds nor
     capture a builtin name in a prelude signature, nor have its own refinement
     replaced by the prelude's *)
  Run.register "decimal nl: a root module named like a prelude module is refused" (fun () ->
    let user = "(module Decimal\n  (type cents int))\n" in
    let bad = [ "parse/bad-form" ] in
    let a = analyse ("(fn f ((u : unit)) : {r : int | (>= r 0)} (Decimal.mul-bp -1 1))\n" ^ user) in
    Run.eq ~show (codes a) bad;
    (match List.find_opt (fun (d : Nl.Diag.t) -> d.code = "parse/bad-form") a.diags with
     | Some d -> Run.eq d.message "`Decimal` is a prelude module; a root module cannot take its name"
     | None -> failwith "no parse/bad-form");
    Run.eq ~show (codes (analyse ("(open Decimal)\n" ^ user ^ "(fn f ((u : unit)) : {r : int | (>= r 0)} (mul-bp -1 1))\n"))) bad;
    Run.eq ~show (codes (analyse ("(module M\n  (open Decimal)\n  (fn f ((u : unit)) : {r : int | (>= r 0)} (mul-bp -1 1)))\n" ^ user))) bad;
    Run.eq ~show
      (codes (analyse "(fn f ((s : string)) : {r : int | (<= r 5)} (match (Decimal.parse-cents? s) ((Some c) c) (None 0)))\n(module Decimal\n  (type cents {v : int | (<= v 5)}))\n"))
      bad;
    let big = "(type big {v : int | (> v 1000)})\n" in
    Run.eq ~show (codes (analyse (big ^ "(fn f ((u : unit)) : {r : int | (> r 1000)} (Decimal.div-floor 2000 2000))\n(module Decimal\n  (type int big))\n"))) bad;
    Run.eq ~show (codes (analyse (big ^ "(open Decimal)\n(module Decimal\n  (type int big))\n(fn f ((u : unit)) : {r : int | (> r 1000)} (div-floor 2000 2000))\n"))) bad;
    Run.eq ~show (codes (analyse (big ^ "(fn f ((u : unit)) : {r : int | (> r 1000)} (List.length [1]))\n(module List\n  (type int big))\n"))) bad;
    Run.eq ~show (codes (analyse (big ^ "(fn f ((s : string)) : {r : int | (> r 1000)} (String.length s))\n(module String\n  (type int big))\n"))) bad;
    Run.eq ~show (codes (analyse "(module Decimal\n  (type cents {v : int | (<= v 5)})\n  (fn g ((u : unit)) : cents 7))\n")) bad;
    (* a functor or an application cannot take the name either *)
    if not (List.mem "parse/bad-form" (codes (analyse "(sig ELT (type t))\n(functor Decimal ((X : ELT)) (sig (val z : int)) (val z : int 0))\n"))) then
      failwith "a root functor named Decimal is not refused");
  (* nested modules may reuse the name: each keeps its own refinement, and the prelude's seeds stay *)
  Run.register "decimal nl: a nested module named Decimal keeps the seeding order" (fun () ->
    clean "(module X\n  (module Decimal\n    (type cents {v : int | (<= v 5)}))\n  (fn f ((c : Decimal.cents)) : {r : int | (<= r 5)} c))\n";
    Run.eq ~show (codes (analyse "(module X\n  (module Decimal\n    (type cents {v : int | (<= v 5)}))\n  (fn g ((u : unit)) : Decimal.cents 7))\n")) [ "refine/postcondition" ];
    Run.eq ~show
      (codes (analyse "(open Decimal)\n(module X\n  (module Decimal\n    (type cents int)))\n(fn f ((u : unit)) : {r : int | (>= r 0)} (mul-bp -1 1))\n"))
      [ "refine/precondition" ];
    clean "(open Decimal)\n(module X\n  (module Decimal\n    (type cents {v : int | (<= -100 v)})))\n(fn f ((s : string)) : {r : int | (>= r 0)} (match (parse-cents? s) ((Some c) c) (None 0)))\n");
  (* --runtime-checks reads (open M) aliases on a user fn's parameters *)
  Run.register "decimal nl: --runtime-checks under open Decimal" (fun () ->
    let ml = emit ~runtime_checks:true "(open Decimal)\n(fn f ((c : cents)) : int c)\n" in
    Run.contains ml "Nl_rt.check";
    Run.contains ml "0 <= c && c <= 1000000000000000";
    (* a type the module declares by that name still wins over the open *)
    let ml = emit ~runtime_checks:true "(open Decimal)\n(type cents int)\n(fn f ((c : cents)) : int c)\n" in
    Run.eq ~show:string_of_int (count ml "Nl_rt.check") 0);
  ()

let () =
  Run.register "decimal nl: every shim of decimal.nli has an inline entry" (fun () ->
    let src = List.assoc "Decimal" Nl.Nli.prelude_files in
    let syms = Nl.Rt_inline.symbols_of_text src in
    Run.eq (List.length syms) 84;
    let table = List.map (fun (e : Nl.Rt_inline.entry) -> e.sym) Nl.Rt_inline.table in
    (* the json, req-json, sexp and gen hooks need yojson, sexplib0 and qcheck, which no inlined entry may mention *)
    let lib_hooks = List.concat_map (fun a -> [ a ^ "_to_yojson"; a ^ "_of_yojson_row"; a ^ "_of_req_json"; a ^ "_to_sexp"; a ^ "_of_sexp_row"; "gen_" ^ a ]) [ "cents"; "pnl"; "ticks"; "micros"; "bp" ] in
    let needs_lib s = List.mem s (List.map (fun h -> "Nl_rt.Decimal." ^ h) lib_hooks) in
    List.iter (fun s -> if not (needs_lib s || List.mem s table) then failwith ("no inline entry for " ^ s)) syms)
