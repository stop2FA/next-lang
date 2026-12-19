(* A refined alias of an imported .nli reaches the typer as its base type and the checker as refined;
   a val whose type names one is a refined item. *)

let dd =
  "(type cents {v : int | (and (<= 0 v) (<= v 100))})\n\
   (val parse? : (-> string (option cents)) (shim \"Dd.parse_opt\") (pure))\n\
   (val half : (-> cents cents) (shim \"Dd.half\") (pure))\n"

let imp = "(import Dd (ocaml \"dd.nli\"))\n"

let tmp files =
  let d = Testlib.temp_dir "nl-alias" "" in
  List.iter (fun (n, c) -> Out_channel.with_open_bin (Filename.concat d n) (fun oc -> output_string oc c)) files;
  d

(* [src] analysed (refinement checked) as [t.nl] beside [dd.nli] (or the given .nli files) *)
let analyse ?(nlis = [ ("dd.nli", dd) ]) src =
  let d = tmp ((("t.nl", src)) :: nlis) in
  Nl.Driver.analyse ~refine:true ~send:false ~file:(Filename.concat d "t.nl") src

let show = String.concat ","
let codes (a : Nl.Driver.analysis) = List.filter_map (fun (d : Nl.Diag.t) -> if List.mem d.code Testlib.gate_codes then None else Some d.code) a.diags
let clean src = Run.eq ~show (codes (analyse src)) []
(* one refuted obligation, by default refine/postcondition (an [ensures] that does not hold) *)
let violated ?(code = "refine/postcondition") src = Run.eq ~show (codes (analyse src)) [ code ]

let init () =
  Run.register "nli alias: a refined alias on a parameter is enforced" (fun () ->
    clean (imp ^ "(fn f ((c : Dd.cents)) : int (ensures (<= result 100)) c)\n");
    violated (imp ^ "(fn g ((c : Dd.cents)) : int (ensures (<= result 50)) c)\n"));
  Run.register "nli alias: a refined alias on a record field is enforced" (fun () ->
    clean (imp ^ "(type acct (record (bal : Dd.cents)))\n(fn h ((a : acct)) : int (ensures (>= result 0)) (. a bal))\n"));
  Run.register "nli alias: a list of a refined alias keeps the refinement of its elements" (fun () ->
    clean (imp ^ "(fn k ((xs : (list Dd.cents))) : int (ensures (<= result 100)) (match (List.hd? xs) ((Some v) v) (None 0)))\n"));
  Run.register "nli alias: an option of a refined alias keeps the refinement" (fun () ->
    clean (imp ^ "(fn p ((s : string)) : int (ensures (<= result 100)) (match (Dd.parse? s) ((Some c) c) (None 0)))\n");
    violated (imp ^ "(fn p ((s : string)) : int (ensures (<= result 99)) (match (Dd.parse? s) ((Some c) c) (None 0)))\n"));
  Run.register "nli alias: each refined .nli val used counts once in trust.nli_refined" (fun () ->
    let a =
      analyse
        (imp
       ^ "(fn p ((s : string)) : int (match (Dd.parse? s) ((Some c) (Dd.half c)) (None 0)))\n\
          (fn q ((s : string)) : int (match (Dd.parse? s) ((Some c) (Dd.half (Dd.half c))) (None 0)))\n")
    in
    Run.eq ~show (codes a) [];
    Run.eq a.trust.nli_refined 2);
  Run.register "nli alias: a .nli val typed with a refined alias has a refined argument and result" (fun () ->
    clean (imp ^ "(fn q ((c : Dd.cents)) : int (ensures (<= result 101)) (+ (Dd.half c) 1))\n");
    (* the result is a cents to the checker: the bound comes from the alias *)
    violated (imp ^ "(fn q ((c : Dd.cents)) : int (ensures (<= result 100)) (+ (Dd.half c) 1))\n");
    (* the argument refinement is a precondition at the call *)
    violated ~code:"refine/precondition" (imp ^ "(fn q () : int (Dd.half 101))\n"));
  (* an import and a local module of the same name cannot coexist (parse/bad-form), so the
     qualified key [Dd.cents] has one source per file *)
  Run.register "nli alias: an import and a local module of one name cannot coexist" (fun () ->
    let a = analyse ("(module Dd (type cents {v : int | (<= v 5)}))\n" ^ imp) in
    Run.eq ~show (codes a) [ "parse/bad-form" ];
    (* without the import, the local alias alone is what [Dd.cents] means *)
    let local = "(module Dd (type cents {v : int | (<= v 5)}))\n" in
    clean (local ^ "(fn f ((c : Dd.cents)) : int (ensures (<= result 5)) c)\n");
    violated (local ^ "(fn f ((c : Dd.cents)) : int (ensures (>= result 0)) c)\n"));
  Run.register "nli alias: a local alias and an imported alias of one name coexist" (fun () ->
    clean (imp ^ "(type cents {v : int | (<= v 5)})\n(fn f ((c : cents) (d : Dd.cents)) : int (ensures (<= result 105)) (+ c d))\n");
    violated (imp ^ "(type cents {v : int | (<= v 5)})\n(fn f ((c : cents) (d : Dd.cents)) : int (ensures (<= result 104)) (+ c d))\n"));
  Run.register "nli alias: alias inside the .nli resolves in its own module" (fun () ->
    (* the user's own [cents] must not capture the unqualified [cents] of dd.nli's vals *)
    clean (imp ^ "(type cents {v : int | (<= v 5)})\n(fn f ((s : string)) : int (ensures (<= result 100)) (match (Dd.parse? s) ((Some c) c) (None 0)))\n");
    violated (imp ^ "(type cents {v : int | (<= v 5)})\n(fn f ((s : string)) : int (ensures (<= result 5)) (match (Dd.parse? s) ((Some c) c) (None 0)))\n"));
  Run.register "nli alias: an alias through another alias is refined" (fun () ->
    let nli = "(type base {v : int | (<= 0 v)})\n(type amt base)\n(val mk : (-> int (option amt)) (shim \"E.mk\") (pure))\n" in
    let src = "(import E (ocaml \"e.nli\"))\n(fn f ((n : int)) : int (ensures (>= result 0)) (match (E.mk n) ((Some a) a) (None 0)))\n" in
    let a = analyse ~nlis:[ ("e.nli", nli) ] src in
    Run.eq ~show (codes a) [];
    Run.eq a.trust.nli_refined 1;
    Run.eq (Nl.Nli.refined ~aliases:[ ("base", Nl.Ast.TRefine ("v", Nl.Ast.TName ([], "int", []), { Nl.Sexp.node = Atom (Bool, "true"); span = Nl.Loc.dummy; path = []; mark = None; origin = None })) ] (Nl.Ast.TName ([], "base", []))) true;
    Run.eq (Nl.Nli.refined (Nl.Ast.TName ([], "base", []))) false);
  Run.register "nli alias: an opaque type and a variant of a .nli are not refined" (fun () ->
    let nli = "(type t opaque)\n(type k (| (A int) B))\n(val of-int : (-> int t))\n(val to-int : (-> t int))\n(val mk : (-> int k))\n" in
    let src =
      "(import O (ocaml \"o.nli\"))\n\
       (fn f ((n : int)) : int (O.to-int (O.of-int n)))\n\
       (fn g ((n : int)) : int (match (O.mk n) ((O.A x) x) (O.B 0)))\n"
    in
    let a = analyse ~nlis:[ ("o.nli", nli) ] src in
    Run.eq ~show (codes a) [];
    Run.eq a.trust.nli_refined 0;
    (* an opaque type stays nominal: an int is not an O.t *)
    let b = analyse ~nlis:[ ("o.nli", nli) ] "(import O (ocaml \"o.nli\"))\n(fn f ((n : int)) : int (O.to-int n))\n" in
    Run.eq ~show (codes b) [ "type/mismatch" ]);
  (* A .nli sig's opaque [t] never resolves to the user's root [t], so [Dd.t] is not read
     as the user's refined int and no refine/bad-pred follows. *)
  Run.register "nli alias: opaque name not captured by a user root type" (fun () ->
    let nli = dd ^ "(type t opaque)\n(val mk : (-> {x : int | (> x 0)} t) (shim \"Dd.mk\") (pure))\n(val get : (-> t {r : int | (> r 0)}) (shim \"Dd.get\") (pure))\n" in
    let run body = codes (analyse ~nlis:[ ("dd.nli", nli) ] (imp ^ "(type t {v : int | (> v 1000)})\n" ^ body)) in
    Run.eq ~show (run "(fn f ((x : Dd.t)) : {r : int | (> r 1000)} (Dd.get x))\n") [ "refine/postcondition" ];
    Run.eq ~show (run "(fn f ((x : Dd.t)) : {r : int | (> r 0)} (Dd.get x))\n") [];
    Run.eq ~show (run "(fn g ((u : unit)) : int (Dd.get (Dd.mk 1)))\n") [];
    Run.eq ~show (run "(fn g ((u : unit)) : int (Dd.get (Dd.mk 0)))\n") [ "refine/precondition" ])

(* the emitted OCaml of [src] beside dd.nli *)
let emit ?runtime_checks src =
  let d = tmp [ ("t.nl", src); ("dd.nli", dd) ] in
  match (Nl.Driver.analyse ~send:false ~file:(Filename.concat d "t.nl") src).tast with
  | None -> failwith "emit: no typed file"
  | Some f -> ( match Nl.Emit_file.file ?runtime_checks f with Ok o -> o.ml | Error _ -> failwith "emit")

let count hay needle =
  let n = String.length needle in
  let rec go i acc = match String.index_from_opt hay i needle.[0] with
    | None -> acc
    | Some j -> if j + n <= String.length hay && String.sub hay j n = needle then go (j + 1) (acc + 1) else go (j + 1) acc
  in
  go 0 0

let init_boundaries () =
  Run.register "nli alias: --runtime-checks checks a boundary typed by an alias" (fun () ->
    let src = imp ^ "(fn q ((c : Dd.cents)) : int (+ (Dd.half c) 1))\n" in
    let ml = emit ~runtime_checks:true src in
    (* the call: the argument's alias refinement before it, the result's after it (and q's own
       parameter, a Dd.cents, on entry) *)
    Run.contains ml "Dd.half";
    (* the check labels hold the scratch path, which ocamlformat may break: assert on the code *)
    Run.contains ml "let rc_res1 = Dd.half c in";
    Run.eq ~show:string_of_int (count ml "(0 <= rc_res1 && rc_res1 <= 100)") 1;
    Run.eq ~show:string_of_int (count ml "(0 <= c && c <= 100)") 2;
    Run.eq ~show:string_of_int (count ml "Nl_rt.check") 3;
    Run.eq ~show:string_of_int (count (emit ~runtime_checks:false src) "Nl_rt.check") 0;
    (* as the inline spelling of the same signature is checked *)
    let ml' = emit ~runtime_checks:true (imp ^ "(fn q ((c : int)) : int (Dd.half c))\n") in
    Run.eq ~show:string_of_int (count ml' "Nl_rt.check") 2);
  Run.register "nli alias: an import in a nested module enforces the alias" (fun () ->
    let src post = "(module M\n  (import Dd (ocaml \"dd.nli\"))\n  (fn f ((c : Dd.cents)) : int (ensures (<= result " ^ post ^ ")) c))\n" in
    clean (src "100");
    violated (src "50"));
  Run.register "nli alias: a nested local Dd beside a top-level import resolves locally" (fun () ->
    let src body = imp ^ "(module X\n  (module Dd (type cents {v : int | (<= v 5)}))\n  " ^ body ^ ")\n" in
    clean (src "(fn f ((c : Dd.cents)) : int (ensures (<= result 5)) c)");
    violated (src "(fn f ((c : Dd.cents)) : int (ensures (>= result 0)) c)"))
