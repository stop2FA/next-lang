(* Gates (09 §2): the checked constructs give no warnings; their obligations are the
   refinement checker's (06), and the typed tree carries the checked nodes. *)

let all s = List.map Nl.Diag.code (Testlib.diags_all s)

let init () =
  Run.register "gates: division is a checked node, no warning" (fun () ->
    Run.eq (all "(fn f ((a : int) (b : int)) : int (/ a b))") [];
    match fst (Testlib.check "(fn f ((a : int) (b : int)) : int (/ a b))") with
    | [Nl.Tast.TFn [{ body = { e = Div _; _ }; _ }]] -> () | _ -> failwith "node");
  Run.register "gates: unproven recursion is total/no-decrease, not with partial" (fun () ->
    Run.eq (all "(fn loop ((n : int)) : int (loop n))") ["total/no-decrease"];
    Run.eq (all "(fn loop ((n : int)) : int (partial \"server\") (loop n))") []);
  Run.register "gates: requires/ensures do not warn; Instrument checks them" (fun () ->
    Run.eq (all "(fn f ((n : int)) : int (requires (> n 0)) (ensures (> result 0)) n)") [];
    match (Nl.Instrument.file (Testlib.tast_file ~name:"t" "(fn f ((n : int)) : int (requires (> n 0)) n)")).tops with
    | [Nl.Tast.TFn [{ body = { e = RuntimeCheck ("t.nl:1:35: requires (> n 0)", _, _); _ }; _ }]] -> () | _ -> failwith "node");
  Run.register "gates: refinement types, decreases, unreachable, assert, assume, bang" (fun () ->
    Run.eq (all "(type nat {v : int | (<= 0 v)})\n(fn f ((n : {n : int | (> n 0)}) (m : {m : int | (> m 0)})) : int (+ n m))") [];
    Run.eq (all "(fn f ((n : int)) : int (decreases n) (if (= n 0) 0 (f (- n 1))))") [];
    Run.eq (all "(fn f ((n : int)) : int (unreachable))") [];
    Run.eq (all "(fn f ((n : int)) : int (do (assert (> n 0)) n))") [];
    Run.eq (all "(fn f ((n : int)) : int (do (assume (> n 0)) n))") [];
    Run.eq (all "(fn f ((a : (array int))) : int (Array.get! a 0))") []);
  Run.register "gates: todo warns" (fun () ->
    Run.eq (all "(fn f ((n : int)) : int (todo \"later\"))") ["total/todo"]);
  Run.register "gates: result param reserved by ensures" (fun () ->
    Run.eq (all "(fn f ((result : int)) : int (ensures (> result 0)) 5)") ["type/reserved-binder"];
    Run.eq (all "(fn f ((result : int)) : int result)") []);
  Run.register "gates: mod is a checked node; float division; mutual recursion" (fun () ->
    Run.eq (all "(fn f ((a : int) (b : int)) : int (mod a b))") [];
    (match fst (Testlib.check "(fn f ((a : int) (b : int)) : int (mod a b))") with
    | [Nl.Tast.TFn [{ body = { e = Rem _; _ }; _ }]] -> () | _ -> failwith "node");
    Run.eq (all "(fn f ((x : float) (y : float)) : float (/. x y))") [];
    Run.eq (all "(fn a ((n : int)) : int (b n))\n(fn b ((n : int)) : int (a n))") ["total/no-decrease"]);
  Run.register "gates: refine/assume-denied is in the catalogue" (fun () ->
    ignore (Nl.Codes.lookup "refine/assume-denied"))

(* the trust report (06 §8, 10 §2) and --deny-assume (06 §5). *)
let init_trust () =
  let analyse ?deny_assume src = Nl.Driver.analyse ?deny_assume ~file:"t.nl" src in
  Run.register "trust: assume sites everywhere (fn, nested let, module, test), partial fns" (fun () ->
    let src =
      "(fn f ((n : int)) : int (do (assume (> n 0)) (let ((m (do (assume (> n 1)) n))) m)))\n\
       (module M (fn g ((n : int)) : int (do (assume (> n 2)) n)))\n\
       (test \"t\" (do (assume true) true))\n\
       (fn loop ((n : int)) : int (partial \"server\") (loop n))"
    in
    let a = analyse src in
    Run.eq a.trust { Nl.Diag.no_trust with assumed = 4; partial = 1 };
    match a.tast with
    | Some f -> Run.eq (List.map (fun ((s : Nl.Loc.span), _) -> s.start.line) (Nl.Trust.assumes f)) [ 1; 1; 2; 3 ]
    | None -> failwith "does not type");
  Run.register "trust: a file that does not type counts nothing; runs sum" (fun () ->
    Run.eq (analyse "(fn f () : int (do (assume true) \"x\"))").trust Nl.Diag.no_trust;
    let t = { Nl.Diag.no_trust with assumed = 1; partial = 2 } in
    Run.eq (Nl.Diag.add_trust t t) { Nl.Diag.no_trust with assumed = 2; partial = 4 });
  Run.register "trust: --deny-assume makes each assume refine/assume-denied, refinement on or off" (fun () ->
    let src = "(fn f ((n : int)) : int (do (assume (> n 0)) (assume (> n 1)) n))" in
    Run.eq (List.map Nl.Diag.code (analyse src).diags) [];
    let a = analyse ~deny_assume:true src in
    Run.eq (List.map Nl.Diag.code a.diags) [ "refine/assume-denied"; "refine/assume-denied" ];
    Run.eq (List.map (fun (d : Nl.Diag.t) -> d.message) a.diags |> List.sort_uniq compare) [ "assume is denied by --deny-assume" ];
    Run.eq a.tast None;
    Run.eq (List.map Nl.Diag.code (Testlib.refine_diags src)) [])
