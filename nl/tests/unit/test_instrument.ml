(* Runtime checks as a Tast -> Tast pass. *)
open Nl.Tast

let body_of (f : file) = match f.tops with [ TFn [ fn ] ] -> fn | _ -> failwith "expected one fn"
let emit ?runtime_checks s =
  match Nl.Emit_file.file ?runtime_checks (Testlib.tast_file ~name:"t" s) with
  | Ok o -> o.ml
  | Error ds -> failwith (Nl.Diag.code (List.hd ds))

let init () =
  Run.register "instrument: assert becomes RuntimeCheck" (fun () ->
    let f = Testlib.tast_file ~name:"t" "(fn f ((n : int)) : int (do (assert (> n 0)) n))" in
    (match (body_of f).body.e with Do [ { e = Assert _; _ }; _ ] -> () | _ -> failwith "checker output: Assert node");
    match (body_of (Nl.Instrument.file f)).body.e with
    | Do [ { e = RuntimeCheck (l, { e = App _; _ }, { e = Lit LUnit; _ }); _ }; _ ] -> Run.eq ~show:(fun s -> s) l "t.nl:1:37: assert (> n 0)"
    | _ -> failwith "instrumented: RuntimeCheck assert");
  Run.register "instrument: assume emits nothing" (fun () ->
    let src = "(fn f ((n : int)) : int (do (assume (> n 0)) n))" in
    let f = Testlib.tast_file ~name:"t" src in
    (match (body_of f).body.e with Do [ { e = Assume _; _ }; _ ] -> () | _ -> failwith "checker output: Assume node");
    (match (body_of (Nl.Instrument.file f)).body.e with
    | Do [ { e = Lit LUnit; _ }; _ ] -> ()
    | _ -> failwith "instrumented: unit");
    let ml = emit src in
    List.iter
      (fun needle ->
        let n = String.length needle in
        let rec go i = i + n <= String.length ml && (String.sub ml i n = needle || go (i + 1)) in
        if go 0 then failwith (Printf.sprintf "unexpected %S in:\n%s" needle ml))
      [ "Nl_rt.check"; "n > 0" ]);
  Run.register "instrument: requires wraps body in attribute order" (fun () ->
    let f =
      Testlib.tast_file ~name:"t"
        "(fn f ((n : int)) : int (requires (> n 0)) (ensures (> result 0)) (requires (< n 10)) n)"
    in
    let fn = body_of f in
    Run.eq (List.map fst fn.contracts) [ "requires"; "ensures"; "requires" ];
    (match fn.body.e with Var _ -> () | _ -> failwith "checker output: body unwrapped");
    let at (e : expr) = e.loc.start.off in
    match (body_of (Nl.Instrument.file f)).body.e with
    | RuntimeCheck
        ( l1, p1,
          { e =
              RuntimeCheck
                ( l2, p2,
                  { e = Let ([ (PVar "result", { e = Var _; _ }) ], { e = RuntimeCheck (l3, _, { e = Var { ml = "result"; _ }; _ }); _ }); _ } );
            _ } ) ->
        Run.eq (at p1 < at p2) true;
        (* 11 §3: every label is FILE:L:C: KIND PRED, at the written predicate *)
        Run.eq ~show:(String.concat " | ") [ l1; l2; l3 ]
          [ "t.nl:1:35: requires (> n 0)"; "t.nl:1:77: requires (< n 10)"; "t.nl:1:53: ensures (> result 0)" ]
    | _ -> failwith "instrumented: requires, requires, let result, ensures");
  Run.register "instrument: off (the default) leaves the tree unchanged" (fun () ->
    let src = "(fn f ((n : int)) : int (requires (> n 0)) (do (assert (> n 1)) (assume (> n 2)) n))" in
    Run.eq ~show:(fun s -> s) (emit ~runtime_checks:false src) "let f (n : int) : int =\n  ();\n  ();\n  n\n";
    Run.eq ~show:(fun s -> s) (emit src) (emit ~runtime_checks:false src);
    Run.contains (emit ~runtime_checks:true src) "Nl_rt.check")

(* refined boundaries (06 §8). A boundary label is [FILE:L:C: <kind> <pred>] (the
   predicate's own span, or the call's for a .nli boundary); the contracts' too (11 §3). *)
let has hay needle = match Run.contains hay needle with () -> true | exception Failure _ -> false
let after s k = let n = String.length k in let rec go i = if i + n > String.length s then "" else if String.sub s i n = k then String.sub s i (String.length s - i) else go (i + 1) in go 0
let skipped src = List.map (fun (d : Nl.Diag.t) -> (d.code, d.primary.span.start.line, d.primary.span.start.col)) (Nl.Instrument.skipped (Testlib.tast_file ~name:"t" src))

let () =
  Run.register "instrument: a parameter refinement is a check labelled FILE:L:C: requires PRED" (fun () ->
    let src = "(fn f ((n : {k : int | (> k 0)})) : int n)" in
    let ml = emit ~runtime_checks:true src in
    Run.contains ml "Nl_rt.check \"t.nl:1:24: requires (> k 0)\" (n > 0)";
    Run.eq (skipped src) [];
    (* off: nothing *)
    Run.eq ~show:(fun s -> s) (emit src) "let f (n : int) : int = n\n");
  Run.register "instrument: a result refinement is a check on the result, after the body" (fun () ->
    let ml = emit ~runtime_checks:true "(fn f ((n : int)) : {r : int | (> r n)} (+ n 1))" in
    Run.contains ml "Nl_rt.check \"t.nl:1:32: ensures (> r n)\" (result > n)";
    Run.contains ml "let result = n + 1 in");
  Run.register "instrument: parameter checks come first, then requires, then ensures" (fun () ->
    let ml =
      emit ~runtime_checks:true
        "(fn f ((n : {k : int | (> k 0)})) : {r : int | (> r 0)} (requires (< n 9)) (ensures (> result 1)) (+ n 1))"
    in
    let at s = let n = String.length s in let rec go i = if String.sub ml i n = s then i else go (i + 1) in go 0 in
    Run.eq (at "requires (> k 0)" < at "requires (< n 9)\"") true;
    Run.eq (at "requires (< n 9)\"" < at "ensures (> r 0)") true;
    Run.eq (at "ensures (> r 0)" < at "ensures (> result 1)\"") true);
  Run.register "instrument: a measure call becomes the program function; len is List.length" (fun () ->
    let ml =
      emit ~runtime_checks:true
        "(measure size ((t : (list int))) : int (match t ([] 0) ((:: _ r) (+ 1 (size r)))))\n\
         (fn f ((xs : {l : (list int) | (and (> (len l) 0) (> (size l) 0))})) : int 1)"
    in
    Run.contains ml "(List.length xs > 0 && size xs > 0)");
  Run.register "instrument: an abstract measure with a body runs: its sig makes it a val" (fun () ->
    let fx = Run.read "nl/tests/unit/refine/abstract.nl" in
    let src = fx ^ "\n(fn client ((b : {b : Box.t | (> (Box.size b) 0)})) : int 1)\n" in
    (match skipped src with [] -> () | _ -> failwith "no runtime-check-skipped");
    let ml = emit ~runtime_checks:true src in
    Run.contains (after ml "let client") "Box.size b > 0");
  Run.register "instrument: Array.get! at a call is checked with its requires text; assume is never checked" (fun () ->
    let ml = emit ~runtime_checks:true "(fn f ((a : (array int))) : int (do (assume (> 1 0)) (Array.get! a 7)))" in
    Run.contains ml "Nl_rt.check \"t.nl:1:54: requires (and (<= 0 i) (< i (alen a)))\"";
    Run.contains ml "(0 <= 7 && 7 < Array.length a);\n  Array.get a 7";
    if has ml "1 > 0" then failwith "assume checked");
  Run.register "instrument: Array.set! shares the table; a non-atomic argument is bound once" (fun () ->
    let ml = emit ~runtime_checks:true "(fn f ((a : (array int)) (n : int)) : unit (Array.set! a (+ n 1) 0))" in
    Run.contains ml "requires (and (<= 0 i) (< i (alen a)))";
    Run.contains ml "let rc_arg1 = n + 1 in");
  Run.register "instrument: the checked boundaries are the .nli refinements (Array.get!/set! of the prelude)" (fun () ->
    let bs = Nl.Boundary.checks (Testlib.tast_file ~name:"t" "(fn f () : int 1)") in
    Run.eq (Nl.Boundary.lookup bs "Array.get!" <> None) true;
    Run.eq (Nl.Boundary.lookup bs "Array.set!" <> None) true;
    Run.eq (Nl.Boundary.lookup bs "List.length" = None) true);
  Run.register "nli: an imported refined val is a signature, a checked boundary and counted in trust" (fun () ->
    let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "nl-import-refined-%d" (Unix.getpid ())) in
    (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
    Out_channel.with_open_bin (Filename.concat dir "q.nli") (fun oc ->
        output_string oc "(val half : (-> (n : {n : int | (>= n 0)}) {h : int | (<= h n)}) (shim \"Stdlib.succ\"))\n");
    let file = Filename.concat dir "t.nl" in
    let src = "(import Q (ocaml \"q.nli\"))\n(fn f ((k : int)) : int (Q.half k))\n" in
    let a = Nl.Driver.analyse ~file src in
    let f = Option.get a.tast in
    Run.eq (List.map (fun (r : Nl.Env.refined) -> (r.rname, r.rml)) f.nli_refined) [ ("Q.half", "Stdlib.succ") ];
    Run.eq a.trust.nli_refined 1;
    let ctx = Nl.Vc.make ~measures:[] f in
    (match f.tops with
    | [ TFn [ fn ] ] -> (
        match fst (Nl.Vc.check_fn ctx fn) with
        | [ o ] -> Run.eq o.origin "precondition of argument 1 of Q.half"
        | os -> failwith (Printf.sprintf "%d obligations" (List.length os)))
    | _ -> failwith "one fn");
    match Nl.Emit_file.file ~runtime_checks:true f with
    | Ok o ->
        Run.contains o.ml "(k >= 0);";
        Run.contains o.ml "(rc_res1 <= k);"
    | Error ds -> failwith (Nl.Diag.code (List.hd ds)));
  Run.register "instrument: an interop call reached through open is checked like the qualified one" (fun () ->
    let check = "(0 <= 7 && 7 < Array.length a);\n  Array.get a 7" in
    Run.contains (emit ~runtime_checks:true "(fn f ((a : (array int))) : int (Array.get! a 7))") check;
    Run.contains (emit ~runtime_checks:true "(open Array)\n(fn f ((a : (array int))) : int (get! a 7))") check;
    let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "nl-import-open-%d" (Unix.getpid ())) in
    (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
    Out_channel.with_open_bin (Filename.concat dir "q.nli") (fun oc ->
        output_string oc "(val half : (-> (n : {n : int | (>= n 0)}) {h : int | (<= h n)}) (shim \"Stdlib.succ\"))\n");
    let ml call =
      let src = "(import Q (ocaml \"q.nli\"))\n(open Q)\n(fn f ((k : int)) : int " ^ call ^ ")\n" in
      match Nl.Emit_file.file ~runtime_checks:true (Option.get (Nl.Driver.analyse ~file:(Filename.concat dir "t.nl") src).tast) with
      | Ok o -> o.ml
      | Error ds -> failwith (Nl.Diag.code (List.hd ds))
    in
    List.iter
      (fun call ->
        let o = ml call in
        Run.contains o "(k >= 0);";
        Run.contains o "(rc_res1 <= k);")
      [ "(Q.half k)"; "(half k)" ])

(* the whole predicate grammar runs (06 §8); only an abstract measure is skipped. *)
let pred_check pred ?(extra = "") () =
  emit ~runtime_checks:true (Printf.sprintf "%s(fn f ((n : int) (x : {k : int | %s})) : int 1)" extra pred)

let () =
  Run.register "instrument: / and mod are the program's checked operators, guarded by the short-circuit" (fun () ->
    let ml = pred_check "(and (<> k 0) (> (/ n k) 2) (= (mod n k) 1))" () in
    Run.contains ml "x <> 0";
    Run.contains ml "Nl_rt.div n x";
    Run.contains ml "Nl_rt.rem n x";
    Run.contains ml "&&";
    Run.eq (skipped "(fn f ((n : int) (x : {k : int | (and (<> k 0) (> (/ n k) 2))})) : int 1)") []);
  Run.register "instrument: <=>, if, true/false, Int.abs run" (fun () ->
    let ml = pred_check "(and (<=> (> k 0) (> n 0)) (> (if (> k 0) k (neg k)) 0) (> (Int.abs k) 0) true)" () in
    Run.contains ml "x > 0 = (n > 0)";
    Run.contains ml "if x > 0 then x else -x";
    Run.contains ml "Int.abs x");
  Run.register "instrument: in_range expands to the 63-bit bounds" (fun () ->
    Run.contains (pred_check "(in_range (+ k n))" ()) "-4611686018427387904 <= x + n && x + n <= 4611686018427387903");
  Run.register "instrument: a logic constant is referenced by name" (fun () ->
    Run.contains (pred_check "(< k cap)" ~extra:"(val cap : int 10)\n" ()) "x < cap");
  Run.register "instrument: an immutable field read runs" (fun () ->
    let ml =
      emit ~runtime_checks:true
        "(type pt (record (px : int) (py : int)))\n(fn f ((p : {q : pt | (> (. q px) 0)})) : int 1)"
    in
    Run.contains ml "p.px > 0");
  Run.register "instrument: a pred application is expanded inline" (fun () ->
    let extra = "(pred between ((v : int) (lo : int)) (and (> v lo) (< v (+ lo 10))))\n" in
    let ml = pred_check "(between k (+ n 1))" ~extra () in
    Run.contains ml "let rc_p";
    Run.contains ml "x > rc_p";
    Run.contains (pred_check "(between k n)" ~extra ()) "x > n && x < n + 10";
    Run.eq (skipped (extra ^ "(fn f ((n : int) (x : {k : int | (between k n)})) : int 1)")) []);
  Run.register "instrument: a name that is not a measure, pred or constant warns truthfully" (fun () ->
    let ds = Nl.Instrument.skipped (Testlib.tast_file ~name:"t" "(fn f ((x : {k : int | (> (nope k) 0)})) : int 1)") in
    match ds with
    | [ d ] -> Run.contains d.message "not a measure, a pred or a constant"
    | _ -> failwith "one skip");
  Run.register "instrument: a parameter shadowing a measure name is not captured" (fun () ->
    let src =
      "(measure size ((t : (list int))) : int (match t ([] 0) ((:: _ r) (+ 1 (size r)))))\n\
       (fn f ((size : int) (xs : {l : (list int) | (> (size l) size)})) : int 1)"
    in
    match skipped src with [ ("refine/runtime-check-skipped", _, _) ] -> () | _ -> failwith "skipped, not captured");
  Run.register "instrument: under (open Box) the abstract measure reads unqualified and runs" (fun () ->
    let fx = Run.read "nl/tests/unit/refine/abstract.nl" in
    let ds = Nl.Instrument.skipped (Testlib.tast_file ~name:"t" (fx ^ "\n(open Box)\n(fn client ((b : {b : t | (> (size b) 0)})) : int 1)\n")) in
    Run.eq ~show:(fun l -> String.concat "; " l) (List.map (fun (d : Nl.Diag.t) -> d.message) ds) [])

(* a logic constant is referenced by name, so an (open M) that rebinds it agrees with Infer. *)
let () =
  Run.register "instrument: a constant is its name, not the root literal, under an open that rebinds it" (fun () ->
    let ml = emit ~runtime_checks:true (Run.read "nl/tests/unit/refine/const-open.nl") in
    Run.contains ml "x > k";
    if has ml "x > 1" then failwith "inlined the root literal";
    Run.contains (pred_check "(< k M.cap)" ~extra:"(module M (val cap : int 10))\n" ()) "x < M.cap")

(* alen of an iarray runs as Nl_rt.Iarray.length; Iarray.length is transparent. *)
let () =
  let has ml s = let n = String.length s in let rec go i = i + n <= String.length ml && (String.sub ml i n = s || go (i + 1)) in go 0 in
  Run.register "instrument: alen of an iarray is checked with Nl_rt.Iarray.length" (fun () ->
    let ml = emit ~runtime_checks:true "(fn h ((xs : (iarray int)) (i : {i : int | (and (<= 0 i) (< i (alen xs)))})) : int (Iarray.get! xs i))" in
    Run.contains ml "i < Nl_rt.Iarray.length xs";
    if has ml " Array.length" then failwith ("Array.length on an iarray in:\n" ^ ml);
    Run.contains (emit ~runtime_checks:true "(fn h ((a : (array int)) (i : {i : int | (< i (alen a))})) : int i)") "i < Array.length a");
  Run.register "instrument: Iarray.length in a written refinement is a real check" (fun () ->
    let p = "(fn h ((xs : (iarray int)) (i : {i : int | (< i (Iarray.length xs))})) : int i)" in
    (match skipped p with [] -> () | _ -> failwith "refine/runtime-check-skipped");
    Run.contains (emit ~runtime_checks:true p) "(i < Nl_rt.Iarray.length xs)";
    let k = "(fn k ((xs : (iarray int))) : {n : int | (= n (Iarray.length xs))} (Iarray.length xs))" in
    (match skipped k with [] -> () | _ -> failwith "refine/runtime-check-skipped");
    Run.contains (emit ~runtime_checks:true k) "= Nl_rt.Iarray.length xs")

(* a product in a runtime check is OCaml's wrapping [*] (06 §2.2) *)
let init_mul () =
  Run.register "runtime: product check wraps" (fun () ->
    let src = "(fn f ((a : int) (b : int)) : int (requires (>= (* a b) 0)) (do (assert (>= (* a b) 0)) (* a b)))" in
    let ml = emit ~runtime_checks:true src in
    Run.contains ml "Nl_rt.check";
    Run.contains ml "a * b";
    Run.contains ml "requires (>= (* a b) 0)")

(* the quantifier sugar of a contract or assert runs as the list function it reads as *)
let init_quant () =
  Run.register "instrument: forall, exists and sum run as List.for_all, List.exists, List.fold_left" (fun () ->
    let src =
      "(fn f ((l : (list int)) (k : int)) : int (requires (forall ((x : int)) l (<= x k))) (ensures (exists ((x : int)) l (= x result))) (do (assert (>= (sum ((x : int)) l x) 0)) (List.length l)))"
    in
    let ml = emit ~runtime_checks:true src in
    List.iter (Run.contains ml) [ "List.for_all"; "List.exists"; "List.fold_left" ];
    Run.eq ~show:(fun s -> s) (emit ~runtime_checks:false src) (emit src));
  (* a pred is inlined wherever it runs (it has no OCaml definition), and a quantifier in
     its body runs as the list function, under a fresh binder *)
  Run.register "instrument: a pred, with or without a quantifier, runs inlined in a refinement and a requires" (fun () ->
    let src =
      "(type line (record (qty : int (lint-allow unrefined-int \"t\")))) (type order (record (cap : int (lint-allow unrefined-int \"t\")) (lines : (list line)))) \
       (pred capped ((o : order)) (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))) (pred pos ((k : int)) (> k 0)) \
       (pred light ((o : order) (k : int)) (<= (sum ((x : line)) (. o lines) (. x qty)) k)) \
       (fn f ((x : {x : order | (capped x)})) : int (requires (pos (. x cap))) (requires (light x 10)) (. x cap))"
    in
    let ml = emit ~runtime_checks:true src in
    List.iter (Run.contains ml) [ "List.for_all (fun rc_q"; "rc_p2 > 0"; "List.fold_left" ];
    (* outside the check labels (string literals), no pred name and no quantifier symbol is left *)
    let code = Str.global_replace (Str.regexp {|"[^"]*"|}) {|""|} ml in
    List.iter (fun w -> if has code w then failwith ("emitted " ^ w ^ " in " ^ ml)) [ "%"; "capped"; "pos"; "light" ]);
  (* a pred is inlined only inside a predicate, and never where a binder
     of its name is in scope; program code that calls a local of a pred's name keeps calling it *)
  Run.register "instrument: a local named like a pred is not inlined" (fun () ->
    let src =
      "(pred big ((x : int)) (> x 10))\n\
       (fn f ((y : int)) : int (requires (big y))\n\
      \  (let ((big (lambda ((z : int)) (< z 5)))) (if (big y) 1 0)))"
    in
    let ml = emit ~runtime_checks:true src in
    Run.contains ml "(y > 10)";
    Run.contains ml "let big = fun z -> z < 5 in";
    Run.contains ml "if big y then 1 else 0");
  (* a quantifier written directly in a refinement, and a pred in an ensures and an assert *)
  Run.register "instrument: a direct quantifier refinement, a pred in ensures and assert" (fun () ->
    let src =
      "(type line (record (qty : int (lint-allow unrefined-int \"t\")))) (type order (record (cap : int (lint-allow unrefined-int \"t\")) (lines : (list line)))) \
       (pred capped ((o : order)) (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))) \
       (fn g ((o : {o : order | (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap)))})) : order (ensures (capped result)) (do (assert (capped o)) o))"
    in
    let ml = emit ~runtime_checks:true src in
    let code = Str.global_replace (Str.regexp {|"[^"]*"|}) {|""|} ml in
    Run.eq ~show:string_of_int (List.length (String.split_on_char '\n' code |> List.filter (fun l -> has l "List.for_all"))) 3;
    List.iter (fun w -> if has code w then failwith ("emitted " ^ w ^ " in " ^ ml)) [ "%"; "capped" ]);
  (* a file with no pred, quantifier or lemma emits the plain runtime checks only *)
  Run.register "instrument: a pred-free file emits the plain runtime checks only" (fun () ->
    let src =
      {|(type pt (record (x : int (lint-allow unrefined-int "t")) (y : int (lint-allow unrefined-int "t"))))
(measure sx ((p : pt)) : int (match p ({x} x)))
(fn f ((n : {k : int | (> k 0)}) (ps : (list pt))) : {r : int | (>= r 0)}
  (requires (< n 100))
  (ensures (>= result n))
  (let ((g (lambda ((z : int)) (+ z 1)))
        (m (match ps ([] 0) ((:: h t) (Int.abs (sx h))))))
    (do (assert (>= n 1)) (if (> m 0) (+ (g n) m) n))))
(fn h ((a : {a : int | (and (> a 0) (< a 100))})) : int (f a []))|}
    in
    Run.eq ~show:Fun.id (String.trim (emit ~runtime_checks:true src))
      (String.trim
         {|type pt = { x : int; y : int }

let sx (p : pt) : int = match p with { x; _ } -> x

let f (n : int) (ps : pt list) : int =
  Nl_rt.check "t.nl:3:24: requires (> k 0)" (n > 0);
  Nl_rt.check "t.nl:4:13: requires (< n 100)" (n < 100);
  let result =
    let g = fun z -> z + 1 in
    let m = match ps with [] -> 0 | h :: t -> Int.abs (sx h) in
    begin
      Nl_rt.check "t.nl:8:17: assert (>= n 1)" (n >= 1);
      ();
      if m > 0 then g n + m else n
    end
  in
  Nl_rt.check "t.nl:3:65: ensures (>= r 0)" (result >= 0);
  Nl_rt.check "t.nl:5:12: ensures (>= result n)" (result >= n);
  result

let h (a : int) : int =
  Nl_rt.check "t.nl:9:24: requires (and (> a 0) (< a 100))" (a > 0 && a < 100);
  f a []|}))
;

