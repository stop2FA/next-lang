(* Refinement edge cases: each a fixture under refine/edges/ with the codes it pins, and the positive
   cases of each rule. Needs z3; skipped when it is not on PATH. *)
open Nl

let z3_available () = Sys.command "command -v z3 >/dev/null 2>&1" = 0

let with_cache f =
  let dir = Testlib.temp_file "nledges" "" in
  Sys.remove dir;
  Sys.mkdir dir 0o755;
  let old = Sys.getenv_opt "XDG_CACHE_HOME" in
  Unix.putenv "XDG_CACHE_HOME" dir;
  Fun.protect f ~finally:(fun () -> Unix.putenv "XDG_CACHE_HOME" (Option.value old ~default:""))

let reg name f =
  Run.register name (fun () -> if not (z3_available ()) then print_endline "  (skipped: z3 not on PATH)" else with_cache f)

let fixture n = Run.read ("nl/tests/unit/refine/edges/" ^ n ^ ".nl")

(* every diagnostic of the full check with refinement on (total/*, refine/*, type/* ...) *)
let diags ?(file = "test.nl") src = Diag.sort (snd (Driver.check_source ~refine:true ~file src))
let codes ?file src = List.sort compare (List.map Diag.code (diags ?file src))
let show l = "[" ^ String.concat "; " l ^ "]"
let pinned l = List.iter (fun (n, want) -> Run.eq ~show:(fun l -> n ^ ": " ^ show l) (codes ~file:(n ^ ".nl") (fixture n)) (List.sort compare want)) l
let src_codes l = List.iter (fun (src, want) -> Run.eq ~show:(fun l -> src ^ "\n  => " ^ show l) (codes src) (List.sort compare want)) l
let messages src = List.map (fun (d : Diag.t) -> d.message) (diags src)

let init () = ()
let init_all () = ()

(* a functor application whose argument is itself an application or a functor parameter is
   checked against the parameter signature through the argument's known signature. *)
let init_functor_args () =
  reg "refine edges: an application or a functor parameter as a functor argument is checked" (fun () ->
    pinned [ ("f82-functor-app-arg-app", [ "refine/violated" ]); ("f83-functor-app-in-functor", [ "refine/violated" ]) ];
    let f = "(functor F ((X : (sig (val k : {v : int | (> v 0)})))) (sig (val g : (-> (u : unit) int))) (fn g ((u : unit)) : int (/ 10 X.k)))\n" in
    src_codes
      [ ( "(functor G ((X : (sig (val k : int)))) (sig (val k : {v : int | (> v 0)})) (val k : {v : int | (> v 0)} 1))\n\
           (module C (sig (val k : int)) (val k : int 1))\n(module B (G C))\n" ^ f ^ "(module A (F B))\n",
          [] );
        ( f ^ "(functor H ((Y : (sig (val k : {v : int | (> v 1)})))) (sig (val h : (-> (u : unit) int)))\n  (module A (F Y))\n  (fn h ((u : unit)) : int (A.g ())))\n",
          [] ) ])
let init () = init (); init_functor_args ()

(* a measure arm is a predicate-grammar term over the arm's pattern variables
   (06 §3 condition 3), reads no mutable field (§3.3), and the measure body is checked as a fn. *)
let init_measure_arms () =
  reg "refine edges: a measure arm reading a mutable field is refine/bad-measure" (fun () ->
    pinned [ ("f88-mut-measure-nested", [ "refine/bad-measure" ]); ("f89-mut-measure-bool", [ "refine/bad-measure" ]) ];
    Run.contains (String.concat "\n" (messages (fixture "f89-mut-measure-bool"))) "arm reads mutable field `left`";
    Run.contains (String.concat "\n" (messages (fixture "f88-mut-measure-nested"))) "arm reads mutable field `n`";
    (* an immutable field still reads *)
    src_codes [ ("(type t (record (left : int) (mutable hits : int)))\n(measure pos ((c : t)) : bool (match c ({left} (> left 0))))\n", []) ]);
  reg "refine edges: a measure arm outside the predicate grammar is refine/bad-measure" (fun () ->
    pinned
      [ ("f116-measure-div", [ "refine/bad-measure" ]); ("f117-measure-mod-lit0", [ "refine/bad-measure" ]);
        (* a product of two pattern variables is in the grammar *)
        ("f121-measure-nonlinear", []) ];
    src_codes
      [ ("(measure m ((l : (list int))) : int (match l ([] 0) ((:: h t) (/ h 2))))\n", []);
        ("(val k : int 3)\n(measure m ((l : (list int))) : int (match l ([] 0) ((:: h t) (+ (* k h) (m t)))))\n", []);
        ("(measure m ((l : (list int))) : int (match l ([] 0) ((:: h t) (let ((x h)) x))))\n", [ "refine/bad-measure" ]);
        ("(measure m ((l : (list string))) : int (match l ([] 0) ((:: h t) (String.length h))))\n", []) ];
    Run.contains (String.concat "\n" (messages (fixture "f116-measure-div"))) "not in the predicate grammar");
  reg "refine edges: the bad-measure message names a prelude callee once; a string parameter is refine/bad-measure" (fun () ->
    Run.eq ~show:show
      (messages "(measure m ((l : (list (array int)))) : int (match l ([] 0) ((:: h t) (Array.get! h 0))))\n")
      [ "arm calls `Array.get!`, which is not a measure" ];
    src_codes [ ("(measure m ((s : string)) : int (match s (_ 0)))\n", [ "refine/bad-measure" ]) ])
let init () = init (); init_measure_arms ()

(* in a recursive group where a member declares (decreases), every member declares one (or is
   (partial)); each call between members decreases one shared order; a member used as a value has
   no call to check. *)
let init_decreases_groups () =
  reg "refine edges: a mixed decreases group is total/no-decrease on the member without a measure" (fun () ->
    pinned [ ("f98-mutual", [ "total/no-decrease" ]) ];
    Run.contains (String.concat "\n" (messages (fixture "f98-mutual"))) "every member of a group with (decreases) must declare a measure";
    let nat = "(type nat {n : int | (>= n 0)})\n" in
    src_codes
      [ (* both measured: f -> g keeps n, g -> f drops it *)
        ( nat ^ "(fn f ((n : nat)) : int (decreases n) (if (= n 0) 0 (g n)))\n(fn g ((n : nat)) : int (decreases n) (if (= n 0) 0 (f (- n 1))))\n",
          [ "refine/decreases" ] );
        ( nat ^ "(fn f ((n : nat)) : int (decreases (+ (* 2 n) 1)) (if (= n 0) 0 (g n)))\n(fn g ((n : nat)) : int (decreases (* 2 n)) (if (= n 0) 0 (f (- n 1))))\n",
          [] );
        (* the same argument round the cycle cannot decrease *)
        ( nat ^ "(fn f ((n : nat)) : int (decreases n) (if (= n 0) 0 (g n)))\n(fn g ((n : nat)) : int (decreases n) (f n))\n",
          [ "refine/decreases"; "refine/decreases" ] );
        (* a (partial) mate needs no measure *)
        ( nat ^ "(fn f ((n : nat)) : int (decreases n) (if (= n 0) 0 (g n)))\n(fn g ((n : nat)) : int (partial \"loop\") (f n))\n",
          [] ) ]);
  reg "refine edges: a (decreases) function used as a value is refine/decreases" (fun () ->
    src_codes
      [ ("(fn f ((n : int)) : int (decreases 0) (List.fold_left (lambda ((a : int) (x : int)) (+ a x)) 0 (List.map f [n])))\n", [ "refine/decreases" ]);
        ("(fn f ((n : int)) : int (decreases 0) (let ((g f)) (g n)))\n", [ "refine/decreases" ]) ])
let init () = init (); init_decreases_groups ()

(* a function value flowing into a refined arrow type is checked where it flows: a lambda's
   body under the target's parameter refinements, a named or typed function by refined subtyping,
   anything else fails (origin "function value"). An unrefined target trusts nothing. *)
let init_fn_values () =
  reg "refine edges: a lambda stored or returned at a refined arrow type is checked" (fun () ->
    pinned
      [ ("f122-ho-ret", [ "refine/postcondition" ]); ("f125-ho-stored", [ "refine/violated" ]);
        ("f126-ho-option", [ "refine/postcondition" ]); ("f128-ho-ctor", [ "refine/violated" ]);
        ("run-f126", [ "refine/postcondition" ]);
        (* a sig val typed by an alias of a refined arrow is checked through the alias *)
        ("sig_alias_arrow_bad", [ "refine/violated" ]); ("sig_alias_arrow_ok", []) ];
    let nat = "(type nat {v : int | (<= 0 v)})\n" in
    src_codes
      [ (nat ^ "(fn mk ((u : unit)) : (-> (x : nat) nat) (lambda ((x : int)) (+ x 1)))\n", [ "refine/postcondition" ]);
        (nat ^ "(fn mk ((u : unit)) : (-> (x : nat) nat) (lambda ((x : int)) (if (< x 100) (+ x 1) x)))\n", []);
        (nat ^ "(type h (record (g : (-> (x : int) nat))))\n(fn mk ((u : unit)) : h {g (lambda ((x : int)) (if (< x 0) 0 x))})\n", []);
        (nat ^ "(fn mk ((u : unit)) : (option (-> (x : int) nat)) (Some (lambda ((x : int)) 0)))\n", []);
        (* a named fn by its signature; a parameter by its written type *)
        (nat ^ "(fn one ((x : int)) : nat 1)\n(fn mk ((u : unit)) : (option (-> (x : int) nat)) (Some one))\n", []);
        (nat ^ "(fn neg1 ((x : int)) : int -1)\n(fn mk ((u : unit)) : (option (-> (x : int) nat)) (Some neg1))\n", [ "refine/postcondition" ]);
        (nat ^ "(fn mk ((g : (-> (x : int) int))) : (-> (x : int) nat) g)\n", [ "refine/postcondition" ]);
        (nat ^ "(fn mk ((o : (option (-> (x : int) int)))) : (option (-> (x : int) nat)) o)\n", [ "refine/postcondition" ]);
        (nat ^ "(fn mk ((o : (option (-> (x : int) nat)))) : (option (-> (x : int) nat)) o)\n", []);
        (* an unrefined target: nothing is trusted later, nothing to check *)
        ("(fn mk ((u : unit)) : (option (-> (x : int) int)) (Some (lambda ((x : int)) -1)))\n", []) ])
let init () = init (); init_fn_values ()

(* / and mod as values are the eta-expanded (lambda (a d) (/ a d)): the divisor obligation has
   no hypothesis unless the target arrow type refines the divisor. *)
let init_div_values () =
  reg "refine edges: / and mod used as values are refine/precondition" (fun () ->
    pinned
      [ ("f132-div-value", [ "refine/precondition" ]); ("f133-div-alias", [ "refine/precondition" ]);
        ("f134-mod-fold", [ "refine/precondition" ]) ];
    let d = List.hd (diags (fixture "f134-mod-fold")) in
    Run.contains d.message "the divisor of `mod` used as a value";
    Run.contains (String.concat "\n" (List.map (fun (x : Diag.fix) -> x.title) d.fixes)) "wrap the operator in a lambda with a guard";
    let ap = "(fn ap ((f : (-> (a : int) (d : {d : int | (<> d 0)}) int)) (x : int)) : int (f x 3))\n" in
    src_codes
      [ (ap ^ "(fn g ((x : int)) : int (ap / x))\n", []);
        (ap ^ "(fn g ((x : int)) : int (ap mod x))\n", []);
        ("(fn ap ((f : (-> (a : int) (d : int) int)) (x : int)) : int (f x 3))\n(fn g ((x : int)) : int (ap / x))\n", [ "refine/precondition" ]);
        ("(fn f ((l : (list int))) : (list int) (List.map (lambda ((h : int)) (if (= h 0) 0 (/ 10 h))) l))\n", []) ])
let init () = init (); init_div_values ()

(* a new cell's contents are checked covariantly against the expected type; a polymorphic call
   instantiates its type variables from what is known of the arguments and the expected result. *)
let init_cells () =
  let nat = "(type nat {v : int | (<= 0 v)})\n" in
  reg "refine edges: refined cells can be built and used through the prelude" (fun () ->
    pinned [ ("p57-arrnat", []); ("p58-refnat", []); ("p59-listnat", []); ("p60-iarr", []); ("p138-mkref", []) ];
    src_codes
      [ (nat ^ "(fn mk ((u : unit)) : (ref nat) (ref 3))\n", []);
        (nat ^ "(fn mk ((u : unit)) : (array nat) (Array.make 3 1))\n", []);
        (nat ^ "(fn g ((a : (array nat))) : int (if (> (Array.length a) 0) (let ((r (Array.get! a 0))) (do (assert (<= 0 r)) r)) 0))\n", []);
        (nat ^ "(fn mk ((u : unit)) : (array nat) (Array.init 3 (lambda ((i : int)) 1)))\n", []);
        (nat ^ "(type c (record (cell : (ref nat))))\n(fn mk ((u : unit)) : c {cell (ref 0)})\n", []);
        (nat ^ "(fn f ((l : (list nat))) : (array int) (Array.of_list l))\n", []);
        ("(type digit {d : int | (and (<= 0 d) (<= d 9))})\n(fn clamp ((d : digit)) : digit (if (> d 5) 5 d))\n\
          (fn f ((l : (list digit))) : (list digit) (List.map clamp l))\n", []) ]);
  reg "refine edges: what a new or aliased cell holds is still checked" (fun () ->
    src_codes
      [ (nat ^ "(fn mk ((x : int)) : (ref nat) (ref x))\n", [ "refine/postcondition" ]);
        (nat ^ "(fn mk ((x : int) (n : nat)) : (array nat) (Array.make n x))\n", [ "refine/precondition" ]);
        (nat ^ "(fn f ((a : (array nat))) : unit (if (> (Array.length a) 0) (Array.set! a 0 -1) ()))\n", [ "refine/precondition" ]);
        (nat ^ "(fn f ((r : (ref nat))) : (ref int) r)\n", [ "refine/postcondition" ]);
        (nat ^ "(fn f ((a : (array nat))) : (array int) (Array.map (lambda ((x : int)) x) a))\n", []);
        (nat ^ "(fn f ((l : (list int))) : (list nat) (List.map (lambda ((x : int)) x) l))\n", [ "refine/precondition" ]);
        (nat ^ "(fn put ((a : (array e)) (x : e)) : unit (if (> (Array.length a) 0) (Array.set! a 0 x) ()))\n\
                (fn f ((a : (array nat))) : unit (put a -1))\n", [ "refine/precondition" ]);
        (nat ^ "(fn f ((a : (array nat)) (b : (array int))) : unit (if (and (> (Array.length a) 0) (> (Array.length b) 0)) (Array.set! a 0 (Array.get! b 0)) ()))\n",
          [ "refine/precondition" ]);
        (* the element type of a list passed in is what the fn is applied to *)
        ("(type digit {d : int | (and (<= 0 d) (<= d 9))})\n(fn clamp ((d : digit)) : digit (if (> d 5) 5 d))\n\
          (fn f ((l : (list int))) : (list digit) (List.map clamp l))\n", [ "refine/precondition" ]) ])
let init () = init (); init_cells ()

(* (: e {v : T | p}) is checked (origin "annotation"), then assumed. *)
let init_annotations () =
  reg "refine edges: a refined expression annotation is checked then assumed" (fun () ->
    pinned [ ("f17-annot-unchecked", [ "refine/violated" ]); ("f17b-annot-assumed", [ "refine/violated" ]); ("f17c", [ "refine/violated" ]) ];
    let d = List.hd (diags (fixture "f17-annot-unchecked")) in
    Run.contains d.message "for the annotation";
    src_codes
      [ ("(fn f ((x : int)) : int (if (> x 0) (let ((y (: x {v : int | (> v 0)}))) (/ 10 y)) 0))\n", []);
        ("(fn f ((x : int)) : {r : int | (> r 0)} (if (> x 0) (: x {v : int | (> v 0)}) 1))\n", []);
        ("(fn f ((x : int) (n : int)) : int (if (< x n) (let ((y (: x {v : int | (< v n)}))) y) 0))\n", []);
        ("(type nat {v : int | (<= 0 v)})\n(fn f ((u : unit)) : (ref nat) (: (ref 3) (ref nat)))\n", []);
        ("(type nat {v : int | (<= 0 v)})\n(fn f ((u : unit)) : (ref int) (: (ref 3) (ref nat)))\n", [ "refine/postcondition" ]) ])
let init () = init (); init_annotations ()

(* --runtime-checks expands refinement aliases before deciding what to check. *)
let init_alias_checks () =
  let ml src =
    match Emit_file.file ~runtime_checks:true (Testlib.tast_file ~name:"t" src) with Ok o -> o.ml | Error ds -> failwith (Diag.code (List.hd ds))
  in
  let count needle s =
    let n = String.length needle in
    let rec go i acc = if i + n > String.length s then acc else go (i + 1) (if String.sub s i n = needle then acc + 1 else acc) in
    go 0 0
  in
  Run.register "refine edges: a parameter or result written with a refinement alias is checked at run time" (fun () ->
    let nat = "(type nat {v : int | (<= 0 v)})\n" in
    Run.eq ~show:string_of_int (count "Nl_rt.check" (ml (nat ^ "(fn f ((x : nat)) : int x)\n"))) 1;
    Run.eq ~show:string_of_int (count "Nl_rt.check" (ml (nat ^ "(fn g ((x : int)) : nat (Int.abs x))\n"))) 1;
    Run.eq ~show:string_of_int (count "Nl_rt.check" (ml (nat ^ "(type pos {p : nat | (> p 0)})\n(fn h ((x : pos)) : int x)\n"))) 2;
    Run.contains (ml (nat ^ "(fn f ((x : nat)) : int x)\n")) "requires (<= 0 v)")
let init () = init (); init_alias_checks ()

(* no internal name ([%k], a shadowed [x%2], a resolved [%M.f]) in any user-visible text of any
   diagnostic over the examples and every refinement fixture. *)
let init_internal_names () =
  reg "refine edges: no % in any diagnostic over examples and fixtures" (fun () ->
    let root = Run.repo_root () in
    let dir d = List.map (fun f -> Filename.concat d f) (List.filter (fun f -> Filename.check_suffix f ".nl") (Array.to_list (Sys.readdir (Filename.concat root d)))) in
    let files =
      dir "examples" @ dir "nl/tests/unit/refine" @ dir "nl/tests/unit/refine/soundness" @ dir "nl/tests/unit/refine/edges" @ dir "nl/tests/unit/refine/param"
    in
    let bad =
      List.concat_map
        (fun f ->
          let src = Run.read f in
          List.filter_map
            (fun (d : Diag.t) ->
              let j = Yojson.Safe.to_string (Diag.to_json d) in
              if String.contains j '%' then Some (Filename.basename f ^ ": " ^ j) else None)
            (diags ~file:(Filename.basename f) src))
        files
    in
    Run.eq ~show:(String.concat "\n") bad [];
    if List.length files < 250 then failwith (Printf.sprintf "only %d files scanned" (List.length files)));
  reg "refine edges: shadowed binders and deep components read as written; model keys are distinct" (fun () ->
    Run.eq ~show (messages (fixture "f07-shadow")) [ "cannot show (> x 0) for the result of `f`; fails for x=1" ];
    Run.eq ~show (messages (fixture "f14-listsub")) [ "cannot show (<= 0 v) for the result of `h`: an element" ];
    Run.eq ~show (messages (fixture "f13-refvariance")) [ "cannot show (<= 0 v) for argument 1 of f: the contents" ];
    let d = List.hd (diags (fixture "f22-match-eq")) in
    match d.counterexample with
    | Some (`Assoc l) -> (
        match List.assoc_opt "model" l with
        | Some (`Assoc m) -> let ks = List.map fst m in Run.eq ~show (List.sort_uniq compare ks) (List.sort compare ks)
        | _ -> failwith "no model")
    | _ -> failwith "no counterexample")
let init () = init (); init_internal_names ()

(* liquid weakening drops every candidate the solver's model falsifies in one step (Houdini). *)
let chain n =
  let b = Buffer.create 256 in
  Buffer.add_string b "(fn f ((x : {x : int | (>= x 0)})) : {r : int | (>= r 0)}\n  (let (";
  let prev = ref "x" in
  for i = 1 to n do
    Buffer.add_string b (Printf.sprintf "(a%d (match %s (0 1) (1 2) (_ %s)))\n        " i !prev !prev);
    prev := Printf.sprintf "a%d" i
  done;
  Buffer.add_string b (Printf.sprintf ")\n    %s))\n" !prev);
  Buffer.contents b

let liquid_stats src =
  let a = Driver.analyse ~file:"t.nl" src in
  let f = match a.tast with Some f -> f | None -> failwith "does not typecheck" in
  let ctx = Vc.make ~measures:(Ast.measure_names a.core) f in
  let fn = List.find_map (function Tast.TFn [ g ] -> Some g | _ -> None) f.tops |> Option.get in
  let _, ks = Vc.check_fn ctx fn in
  match Solver.start () with
  | Error `Missing -> failwith "no z3"
  | Ok s -> Fun.protect ~finally:(fun () -> Solver.stop s) (fun () -> snd (Liquid.solve s ~cache:false ~rlimit:Solver.default_rlimit ks))

let init_weakening () =
  reg "refine edges: the chain benchmark's weakening needs far fewer queries than candidates removed" (fun () ->
    let st = liquid_stats (chain 10) in
    if st.queries * 2 >= st.steps then failwith (Printf.sprintf "%d queries for %d steps" st.queries st.steps);
    Run.eq ~show (codes (chain 10)) [])
let init () = init (); init_weakening ()

(* A refined file-level sig is checked against its file; property bodies are
   refinement-checked like test bodies. *)
let init_file_sig_property () =
  reg "refine edges: a refined file sig is checked against its file per val" (fun () ->
    src_codes
      [ ("(sig S (val f : (-> (x : int) {r : int | (> r x)})))\n(fn f ((x : int)) : int x)\n", [ "refine/violated" ]);
        ("(sig S (val f : (-> (x : int) {r : int | (> r x)})))\n(fn f ((x : {x : int | (< x 100)})) : {r : int | (> r x)} (+ x 1))\n", [ "refine/violated" ]);
        ("(sig S (val f : (-> (x : {x : int | (< x 100)}) {r : int | (> r x)})))\n(fn f ((x : {x : int | (< x 100)})) : {r : int | (> r x)} (+ x 1))\n", []);
        ("(sig S (val k : {v : int | (> v 0)}))\n(val k : int 0)\n", [ "refine/violated" ]) ]);
  reg "refine edges: a property body is refinement-checked; its arguments are one value each" (fun () ->
    src_codes
      [ ("(property \"p\" ((x Gen.int)) (= (/ 10 x) 1))\n", [ "refine/precondition" ]);
        ("(property \"p\" ((x Gen.int)) (if (= x 0) true (= (/ 10 x) (/ 10 x))))\n", []);
        ("(fn pos ((x : int)) : int (requires (> x 0)) x)\n(property \"p\" ((x Gen.nat)) (if (> x 0) (> (pos x) 0) true))\n", []) ])
let init () = init (); init_file_sig_property ()

(* an abstract measure with a body runs under --runtime-checks (qualified, or opened). *)
let init_measure_runtime () =
  Run.register "refine edges: Example 6's quota is checked at run time, through (open Conn) too" (fun () ->
    let f = Testlib.tast_file ~name:"refine-6" (Run.read "examples/refine-6.nl") in
    Run.eq ~show:(fun l -> String.concat "; " l) (List.map (fun (d : Diag.t) -> d.message) (Instrument.skipped f)) [])
let init () = init (); init_measure_runtime ()

(* an intermediate whose wrapping guard is false in the model is not in the counterexample. *)
let init_wrapped_model () =
  reg "refine edges: a wrapped intermediate is hidden from the counterexample when its guard is false" (fun () ->
    let d = List.hd (diags "(fn g ((y : int) (w : int)) : int (/ 10 (+ y w)))\n") in
    match d.counterexample with
    | Some (`Assoc l) -> (
        match List.assoc_opt "model" l with
        | Some (`Assoc m) ->
            let k = List.map fst m in
            if List.mem "(+ y w)" k then
              (match (List.assoc_opt "y" m, List.assoc_opt "w" m) with
              | Some (`Int y), Some (`Int w) when y + w >= y = (w >= 0) -> ()
              | _ -> failwith ("a wrapped (+ y w) is shown: " ^ String.concat ", " k))
        | _ -> failwith "no model")
    | _ -> failwith "no counterexample")
let init () = init (); init_wrapped_model ()

(* The wrap note ("holds in ℤ, fails only because the arithmetic may wrap") is a labelled secondary span, not part of the
   headline, which stays within the 160-byte cap untruncated (10 §1). *)
let has_sub hay needle = try Run.contains hay needle; true with Failure _ -> false
let init_wrap_note () =
  reg "refine edges: the wrap note is a secondary label; the headline is untruncated and <= 160 bytes" (fun () ->
    let d = List.find (fun (d : Diag.t) -> Diag.code d = "refine/postcondition") (diags ~file:"f136.nl" (fixture "f136-abs-pred")) in
    if String.length d.message > 160 then failwith "headline over 160 bytes";
    if String.ends_with ~suffix:"\xe2\x80\xa6" d.message then failwith ("headline truncated: " ^ d.message);
    if has_sub d.message "holds in" then failwith "note is in the headline";
    if not (List.exists (fun (_, l) -> has_sub l "holds in \xe2\x84\xa4, fails only because the arithmetic may wrap (06 \xc2\xa72.2)") d.secondary) then
      failwith "no secondary carries the wrap note")
let init () = init (); init_wrap_note ()

(* a function value at a type-variable position instantiated to a refined arrow is
   refine/unsupported (not violated), and a goal over such a value reads "the result of `h`". *)
let init_poly_fn () =
  reg "refine edges: a function value at a polymorphic position is refine/unsupported" (fun () ->
    pinned [ ("poly-fn-box", [ "refine/precondition"; "refine/unsupported" ]) ];
    Run.contains (String.concat "\n" (messages (fixture "poly-fn-box")))
      "a function value at a polymorphic position is not checked; annotate the arrow type");
  reg "refine edges: the goal names the function value's result, not the function" (fun () ->
    let m = String.concat "\n" (messages (fixture "arg-list-var")) in
    Run.contains m "the result of `h`";
    if has_sub m "(> h 0)" then failwith ("function name shown as its result: " ^ m))
let init () = init (); init_poly_fn ()

(* the bad-measure message names a deref term; a counterexample summary does not
   repeat one key for two list-literal intermediates. *)
let init_deref_counterexample () =
  reg "refine edges: a deref arm is named in the bad-measure message" (fun () ->
    Run.contains (String.concat "\n" (messages (fixture "deref-measure"))) "`(deref r)` is not a predicate term");
  reg "refine edges: the counterexample summary numbers alike atoms" (fun () ->
    let m = String.concat "\n" (messages (fixture "overflow-count")) in
    Run.contains m "(m _) (2)=")
let init () = init (); init_deref_counterexample ()
