(* OCaml emission (11). The tests, registered at module initialisation. *)

let emit s = match Nl.Emit_file.file (Testlib.tast_file ~name:"t" s) with Ok o -> o | Error ds -> failwith (Nl.Diag.code (List.hd ds))
let () = Run.register "emit: shape example matches 11 §9 (a)" (fun () ->
  let o = emit (Run.read "examples/shape.nl") in
  Run.eq o.ml "type shape = Circle of float | Rect of float * float | Empty\n\nlet area (s : shape) : float =\n  match s with\n  | Circle r -> 3.14159 *. (r *. r)\n  | Rect (w, h) -> w *. h\n  | Empty -> 0.0\n")
let () = Run.register "emit: parse-port matches 11 §9 (b)" (fun () ->
  let o = emit (Run.read "examples/parse-port.nl") in
  Run.contains o.ml "let parse_int (s : string) : (int, [ `BadInt of string ]) result =";
  Run.contains o.ml "(parse_int s :> (_, [ `BadInt of string | `OutOfRange of int ]) result)";
  Run.contains o.ml "(fun p -> Ok (p + 1))")
let () = Run.register "emit: names" (fun () ->
  Run.eq (Nl.Mlname.value "foo-bar") "foo_bar"; Run.eq (Nl.Mlname.value "empty?") "is_empty";
  Run.eq (Nl.Mlname.value "set!") "set"; Run.eq (Nl.Mlname.value "end") "end_"; Run.eq (Nl.Mlname.modname "my-mod") "My_mod")
let () = Run.register "emit: name collision" (fun () ->
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(val foo-bar : int 1)\n(val foo_bar : int 2)")) ["emit/name-collision"];
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(val empty? : bool true)\n(val is-empty : bool false)")) ["emit/name-collision"])
let () = Run.register "emit: user length does not shadow prelude call" (fun () ->
  let o = emit "(fn length ((l : (list int))) : int 7)\n(val n : int (List.length [ 1 ]))\n(val m : int (length [1]))" in
  Run.contains o.ml "let n : int = List.length [ 1 ]";
  Run.contains o.ml "let m : int = length [ 1 ]")
let () = Run.register "emit: anf order" (fun () ->
  let o = emit "(fn next! ((c : (ref int))) : int (do (set! c (+ (deref c) 1)) (deref c)))\n(fn f ((a : int) (b : int)) : int (+ a b))\n(val v : int (let ((c (ref 0))) (f (next! c) (next! c))))" in
  Run.contains o.ml "let t1 = next c in\n  let t2 = next c in\n  f t1 t2")
let () = Run.register "emit: gotchas 1-3" (fun () ->
  let o = emit "(fn f ((a : (option int)) (b : (option int))) : int (match a ((Some x) (match b ((Some y) (+ x y)) (None x))) (None 0)))\n(fn g ((c : bool) (r : (ref int))) : unit (if c (do (set! r 1) (set! r 2)) ()))\n(fn h ((x : int)) : int (- x 1))\n(val k : int (h -1))" in
  List.iter (Run.contains o.ml) ["begin match b with"; "then begin"; "x - 1"; "h (-1)"])
let () = Run.register "emit: row subtraction alias pattern" (fun () ->
  let o = emit "(fn g ((n : int)) : (result int (| NotFound Other (Bad int))) (match n (0 (Error NotFound)) (1 (Error Other)) (2 (Error (Bad n))) (_ (Ok n))))\n(fn f ((n : int)) : (result int (| Other (Bad int))) (match (g n) ((Ok v) (Ok v)) ((Error NotFound) (Ok 0)) ((Error e) (Error e))))" in
  Run.contains o.ml "Error ((`Bad _ | `Other) as e) -> Error e")
let () = Run.register "emit: dune project files" (fun () ->
  let files = Nl.Dune_gen.project ~name:"demo" ~requires:["yojson"] ~has_main:true in
  Run.eq (List.assoc "src/dune" files) "(library\n (name demo)\n (libraries nl_rt yojson))\n";
  Run.eq (List.assoc "bin/dune" files) "(executable\n (name main)\n (libraries demo eio_main nl_rt))\n";
  Run.eq (List.assoc ".ocamlformat" files) "version = 0.28.1\nprofile = default\nmargin = 80\n")

(* dune exposes a library's same-named module directly *)
let () = Run.register "emit: bin/main.ml entry path" (fun () ->
  Run.eq (Nl.Dune_gen.main_entry ~lib:"shadow" "Shadow") "Shadow";
  Run.eq (Nl.Dune_gen.main_entry ~lib:"main_lib" "Main") "Main_lib.Main";
  Run.eq (Nl.Dune_gen.main_entry ~lib:"demo" "Shape") "Demo.Shape")

let () = Run.register "emit: deref of a field is parenthesised" (fun () ->
  let o = emit "(type cell (record (c : (ref int)) (mutable n : int)))\n(fn get ((r : cell)) : int (deref (. r c)))" in
  Run.contains o.ml "let get (r : cell) : int = !(r.c)")
let () = Run.register "emit: prelude calls through open keep their OCaml path" (fun () ->
  let o = emit "(open List)\n(fn k ((l : (list int))) : (option int) (hd? l))\n(fn ln ((l : (list int))) : int (length l))" in
  Run.contains o.ml "Nl_rt.List.hd_opt l"; Run.contains o.ml "List.length l")
let () = Run.register "emit: => evaluates its right operand strictly" (fun () ->
  let o = emit "(fn imp ((r : (ref int))) : bool (=> false (do (set! r 1) true)))" in
  Run.contains o.ml "let t1 =";
  Run.contains o.ml "(not false) || t1")
let () = Run.register "emit: local name collisions" (fun () ->
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(fn loc ((a : int)) : int (let ((a-b 1) (a_b 2)) a-b))")) ["emit/name-collision"];
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(fn p ((a-b : int) (a_b : int)) : int a-b)")) ["emit/name-collision"];
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(fn q ((o : (option int))) : int (match o ((Some x) x) (None 0)))")) [])
let () = Run.register "emit: trailing ! colliding in scope gets _mut" (fun () ->
  let o = emit "(fn push ((x : int)) : int x)\n(fn push! ((x : int)) : int (push x))\n(val v : int (push! 1))" in
  Run.contains o.ml "let push_mut (x : int) : int = push x";
  Run.contains o.ml "let v : int = push_mut 1")
let () = Run.register "emit: file sig mentioning an inner module is unsupported" (fun () ->
  let ds = Testlib.emit_diags "(sig T (val nel : (-> int (option (Nel.t int)))))\n(module Nel (type (t a) (| (One a))) (fn one ((x : a)) : (t a) (One x)))\n(fn nel ((x : int)) : (option (Nel.t int)) (Some (Nel.one x)))" in
  Run.eq (List.map Nl.Diag.code ds) ["emit/unsupported"];
  Run.eq (List.hd ds).message "file signature mentions inner module Nel; this is not supported")
let () = Run.register "emit: ANF names avoid OCaml spellings in the definition" (fun () ->
  let o = emit "(fn t1! ((x : int)) : int x)\n(fn bump! ((r : (ref int))) : int (do (set! r 1) 1))\n(fn cap ((r : (ref int))) : (tuple int int int) (tuple (t1! 1) (bump! r) (t1! 2)))" in
  Run.contains o.ml "let t2 = t1 1 in\n  let t3 = bump r in\n  let t4 = t1 2 in\n  (t2, t3, t4)")
let () = Run.register "emit: record patterns are open, root dune keeps warnings non-fatal" (fun () ->
  let o = emit "(type p (record (x : int) (y : int)))\n(fn gx ((v : p)) : int (match v ({x} x)))" in
  Run.contains o.ml "{ x; _ }";
  let files = Nl.Dune_gen.project ~name:"demo" ~requires:[] ~has_main:false in
  Run.eq (List.assoc "dune" files) "(env\n (_\n  (flags (:standard -warn-error -a))))\n")
let () = Run.register "emit: type a. names avoid declared type names" (fun () ->
  let o = emit "(type a (| X))\n(fn cnt ((l : (list b)) (q : a)) : int (match l ([] 0) ((:: _ t) (+ 1 (cnt t q)))))" in
  Run.contains o.ml "let rec cnt : type a1. a1 list -> a -> int")
let () = Run.register "emit: Eio main" (fun () ->
  let f = Testlib.tast_file ~name:"hello" "(fn main ((env : Eio.env)) : unit (Eio.Flow.copy_string \"hi\\n\" (Eio.Stdenv.stdout env)))" in
  Run.eq (Nl.Emit_file.has_main f) true;
  Run.eq (Nl.Emit_file.main_ml ~target:Nl.Target.Ocaml ~module_name:"Hello") "let () = Eio_main.run Hello.main\n";
  (match Nl.Emit_file.findlib_requires f with Ok l -> Run.eq (List.mem "eio_main" l) true | Error _ -> failwith "requires");
  let o = emit "(fn main ((env : Eio.env)) : unit (Eio.Flow.copy_string \"hi\\n\" (Eio.Stdenv.stdout env)))" in
  Run.contains o.ml "let main (env : Eio_unix.Stdenv.base) : unit =")

(* a repeated sig name is parse/duplicate-binder, before emission *)
let () = Run.register "emit: a module type defined twice is a duplicate definition" (fun () ->
  Run.eq (Testlib.codes "(val z : int 0)\n(sig ORD (type t))\n(sig ORD (type u))") ["parse/duplicate-binder"])

(* a failed dune build becomes one emit/ocaml-error at the nearest preceding definition. *)
let () = Run.register "emit: dune build failure maps to the preceding definition" (fun () ->
  let src = "(fn f ((x : int)) : int x)\n\n(fn g ((x : int)) : int (+ x 1))\n" in
  let a, r = Nl.Driver.check_and_emit ~file:"m.nl" src in
  let o = match r with Ok o -> o | Error () -> failwith "emit" in
  let out = "File \"src/m.ml\", line 3, characters 4-5:\n3 | let g (x : int) : int = x + 1\n        ^\nError: This expression has type int\n" in
  let d = Nl.Tools.ocaml_error_of_build ~ml_file:"m.ml" ~map:o.map ~core:a.core ~file:"m.nl" out in
  Run.eq d.code "emit/ocaml-error";
  Run.eq d.primary.path [ 1 ];
  Run.eq d.primary.span.start.line 3;
  Run.eq d.message "OCaml rejected the emitted code (src/m.ml, line 3): Error: This expression has type int";
  let d = Nl.Tools.ocaml_error_of_build ~ml_file:"m.ml" ~map:o.map ~core:a.core ~file:"m.nl" "boom\n" in
  Run.eq d.primary.path [ 0 ])
let init () = ()

let () = Run.register "emit: an inner binder spelled like a referenced outer name collides" (fun () ->
  (* the lambda's t1 would capture the reference to t1! (emitted [t1 t1]) *)
  let ds =
    Testlib.emit_diags
      "(fn t1! ((x : int)) : int x)\n(fn bump! ((r : (ref int))) : int (do (set! r 1) 1))\n(fn cap ((r : (ref int))) : (-> int int) (lambda ((t1 : int)) (+ (bump! r) (t1! t1))))"
  in
  Run.eq (List.map Nl.Diag.code ds) [ "emit/name-collision" ];
  let d = List.hd ds in
  Run.eq d.message "t1! and t1 both map to the OCaml name t1; t1 would capture the reference to t1!";
  Run.eq (List.map (fun ((s : Nl.Diag.span_info), _) -> s.span.start.line) d.secondary) [ 1 ];
  (* reported at the binder atom itself: the lambda's parameter t1 *)
  Run.eq d.primary.path [ 2; 5; 1; 0; 0 ];
  Run.eq (d.primary.span.start.line, d.primary.span.start.col, d.primary.span.stop.col) (3, 52, 54);
  (* a parameter, a let binder and a match binder capture the same way, each at its atom *)
  let at src = List.map (fun (d : Nl.Diag.t) -> (d.code, d.primary.path, d.primary.span.start.col)) (Testlib.emit_diags src) in
  Run.eq (at "(fn t1! ((x : int)) : int x)\n(fn f ((t1 : int)) : int (t1! t1))") [ ("emit/name-collision", [ 1; 2; 0; 0 ], 9) ];
  Run.eq (at "(fn t1! ((x : int)) : int x)\n(fn f ((y : int)) : int (let ((t1 y)) (t1! t1)))") [ ("emit/name-collision", [ 1; 5; 1; 0; 0 ], 32) ];
  Run.eq (at "(fn a-b ((x : int)) : int x)\n(fn f ((o : (option int))) : int (match o ((Some a_b) (a-b a_b)) (None 0)))")
    [ ("emit/name-collision", [ 1; 5; 2; 0; 1 ], 50) ])

let () = Run.register "emit: shadowing the same nl name, or an unreferenced outer name, is fine" (fun () ->
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(val x : int 1)\n(fn f ((y : int)) : int (let ((x y)) (+ x 1)))")) [];
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(fn t1! ((x : int)) : int x)\n(fn f ((y : int)) : (-> int int) (lambda ((t1 : int)) (+ t1 y)))")) [];
  (* the reference is outside the binder's scope *)
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(fn t1! ((x : int)) : int x)\n(fn f ((y : int)) : int (+ (t1! y) (let ((t1 y)) t1)))")) [])

let () = Run.register "emit: a test form registers with Nl_rt.Test" (fun () ->
  let o = emit "(fn f ((x : int)) : int (+ x 1))\n(test \"f one\" (= (f 1) 2))\n(fn g ((x : int)) : int (f x))" in
  Run.contains o.ml "let () = Nl_rt.Test.add_unit \"f one\" (fun () -> f 1 = 2)";
  (* the registration consumes its own line in the source map: g maps to its own let *)
  Run.eq (List.map (fun ((s : Nl.Loc.span), (l, _)) -> (s.start.line, l)) o.map) [ (1, 1); (3, 3) ])

let () = Run.register "emit: a capture by an earlier let binder is reported once" (fun () ->
  Run.eq (List.length (Testlib.emit_diags "(fn t1! ((x : int)) : int x)\n(fn f ((y : int)) : int (let ((t1 y) (z (t1! t1))) (t1! z)))")) 1;
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(fn t1! ((x : int)) : bool true)\n(test \"cap\" ((lambda ((t1 : int)) (t1! t1)) 1))")) [ "emit/name-collision" ])

let () = Run.register "emit: a digit-initial file name gets the module prefix N" (fun () ->
  Run.eq (Nl.Mlname.file_module "dir/0001-length.nl") "N0001_length";
  Run.eq (Nl.Mlname.file_module "foo-bar.nl") "Foo_bar";
  Run.eq (Nl.Driver.module_name_of "0001-length.nl") "N0001_length")

let () = Run.register "emit: a property over a user generator emits" (fun () ->
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(val g : (Gen.t int) Gen.small-int)\n(property \"p\" ((x g)) (= x x))")) [])
(* (mutex T) and (domain_local T) have OCaml lowerings *)
let () = Run.register "emit: (mutex T) and (domain_local T) lower to Nl_rt.Guard.t and Domain.DLS.key" (fun () ->
  let o = emit "(fn f ((m : (mutex (Hashtbl.t string int))) (k : (domain_local int))) : unit ())" in
  Run.contains o.ml "(m : (string, int) Hashtbl.t Nl_rt.Guard.t)";
  Run.contains o.ml "(k : int Domain.DLS.key)";
  let o = emit "(type t (record (m : (mutex int)) (k : (domain_local int))))" in
  Run.contains o.ml "m : int Nl_rt.Guard.t";
  Run.contains o.ml "k : int Domain.DLS.key";
  Run.eq (List.map Nl.Diag.code (Testlib.emit_diags "(fn f ((a : (atomic int))) : int 1)")) [])
let () = Run.register "emit: Mutex.new ~level emits Guard.create ~level" (fun () ->
  let o = emit "(val m : (mutex int) (Mutex.new ~level:2 (lambda ((u : unit)) 0)))" in
  Run.contains o.ml "Nl_rt.Guard.create ~level:2";
  let o' = emit "(val m : (mutex int) (Mutex.new (lambda ((u : unit)) 0)))" in
  Run.contains o'.ml "Nl_rt.Guard.create (fun";
  Run.fails (fun () -> Run.contains o'.ml "~level"))
let () = Run.register "emit: Par and Mutex calls are shimmed, Atomic direct" (fun () ->
  let o = emit "(fn f ((pool : Par.pool) (c : (atomic int))) : unit (Par.for pool 0 3 (lambda ((i : int)) (Atomic.incr c))))\n(val m : (mutex int) (Mutex.new (lambda ((u : unit)) 0)))" in
  Run.contains o.ml "Nl_rt.Par.for_ pool 0 3";
  Run.contains o.ml "Atomic.incr c";
  Run.contains o.ml "Nl_rt.Guard.create")
(* emit/unsupported inside a module has a real span. GADTs emit, so the trigger is a
   macro-internal value whose type the signature hides (macro_internal_items), in a module nested
   in another module: the item reports at the inner module's form, not at the outer one's. No
   construct of a (sig ..) item is unsupported, so only the module case is tested. *)
let () = Run.register "emit: unsupported inside a module or sig points at its item" (fun () ->
  let d src = match Testlib.emit_diags src with [ d ] -> d | ds -> failwith (Printf.sprintf "%d diags" (List.length ds)) in
  let x =
    d "(val z : int 0)\n(module O (val a : int 1)\n  (module M (sig (macro wrap))\n    (type box (| (Box int)))\n    (fn mk ((x : int)) : box (Box x))\n    (fn un ((b : box)) : int (match b ((Box x) x)))\n    (defmacro wrap :usage \"(wrap x)\" ((_ x) (un (mk x)))))\n  (fn use ((k : int)) : int (M.wrap k)))"
  in
  Run.eq x.message "macro-internal value mk has a type the signature hides";
  Run.eq x.primary.span.start.line 3)

let () = Run.register "emit: constructors of a shimmed .nli type are spelled through the shim" (fun () ->
  let o = emit "(val a : Sexp.t (Sexp.Atom \"a\"))\n(fn f ((s : Sexp.t)) : int (match s ((Sexp.Atom _) 0) ((Sexp.List xs) (List.length xs))))\n(val j : Yojson.Safe.view (Yojson.Safe.Int 1))" in
  Run.contains o.ml "Sexplib0.Sexp.Atom \"a\"";
  Run.contains o.ml "Sexplib0.Sexp.List xs";
  Run.contains o.ml "Nl_rt.Json.Int 1")

let () = Run.register "emit: prelude modules imply libraries" (fun () ->
  let f = Testlib.tast_file ~name:"t" "(fn s ((j : Yojson.Safe.t)) : string (Yojson.Safe.to-string j))" in
  (match Nl.Emit_file.findlib_requires f with
  | Ok l -> Run.eq l [ "yojson" ]
  | Error _ -> failwith "requires");
  let files = Nl.Dune_gen.project ~name:"t" ~requires:[ "yojson" ] ~has_main:false in
  Run.contains (List.assoc "src/dune" files) "(libraries nl_rt yojson)")

(* the formatted text with runs of whitespace collapsed, for substring checks across ocamlformat's line breaks *)
let flat_emit src =
  let o = emit src in
  let b = Buffer.create 256 and sp = ref false in
  String.iter (function ' ' | '\n' -> sp := true | c -> if !sp && Buffer.length b > 0 then Buffer.add_char b ' '; sp := false; Buffer.add_char b c) o.ml;
  { o with ml = Buffer.contents b }

let () = Run.register "emit: property with two generators nests pairs and printers" (fun () ->
  let o = flat_emit "(property \"one\" ((x Gen.small-int)) (>= x 0))\n(property \"three\" ((x Gen.small-int) (y Gen.bool) (z Gen.small-int)) (or y (>= (+ x z) 0)))\n(fn g ((x : int)) : int x)" in
  Run.contains o.ml "Nl_rt.Test.add_property \"one\" QCheck2.Gen.nat_small (fun x -> Nl_rt.Sexp_of.int x) (fun x -> x >= 0)";
  Run.contains o.ml "(QCheck2.Gen.pair QCheck2.Gen.nat_small (QCheck2.Gen.pair QCheck2.Gen.bool QCheck2.Gen.nat_small))";
  Run.contains o.ml "(fun (x, (y, z)) -> Nl_rt.Sexp_of.tuple [ Nl_rt.Sexp_of.int x; Nl_rt.Sexp_of.bool y; Nl_rt.Sexp_of.int z ])";
  Run.eq ~show:(fun l -> String.concat "," (List.map (fun (a, b) -> Printf.sprintf "%d:%d" a b) l)) (List.map (fun ((s : Nl.Loc.span), (l, _)) -> (s.start.line, l)) o.map) [ (3, 15) ])

let () = Run.register "emit: printer_text" (fun () ->
  let p = Nl.Emit.printer_text ~ec:Nl.Emit.empty_ctx in
  Run.eq (p (Nl.Printer.List (Nl.Printer.Option Nl.Printer.Int))) "(Nl_rt.Sexp_of.list (Nl_rt.Sexp_of.option Nl_rt.Sexp_of.int))";
  Run.eq (p (Nl.Printer.Tuple [ Nl.Printer.Int; Nl.Printer.Bool ])) "(fun (y0, y1) -> Nl_rt.Sexp_of.tuple [ Nl_rt.Sexp_of.int y0; Nl_rt.Sexp_of.bool y1 ])";
  Run.eq (p (Nl.Printer.Sexp ([ "M" ], "my-t", [ Nl.Printer.Int ]))) "(M.my_t_to_sexp Nl_rt.Sexp_of.int)";
  Run.eq (p (Nl.Printer.Show ([], "t", []))) "(Nl_rt.Sexp_of.of_show (show_t))";
  Run.eq (p (Nl.Printer.Show ([], "tree", [ Nl.Printer.Int ]))) "(Nl_rt.Sexp_of.of_show (show_tree Nl_rt.Pp.int))";
  Run.eq (p Nl.Printer.Identity) "(fun s -> s)";
  Run.eq (p (Nl.Printer.Opaque "a \"b\"")) "(Nl_rt.Sexp_of.opaque \"a \\\"b\\\"\")")

let () = Run.register "emit: parametric derived-show printer gets a Format printer per parameter" (fun () ->
  let o = flat_emit "(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive show gen))\n(property \"r\" ((t (gen-tree Gen.int))) true)" in
  Run.contains o.ml "(Nl_rt.Sexp_of.of_show (show_tree Nl_rt.Pp.int)) t")

let () = Run.register "emit: nested derived show uses pp-T directly, not a re-escaped atom" (fun () ->
  let o = flat_emit "(type point (record (x : int) (y : string)) (derive show gen))\n(type (tree a) (| Leaf (Node (tree a) a (tree a))) (derive show gen))\n(property \"r\" ((t (gen-tree gen-point))) true)" in
  Run.contains o.ml "(Nl_rt.Sexp_of.of_show (show_tree pp_point)) t";
  Run.eq ~show:(fun s -> s) (Nl.Emit.pp_text ~ec:Nl.Emit.empty_ctx (Nl.Printer.Show ([], "tree", [ Nl.Printer.Show ([], "point", []) ]))) "(pp_tree pp_point)")

let () = Run.register "emit: test-io runs under Eio_main.run" (fun () ->
  let o = flat_emit "(test-io \"io\" (lambda ((env : Eio.env)) true))\n(fn g ((x : int)) : int x)" in
  Run.contains o.ml "let () = Nl_rt.Test.add_unit \"io\" (fun () -> Eio_main.run (fun env -> (fun env -> true) env))";
  Run.eq ~show:(fun l -> String.concat "," (List.map (fun (a, b) -> Printf.sprintf "%d:%d" a b) l)) (List.map (fun ((s : Nl.Loc.span), (l, _)) -> (s.start.line, l)) o.map) [ (2, 5) ])

let () = Run.register "emit: test-io adds eio_main to the libraries" (fun () ->
  let f = Testlib.tast_file ~name:"t" "(test-io \"io\" (lambda ((env : Eio.env)) true))" in
  (match Nl.Emit_file.findlib_requires f with Ok l -> Run.eq (List.mem "eio_main" l) true | Error _ -> failwith "requires"))

(* a macro-internal value is emitted qualified and declared in its module's signature *)
let twice_src =
  "(module M (sig (macro twice) (val n : int))\n  (fn helper ((x : int)) : int (* 2 x))\n  (val n : int 1)\n  (defmacro twice :usage \"(twice x)\" ((_ x) (helper (helper x)))))\n(fn use ((k : int)) : int (M.twice k))"
let () = Run.register "macros: the hidden name is emitted qualified and added to the module signature with a macro-internal comment" (fun () ->
  let o = emit twice_src in
  Run.contains o.ml "module M : sig\n  val n : int\n  val helper : int -> int (* macro-internal *)\nend";
  Run.contains o.ml "M.helper (M.helper k)")
let () = Run.register "macros: a macro-internal value whose type the signature hides is unsupported" (fun () ->
  let ds =
    Testlib.emit_diags
      "(module M (sig (macro wrap))\n  (type box (| (Box int)))\n  (fn mk ((x : int)) : box (Box x))\n  (fn un ((b : box)) : int (match b ((Box x) x)))\n  (defmacro wrap :usage \"(wrap x)\" ((_ x) (un (mk x)))))\n(fn use ((k : int)) : int (M.wrap k))"
  in
  Run.eq (List.map Nl.Diag.code ds) [ "emit/unsupported" ];
  Run.eq (List.hd ds).message "macro-internal value mk has a type the signature hides";
  (* reported at the module (module M ..) form, the first form of the file *)
  Run.eq (List.hd ds).primary.path [ 0 ];
  Run.eq ((List.hd ds).primary.span.start.line, (List.hd ds).primary.span.start.col) (1, 1))

(* a property inside a module names its own module's printers unqualified *)
let () = Run.register "emit: property printer inside a module strips the current module path" (fun () ->
  let o = flat_emit "(module M (type t (| A B) (derive show gen)) (property \"p\" ((x gen-t)) (match x (A true) (B false))) (module N (type u (| C) (derive sexp gen)) (property \"q\" ((y gen-u) (z gen-t)) true)))" in
  Run.contains o.ml "(fun x -> (Nl_rt.Sexp_of.of_show show_t) x)";
  Run.contains o.ml "Nl_rt.Sexp_of.tuple [ u_to_sexp y; (Nl_rt.Sexp_of.of_show show_t) z ]";
  Run.fails (fun () -> Run.contains o.ml "M.show_t");
  Run.fails (fun () -> Run.contains o.ml "N.u_to_sexp"))

(* a prelude open emits nothing; opened shimmed constructors keep their shim spelling *)
let () = Run.register "emit: open of a prelude module and unqualified shimmed constructors" (fun () ->
  let o = flat_emit "(open Sexp)\n(fn h ((s : t)) : int (match s ((Atom _) 1) ((List _) 2)))\n(val k : int (h (Atom \"a\")))\n(open Yojson.Safe)\n(val x : int (match (Int 2) ((Int n) n) (_ 0)))" in
  Run.fails (fun () -> Run.contains o.ml "open ");
  Run.contains o.ml "match s with Sexplib0.Sexp.Atom _ -> 1 | Sexplib0.Sexp.List _ -> 2";
  Run.contains o.ml "h (Sexplib0.Sexp.Atom \"a\")";
  Run.contains o.ml "match Nl_rt.Json.Int 2 with Nl_rt.Json.Int n -> n")

(* a file whose module would shadow a Stdlib or runtime module is rejected *)
let () = Run.register "emit: module name reserved" (fun () ->
  let codes file =
    let a, _ = Nl.Driver.check_and_emit ~file "(test \"len\" (= (List.length [1 2]) 2))" in
    List.map Nl.Diag.code a.diags
  in
  Run.eq (codes "list.nl") [ "emit/module-name-reserved" ];
  Run.eq (codes "nl-rt.nl") [ "emit/module-name-reserved" ];
  Run.eq (codes "dir/string.nl") [ "emit/module-name-reserved" ];
  Run.eq (codes "https_origin.nl") [ "emit/module-name-reserved" ];
  Run.eq (codes "nl_rt_https.nl") [ "emit/module-name-reserved" ];
  Run.eq (codes "nl_rt_tls.nl") [ "emit/module-name-reserved" ];
  Run.eq (codes "nl_rt_web.nl") [ "emit/module-name-reserved" ];
  Run.eq (codes "lists.nl") [];
  let a, _ = Nl.Driver.check_and_emit ~file:"option.nl" "(val x : int 1)" in
  Run.eq (List.map (fun (d : Nl.Diag.t) -> d.message) a.diags)
    [ "module name `Option` collides with an OCaml library module; rename the file" ])

(* a user module, at any depth, emitted under a module name the
   runtime library owns (Nl_rt, Nl_rt_*, Sexplib0, QCheck2) would take the library's place for the emitted code
   below it; it is emit/module-name-reserved at the module, in nl check, for every program *)
let () = Run.register "emit: a user module never takes a runtime module's name" (fun () ->
  let errs ?(file = "m.nl") src =
    let a, _ = Nl.Driver.check_and_emit ~file src in
    List.filter Nl.Diag.is_error a.diags
  in
  let body = "(fn zero ((x : int)) : int 0)" in
  List.iter
    (fun (src, at) ->
      match errs src with
      | [ d ] ->
          Run.eq ~show:Fun.id d.code "emit/module-name-reserved";
          let o = d.primary.span.start.off in
          Run.eq ~show:Fun.id (String.sub src o (String.length at)) at;
          Run.contains d.message "reserved for the nl runtime"
      | ds -> failwith (src ^ ": want one emit/module-name-reserved, got " ^ String.concat "; " (List.map (fun (d : Nl.Diag.t) -> d.code ^ " " ^ d.message) ds)))
    [ ("(module Nl-rt-mssql " ^ body ^ ")", "(module Nl-rt-mssql");
      ("(module Nl_rt_mssql " ^ body ^ ")", "(module Nl_rt_mssql");
      ("(module Nl-rt-sql " ^ body ^ ")", "(module Nl-rt-sql");
      ("(module Nl-rt-tds " ^ body ^ ")", "(module Nl-rt-tds");
      ("(module Nl-rt-eio " ^ body ^ ")", "(module Nl-rt-eio");
      ("(module Nl-rt-sql-io " ^ body ^ ")", "(module Nl-rt-sql-io");
      (* Nl-rt is renamed Nl_rt_ by the module namespace's rule; that name is the runtime's prefix, so it is refused *)
      ("(module Nl-rt " ^ body ^ ")", "(module Nl-rt");
      ("(module Nl_rt " ^ body ^ ")", "(module Nl_rt");
      ("(module Sexplib0 " ^ body ^ ")", "(module Sexplib0");
      ("(module QCheck2 " ^ body ^ ")", "(module QCheck2");
      (* nested, then opened: nl sees no prelude name re-bound, OCaml would *)
      ("(module X (module Nl-rt-mssql " ^ body ^ "))\n(open X)\n(val y : int (Nl-rt-mssql.zero 1))", "(module Nl-rt-mssql");
      ("(module X (module Y (module Nl-rt-https " ^ body ^ ")))", "(module Nl-rt-https");
      ("(functor Nl-rt-web ((X : (sig (val v : int)))) (val z : int 0))", "(functor Nl-rt-web");
      ("(functor F ((Nl-rt-mssql : (sig (val v : int)))) (val z : int 0))", "(functor F") ];
  (* the names beside the rule stay accepted *)
  List.iter
    (fun m -> match errs ("(module " ^ m ^ " " ^ body ^ ")") with [] -> () | ds -> failwith (m ^ ": " ^ String.concat "; " (List.map Nl.Diag.code ds)))
    [ "Nl"; "Nlrt"; "Rt-mssql"; "My-nl-rt"; "Nl-rtx"; "Mssql-rt"; "Sexplib" ];
  (* a file module of the prefix is refused by the prefix rule, not by a list of names *)
  Run.eq (List.map Nl.Diag.code (errs ~file:"nl_rt_mssql.nl" "(val x : int 1)")) [ "emit/module-name-reserved" ];
  Run.eq (List.map Nl.Diag.code (errs ~file:"nl-rt-tds.nl" "(val x : int 1)")) [ "emit/module-name-reserved" ];
  (* every library head a prelude shim names is either renamed (Mlname.emitted_modules) or refused *)
  let pdir = Filename.concat (Run.repo_root ()) "nl/prelude" in
  Array.iter
    (fun f ->
      if Filename.check_suffix f ".nli" then begin
        let s = In_channel.with_open_bin (Filename.concat pdir f) In_channel.input_all in
        let n = String.length s in
        let rec go i =
          match String.index_from_opt s i '(' with
          | None -> ()
          | Some j ->
              (if j + 7 < n && String.sub s j 7 = "(shim \"" then
                 let k = j + 7 in
                 let e = ref k in
                 while !e < n && (match s.[!e] with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) do incr e done;
                 let head = String.sub s k (!e - k) in
                 if !e < n && s.[!e] = '.' && head <> "" && head.[0] >= 'A' && head.[0] <= 'Z'
                    && not (List.mem head Nl.Mlname.emitted_modules || Nl.Mlname.runtime_owned head)
                 then failwith (Printf.sprintf "%s: shim head %s is neither renamed nor refused as a user module" f head));
              go (j + 1)
        in
        go 0
      end)
    (Sys.readdir pdir))

(* parallel lowers to async/await (11 §4); unsafe_sendable keeps a comment *)
let () =
  let count sub s =
    let n = String.length sub in
    let rec go i acc =
      if i + n > String.length s then acc else if String.sub s i n = sub then go (i + n) (acc + 1) else go (i + 1) acc
    in
    go 0 0
  in
  let index sub s =
    let n = String.length sub in
    let rec go i = if i + n > String.length s then failwith ("missing: " ^ sub) else if String.sub s i n = sub then i else go (i + 1) in
    go 0
  in
  let idx_from from sub s =
    let n = String.length sub in
    let rec go i = if i + n > String.length s then failwith ("missing: " ^ sub) else if String.sub s i n = sub then i else go (i + 1) in
    go from
  in
  Run.register "emit: parallel lowers to async in source order, then await in source order, pool bound once" (fun () ->
    let o = emit "(fn f ((pool : Par.pool)) : int (parallel pool (a 1) (b 2) (+ a b)))" in
    Run.eq ~show:string_of_int (count "Nl_rt.Par.async" o.ml) 2;
    Run.eq ~show:string_of_int (count "Nl_rt.Par.await" o.ml) 2;
    let async1 = index "Nl_rt.Par.async" o.ml in
    let async2 = idx_from (async1 + 1) "Nl_rt.Par.async" o.ml in
    let await1 = index "Nl_rt.Par.await" o.ml in
    Run.eq (await1 > async2) true;
    let let_a = index "let a = Nl_rt.Par.await" o.ml and let_b = index "let b = Nl_rt.Par.await" o.ml in
    Run.eq (let_a < let_b) true;
    let o2 = emit "(fn id ((p : Par.pool)) : Par.pool p)\n(fn f ((pool : Par.pool)) : int (parallel (id pool) (a 1) (b 2) (+ a b)))" in
    Run.eq ~show:string_of_int (count "id pool" o2.ml) 1);
  Run.register "emit: a branch's ANF lets stay inside its thunk" (fun () ->
    let o =
      emit
        "(fn next! ((c : (ref int))) : int (do (set! c (+ (deref c) 1)) (deref c)))\n(fn g ((a : int) (b : int)) : int (+ a b))\n(fn f ((pool : Par.pool) (c : (ref int))) : int (parallel pool (a (g (next! c) (next! c))) (b 1) (+ a b)))"
    in
    let t1 = index "let t1 = next c in" o.ml in
    let async1 = index "Nl_rt.Par.async" o.ml in
    Run.eq (t1 > index "fun () ->" o.ml) true;
    Run.eq (t1 < idx_from (async1 + 1) "Nl_rt.Par.async" o.ml) true);
  Run.register "emit: an unsafe_sendable around a match is parenthesised before ;" (fun () ->
    let o = emit "(fn f ((x : (option int)) (r : (ref int))) : int (do (unsafe_sendable (match x ((Some v) (set! r v)) (None ())) \"r\") (deref r)))" in
    Run.contains o.ml "(* nl: UNSAFE_SENDABLE: r *)";
    (* the last arm must not absorb "; !r" *)
    Run.contains o.ml "(* nl: UNSAFE_SENDABLE: r *)\n  (match x with Some v -> r := v | None -> ());\n  !r");
  Run.register "emit: unsafe_sendable keeps a comment with *) escaped" (fun () ->
    let o = emit "(fn f ((x : int)) : int (unsafe_sendable x \"a *) b\"))" in
    Run.contains o.ml "(* nl: UNSAFE_SENDABLE: a * ) b *) x")

let () =
  Run.register "emit: unsafe_sendable escapes comment openers and quotes in the reason" (fun () ->
    let o = emit "(fn f ((x : int)) : int (unsafe_sendable x \"a (* b *) \\\"c\\\"\"))" in
    Run.contains o.ml "(* nl: UNSAFE_SENDABLE: a ( * b * ) 'c' *) x")

(* OCaml lexes quoted strings {|..|} and {id|..|id} inside comments, so an
   unclosed opener in the reason broke the comment; every { becomes "{ " *)
let () =
  Run.register "emit: unsafe_sendable escapes quoted-string openers in the reason" (fun () ->
    let o = emit "(fn f ((x : int)) : int (unsafe_sendable x \"opens a quoted string {| never closed\"))" in
    Run.contains o.ml "(* nl: UNSAFE_SENDABLE: opens a quoted string { | never closed *) x";
    let o = emit "(fn f ((x : int)) : int (unsafe_sendable x \"tagged {foo| quoted\"))" in
    Run.contains o.ml "(* nl: UNSAFE_SENDABLE: tagged { foo| quoted *) x";
    let _, ds = Nl.Driver.check_source ~file:"unsafe.nl" "(fn f ((r : (ref int))) : (ref int)\n  (unsafe_sendable r \"opens a quoted string {| never closed\"))" in
    match List.filter Nl.Diag.is_error ds with [] -> () | d :: _ -> failwith (d.code ^ ": " ^ d.message))

(* OCaml GADTs, locally abstract heads and match annotations. *)
let gadt_expr =
  "(type (expr a) (gadt (Int ((n : int)) (expr int)) (Bool ((b : bool)) (expr bool)) (If ((c : (expr bool)) (t : (expr a)) (e : (expr a))) (expr a)) (Add ((l : (expr int)) (r : (expr int))) (expr int)) (Eq ((l : (expr int)) (r : (expr int))) (expr bool))))\n"
let gadt_eval =
  "(fn eval ((e : (expr a))) : a (match e ((Int n) n) ((Bool b) b) ((If c t f) (if (eval c) (eval t) (eval f))) ((Add l r) (+ (eval l) (eval r))) ((Eq l r) (= (eval l) (eval r)))))\n"
let gadt_vec =
  "(type z (| Z)) (type (s n) (| (S n))) (type (vec n a) (gadt (Nil () (vec z a)) (Cons ((x : a) (xs : (vec n a))) (vec (s n) a))))\n"
(* ocamlformat may break lines anywhere; compare with all whitespace runs collapsed *)
let squash s = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (function '\n' -> ' ' | c -> c) s)))
let has ml s = Run.contains (squash ml) s

let () = Run.register "emit: gadt types" (fun () ->
  let o = emit gadt_expr in
  has o.ml "type _ expr = | Int : int -> int expr | Bool : bool -> bool expr | If : bool expr * 'a expr * 'a expr -> 'a expr | Add : int expr * int expr -> int expr | Eq : int expr * int expr -> bool expr";
  let o = emit gadt_vec in
  has o.ml "type (_, _) vec = | Nil : (z, 'a) vec | Cons : 'a * ('n, 'a) vec -> ('n s, 'a) vec";
  let o = emit "(type t (gadt (P ((p : (tuple int int))) t) (F ((f : (-> int int))) t)))" in
  has o.ml "P : (int * int) -> t | F : (int -> int) -> t")

let () = Run.register "emit: gadt fn heads" (fun () ->
  let o = emit (gadt_expr ^ gadt_eval) in
  has o.ml "let rec eval : type a. a expr -> a = fun (e : a expr) ->";
  let o = emit (gadt_vec ^ "(fn head ((v : (vec (s n) a))) : a (match v ((Cons x _) x)))") in
  has o.ml "let head : type n a. (n s, a) vec -> a = fun (v : (n s, a) vec) ->";
  let o = emit (gadt_expr ^ gadt_eval ^ "(fn runner () : (-> (expr a) a) (lambda ((e : (expr a))) (match e ((Int n) n) (_ (eval e)))))") in
  has o.ml "let runner : type a. unit -> a expr -> a = fun () ->";
  let o = emit (gadt_expr ^ "(fn ev ((e : (expr a))) : (result a (| Bad)) (match e ((Int n) (Ok n)) (_ (Error Bad))))") in
  has o.ml "let ev : type a. a expr -> (a, [ `Bad ]) result = fun (e : a expr) ->")

let () = Run.register "emit: gadt matches on GADT scrutinees are annotated" (fun () ->
  let o = emit (gadt_expr ^ gadt_eval ^ "(fn small ((n : int)) : int (match n (0 1) (_ n)))") in
  has o.ml "| Eq (l, r) -> let t3 : int = eval l in let t4 : int = eval r in t3 = t4 : a)";
  has o.ml "(match (e : a expr) with";
  has o.ml "let small (n : int) : int = match n with 0 -> 1 | _ -> n")

let () = Run.register "emit: gadt in an and-group with a variant" (fun () ->
  let o =
    emit
      "(type (expr a) (gadt (Lit ((n : int)) (expr int)) (Box ((t : tree)) (expr tree))) (and tree (| Leaf (Node (expr int)))))\n(fn ev ((e : (expr a))) : int (match e ((Lit n) n) ((Box t) (sum t))))\n(fn sum ((t : tree)) : int (match t (Leaf 0) ((Node e) (ev e))))"
  in
  has o.ml "type _ expr = Lit : int -> int expr | Box : tree -> tree expr and tree = Leaf | Node of int expr";
  has o.ml "let rec ev : type a. a expr -> int = fun (e : a expr) ->";
  has o.ml "and sum (t : tree) : int =";
  let rec count i = match String.index_from_opt o.ml i '.' with
    | Some j -> (if j >= 6 && String.sub o.ml (j - 6) 6 = "type a" then 1 else 0) + count (j + 1)
    | None -> 0
  in
  Run.eq (count 0) 1)

(* a constructor variable is quoted as the checker resolved it, not by its
   spelling: a type of that name in some module does not make it a type, and a head parameter
   spelled like a type of the file is still the variable *)
let () = Run.register "emit: gadt constructor variables follow the checker's resolution" (fun () ->
  let o = emit "(module K (type q (| Q)))\n(type (box b) (gadt (C ((y : q)) (box q)) (D ((n : int)) (box int))))" in
  has o.ml "type _ box = C : 'q -> 'q box | D : int -> int box";
  let o = emit "(module K (type q (| Q)))\n(module L (type (box b) (gadt (C ((y : q)) (box q)) (D ((n : int)) (box int)))))" in
  has o.ml "type _ box = C : 'q -> 'q box | D : int -> int box";
  let o = emit "(type t (| T))\n(type (box a) (gadt (B ((x : t)) (box t)) (C ((y : a)) (box a))))" in
  has o.ml "type _ box = B : t -> t box | C : 'a -> 'a box";
  let o = emit "(type z (| Z))\n(type (w z) (gadt (W1 ((x : int)) (w int)) (W2 ((y : z)) (w z))))\n(val v : (w int) (W2 5))" in
  has o.ml "type _ w = W1 : int -> int w | W2 : 'z -> 'z w";
  (* a variable written only under a shape-changing alias *)
  let o = emit "(type (p a) (tuple a a))\n(type (box x) (gadt (C ((x : (p b))) (box (p b))) (D ((n : int)) (box int))))\n(val w : (box (p int)) (C (tuple 1 2)))" in
  has o.ml "type _ box = C : 'b p -> 'b p box | D : int -> int box")

(* A local or parameter spelled like a non-pure prelude name ([ref]) is a user variable at every
   occurrence, not the prelude item, so its binder and every use carry the same OCaml spelling. *)
let () = Run.register "emit: a binder spelled ref, exit or mod is renamed at every use" (fun () ->
  let o = flat_emit
    "(fn pick ((ref : (list int)) (exit : int) (mod : int)) : int (match ref ([] (+ exit mod)) ((:: h _) (let ((ref (+ h 1))) (+ ref exit)))))\n(fn other ((ref_ : int)) : int (+ ref_ 1))" in
  Run.contains o.ml "let pick (ref_ : int list) (exit : int) (mod_ : int) : int = match ref_ with | [] -> exit + mod_ | h :: _ -> let ref_ = h + 1 in ref_ + exit";
  Run.contains o.ml "let other (ref_ : int) : int = ref_ + 1";
  Run.eq (try Run.contains o.ml "match ref with"; false with Failure _ -> true) true)

(* A scope holding both ref_ and ref would spell both ref_ and emit wrong code
   ([let f3 (ref_ : int) (ref_ : int) = ref_ - ref_]). The two names collide like any pair of nl
   names with one OCaml spelling: emit/name-collision at the second binder, nothing emitted. *)
let () = Run.register "emit: ref_ and ref in one scope collide" (fun () ->
  let codes src = List.map Nl.Diag.code (Testlib.emit_diags src) in
  (* sibling parameters, the (f3 5 2) case: OCaml would compute 0, not 3 *)
  let ds = Testlib.emit_diags "(fn f3 ((ref_ : int) (ref : int)) : int (- ref_ ref))\n(test \"f3\" (= (f3 5 2) 3))" in
  Run.eq (List.map Nl.Diag.code ds) [ "emit/name-collision" ];
  Run.eq (List.hd ds).message "ref_ and ref both map to the OCaml name ref_";
  (* sibling let binders: nl computes (g 2) = 8, OCaml would compute 0 *)
  Run.eq (codes "(fn g ((x : int)) : int (let ((ref_ 10) (ref x)) (- ref_ ref)))") [ "emit/name-collision" ];
  (* either order, and top-level values *)
  Run.eq (codes "(fn f ((ref : int) (ref_ : int)) : int (- ref_ ref))") [ "emit/name-collision" ];
  Run.eq (codes "(val ref_ : int 1)\n(val ref : int 2)") [ "emit/name-collision" ];
  (* nested: the inner ref would capture the outer ref_ the body references *)
  Run.eq (codes "(fn h ((ref_ : int)) : int (let ((ref 1)) (+ ref_ ref)))") [ "emit/name-collision" ];
  (* other locals named like prelude values stay fine *)
  Run.eq
    (codes
       "(fn f1 ((ref : int)) : int (+ ref 1))\n(fn f2 ((exit : int)) : int (* exit 2))\n(fn f4 ((print_endline : int)) : int print_endline)\n(fn f5 ((l : (list int))) : int (List.fold_left (lambda (ref x) (+ ref x)) 0 l))\n(fn f6 ((x : int)) : int (let ((r (ref x))) (do (set! r (+ (deref r) 1)) (deref r))))\n(fn f7 ((b : bool)) : bool (not b))\n(fn f8 ((ignore : int)) : int (let ((fst ignore)) (+ fst 1)))")
    [];
  (* ref and ref_ in different functions never meet *)
  Run.eq (codes "(fn a ((ref : int)) : int ref)\n(fn b ((ref_ : int)) : int ref_)") [])

(* Mlname.user_module spells a user module Int as Int_ (clear of Stdlib.Int), so Int and Int_ share one
   OCaml name: emit/name-collision, not two [module Int_ =]. A lone Int still emits as Int_. A root
   module cannot be named Int (a prelude module), so the pair is nested. *)
let () = Run.register "emit: modules spelled Int and Int_ collide" (fun () ->
  let ds = Testlib.emit_diags "(module M (module Int (val x : int 1))\n  (module Int_ (val y : int 2)))" in
  Run.eq (List.map Nl.Diag.code ds) [ "emit/name-collision" ];
  let d = List.hd ds in
  Run.eq d.message "Int and Int_ both map to the OCaml name Int_";
  Run.eq (List.map (fun (f : Nl.Diag.fix) -> f.title) d.fixes) [ "rename Int_ or Int" ];
  let o = emit "(module M (module Int (val x : int 1))\n  (val z : int Int.x))" in
  Run.contains o.ml "module Int_ =";
  Run.eq (Testlib.emit_diags "(module M (module Int (val x : int 1))\n  (val z : int Int.x))") [])

(* lemmas and lemma calls are erased, syntactically and unconditionally *)
let () =
  let fx n = Run.read ("nl/tests/unit/refine/lemma/" ^ n ^ ".nl") in
  let emit_with ~refine n =
    match Nl.Driver.check_and_emit ~refine ~file:"erase.nl" (fx n) with
    | _, Ok o -> o.ml
    | a, Error () -> failwith (String.concat "; " (List.map (fun (d : Nl.Diag.t) -> d.code ^ ": " ^ d.message) a.diags))
  in
  Run.register "lemma: erased byte-identically" (fun () ->
    let by_hand = emit_with ~refine:true "erase-by-hand" in
    Run.eq (emit_with ~refine:true "erase") by_hand;
    Run.eq (emit_with ~refine:false "erase") by_hand);
  (* the scope is laid out again without the lemmas' call edges *)
  Run.register "lemma: a lemma's callee is not hoisted" (fun () ->
    let by_hand = emit_with ~refine:true "erase-hoist-by-hand" in
    Run.contains by_hand "let f (n : int) : int = n\nlet v : int = 3\nlet g";
    Run.eq (emit_with ~refine:true "erase-hoist") by_hand;
    Run.eq (emit_with ~refine:false "erase-hoist") by_hand);
  Run.register "lemma: a group only a lemma held together splits" (fun () ->
    let by_hand = emit_with ~refine:true "erase-split-by-hand" in
    Run.contains by_hand "let f (n : int) : int = g n\nlet h";
    Run.eq (emit_with ~refine:true "erase-split") by_hand;
    Run.eq (emit_with ~refine:false "erase-split") by_hand);
  Run.register "lemma: measure used only in lemma not emitted" (fun () ->
    let ml = emit_with ~refine:true "measure-only-in-lemma" in
    let has sub = let n = String.length ml and k = String.length sub in
      let rec go i = i + k <= n && (String.sub ml i k = sub || go (i + 1)) in go 0 in
    if has "count_m" then failwith ml;
    Run.contains ml "let size")

(* a Req.json item lives in Nl_rt.Req_json, which needs yojson *)
let () = Run.register "emit: a Req.json item implies yojson" (fun () ->
  let req src = match Nl.Emit_file.findlib_requires (Testlib.tast_file ~name:"t" src) with Ok l -> l | Error _ -> failwith "requires" in
  let show = String.concat "," in
  Run.eq ~show (req "(fn f ((t : Req.text)) : bool (match (Req.json? t) ((Some _) true) (None false)))") [ "yojson" ];
  Run.eq ~show (req "(type r (record (x : Req.text)) (derive of-req-json))") [ "yojson" ];
  Run.eq ~show (req "(fn f ((t : Req.text)) : int (Req.length t))") [];
  let o = match Nl.Emit_file.file (Testlib.tast_file ~name:"t" "(fn f ((t : Req.text)) : bool (match (Req.json? t) ((Some _) true) (None false)))") with Ok o -> o | Error _ -> failwith "emit" in
  Run.contains o.ml "Nl_rt.Req_json.json_opt")

(* a (phantom ..) shim type prints without its phantom arguments *)
let () = Run.register "emit: phantom_shim_emit" (fun () ->
  let d = Testlib.temp_dir "nl-phantom" "" in
  Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc ->
    output_string oc
      "(type (conn s) opaque (shim \"Dbx.t\") (phantom s))\n(type (t a) opaque (shim \"Queue.t\"))\n(type (r a s) opaque (shim \"Foo.t\") (phantom s))\n(type open opaque)\n(type closed opaque)\n(val connect : (-> int (conn open)) (shim \"Dbx.connect\"))\n(val close : (-> (conn open) (conn closed)) (shim \"Dbx.close\"))\n(val mk : (-> (t int) (r int open)) (shim \"Foo.mk\"))\n");
  let src = "(import X (ocaml \"x.nli\"))\n(fn go ((n : int)) : (X.conn X.closed) (X.close (X.connect n)))\n(fn q ((x : (X.t int)) (c : (X.conn X.open))) : (X.conn X.open) c)\n(fn w ((x : (X.t int))) : (X.r int X.open) (X.mk x))\n" in
  let f = match Testlib.run ~send:false ~file:(Filename.concat d "t.nl") src with Some f, _ -> f | None, _ -> failwith "check" in
  let o = match Nl.Emit_file.file f with Ok o -> o | Error ds -> failwith (Nl.Diag.code (List.hd ds)) in
  Run.contains o.ml "let go (n : int) : Dbx.t =";
  Run.contains o.ml "(c : Dbx.t) : Dbx.t = c";
  Run.contains o.ml "(x : int Queue.t)";
  Run.contains o.ml ": int Foo.t =";
  let has sub = let n = String.length o.ml and k = String.length sub in
    let rec go i = i + k <= n && (String.sub o.ml i k = sub || go (i + 1)) in go 0 in
  if has "'s Dbx.t" || has "_ Dbx.t" || has "X.open" then failwith o.ml)

(* a hyphenated error-row tag is mangled like a constructor name (`Not-cancelable` is
   `Not_cancelable) in the result type, the expression, the pattern, an annotated row and a row-subtraction alias
   pattern, and the emitted file compiles. *)
let () = Run.register "emit: hyphenated row tags are mangled and build" (fun () ->
  let o =
    emit
      ("(fn c ((n : int)) : (result unit (| Not-cancelable (Out-of-range int) Other-thing)) (match n (0 (Error Not-cancelable)) (1 (Error (Out-of-range n))) (2 (Error Other-thing)) (_ (Ok ()))))\n"
     ^ "(fn f ((n : int)) : int (match (c n) ((Ok _) 0) ((Error Not-cancelable) 1) ((Error (Out-of-range k)) k) ((Error Other-thing) 3)))\n"
     ^ "(fn g ((n : int)) : (result unit (| (Out-of-range int) Other-thing)) (match (c n) ((Ok v) (Ok v)) ((Error Not-cancelable) (Ok ())) ((Error e) (Error e))))\n"
     ^ "(val h : (-> int (result unit (| Not-cancelable (Out-of-range int) Other-thing))) c)\n")
  in
  Run.contains o.ml "[ `Not_cancelable | `Other_thing | `Out_of_range of int ]";
  Run.contains o.ml "Error `Not_cancelable";
  Run.contains o.ml "Error ((`Other_thing | `Out_of_range _) as e)";
  let has sub = let n = String.length sub in let rec go i = i + n <= String.length o.ml && (String.sub o.ml i n = sub || go (i + 1)) in go 0 in
  if has "`Not-" || has "`Out-" || has "`Other-" then failwith o.ml;
  let d = Testlib.temp_dir "nl-rowtag" "" in
  Out_channel.with_open_bin (Filename.concat d "t.ml") (fun oc -> output_string oc o.ml);
  let log = Filename.concat d "t.log" in
  let cmd = Filename.quote_command "ocamlfind" [ "ocamlc"; "-c"; "t.ml" ] ~stdout:log ~stderr:log in
  if Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote d) cmd) <> 0 then
    failwith ("ocamlc -c failed:\n" ^ In_channel.with_open_bin log In_channel.input_all ^ "\n" ^ o.ml))

(* the time prelude types print as their shims, every zone phantom dropped *)
let () = Run.register "emit: time types print as their shims" (fun () ->
  let o = emit "(fn f ((z : (Tz.t Tz.local)) (i : Instant.t) (d : Duration.t)) : (Datetime.t Tz.local) (Datetime.in-zone z (Instant.add i d)))\n(fn g ((x : Date.t)) : Date.weekday (Date.weekday x))\n" in
  Run.contains o.ml "(z : Nl_rt.Time.tz) (i : Nl_rt.Time.instant) (d : Nl_rt.Time.duration) :\n    Nl_rt.Time.datetime";
  Run.contains o.ml "(x : int) : Nl_rt.Time.weekday";
  let has sub = let n = String.length o.ml and k = String.length sub in
    let rec go i = i + k <= n && (String.sub o.ml i k = sub || go (i + 1)) in go 0 in
  if has "unit Nl_rt" || has "Tz.local" || has "_ Nl_rt.Time" then failwith o.ml)

(* project mode copies the x.ml / x.mli beside an imported x.nli into src/, unchanged;
   without them nothing extra is written *)
let () = Run.register "emit: sibling ml copied" (fun () ->
  let read p = In_channel.with_open_bin p In_channel.input_all in
  let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s) in
  let ls d = let a = Sys.readdir d in Array.sort compare a; Array.to_list a in
  let emit_in d =
    let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
    let log = Filename.concat d "emit.log" in
    let cmd = Filename.quote_command exe [ "emit"; "--no-refine"; "--format"; "text"; "--out"; "proj"; "lib/m.nl" ] ~stdout:log ~stderr:log in
    if Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote d) cmd) <> 0 then failwith ("emit failed:\n" ^ read log)
  in
  let setup ~sibling =
    let d = Testlib.temp_dir "nl-sibling" "" in
    Sys.mkdir (Filename.concat d "lib") 0o755;
    Sys.mkdir (Filename.concat d "lib/db") 0o755;
    write (Filename.concat d "lib/db/x.nli") "(val inc : (-> int int))\n";
    write (Filename.concat d "lib/m.nl") "(import X (ocaml \"db/x.nli\"))\n\n(fn f ((n : int)) : int (X.inc n))\n";
    if sibling then (
      write (Filename.concat d "lib/db/x.ml") "let inc n = n + 1\n";
      write (Filename.concat d "lib/db/x.mli") "val inc : int -> int\n");
    d
  in
  let d = setup ~sibling:true in
  emit_in d;
  Run.eq ~show:(String.concat "; ") (ls (Filename.concat d "proj/src")) [ "dune"; "m.ml"; "x.ml"; "x.mli" ];
  Run.eq ~show:Fun.id (read (Filename.concat d "proj/src/x.ml")) "let inc n = n + 1\n";
  Run.eq ~show:Fun.id (read (Filename.concat d "proj/src/x.mli")) "val inc : int -> int\n";
  (match Nl.Tools.run_build (Filename.concat d "proj") with Ok () -> () | Error e -> failwith ("dune build: " ^ e));
  let d = setup ~sibling:false in
  emit_in d;
  Run.eq ~show:(String.concat "; ") (ls (Filename.concat d "proj/src")) [ "dune"; "m.ml" ])

(* an OCaml error inside a copied sibling is reported at the sibling's own path and line,
   with no "emitter bug" fix *)
let () = Run.register "emit: sibling ml error names the sibling" (fun () ->
  let read p = In_channel.with_open_bin p In_channel.input_all in
  let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s) in
  let d = Testlib.temp_dir "nl-sibling-err" "" in
  Sys.mkdir (Filename.concat d "lib") 0o755;
  Sys.mkdir (Filename.concat d "lib/db") 0o755;
  write (Filename.concat d "lib/db/x.nli") "(val inc : (-> int int))\n";
  write (Filename.concat d "lib/db/x.ml") "(* x *)\nlet inc n = n + \"one\"\n";
  write (Filename.concat d "lib/m.nl") "(import X (ocaml \"db/x.nli\"))\n\n(fn f ((n : int)) : int (X.inc n))\n";
  let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
  let log = Filename.concat d "emit.log" in
  let cmd = Filename.quote_command exe [ "emit"; "--no-refine"; "--deterministic"; "--format"; "json"; "--out"; "proj"; "--build"; "lib/m.nl" ] ~stdout:log ~stderr:log in
  let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote d) cmd) in
  let out = read log in
  Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
  Run.contains out "\"code\":\"emit/ocaml-error\"";
  Run.contains out "\"file\":\"lib/db/x.ml\"";
  Run.contains out "\"line\":2";
  Run.contains out "OCaml rejected lib/db/x.ml, line 2";
  if Run.(try contains out "emitter bug"; true with _ -> false) then failwith ("emitter-bug fix offered:\n" ^ out))

(* two imports whose siblings share a basename (a/x.ml, b/x.ml) would map to one src/x.ml; the emit
   refuses instead of keeping one silently *)
let () = Run.register "emit: sibling basename clash" (fun () ->
  let read p = In_channel.with_open_bin p In_channel.input_all in
  let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s) in
  let d = Testlib.temp_dir "nl-sibling-clash" "" in
  List.iter (fun s -> Sys.mkdir (Filename.concat d s) 0o755) [ "lib"; "lib/a"; "lib/b" ];
  List.iter
    (fun s ->
      write (Filename.concat d ("lib/" ^ s ^ "/x.nli")) "(val inc : (-> int int))\n";
      write (Filename.concat d ("lib/" ^ s ^ "/x.ml")) "let inc n = n + 1\n")
    [ "a"; "b" ];
  write (Filename.concat d "lib/m.nl") "(import A (ocaml \"a/x.nli\"))\n(import B (ocaml \"b/x.nli\"))\n\n(fn f ((n : int)) : int (A.inc (B.inc n)))\n";
  let exe = Filename.concat (Run.repo_root ()) "nl/_build/default/bin/main.exe" in
  let log = Filename.concat d "emit.log" in
  let cmd = Filename.quote_command exe [ "emit"; "--no-refine"; "--format"; "json"; "--out"; "proj"; "lib/m.nl" ] ~stdout:log ~stderr:log in
  let code = Sys.command (Printf.sprintf "cd %s && %s" (Filename.quote d) cmd) in
  let out = read log in
  Run.eq ~show:(fun c -> string_of_int c ^ "\n" ^ out) code 1;
  Run.contains out "\"code\":\"emit/name-collision\"";
  Run.contains out "lib/a/x.ml";
  Run.contains out "lib/b/x.ml")

(* the library follows the shims a file reaches; the shared pure half
   (Nl_rt.Sql: values, rows, the query record, the hooks, the errors) is in nl_rt, so a program reaching only it
   links neither nl_rt.sql nor nl_rt.mssql *)
let () = Run.register "emit: sql libraries by shim prefix" (fun () ->
  let show = String.concat "," in
  let req f = match Nl.Emit_file.findlib_requires f with Ok l -> l | Error _ -> failwith "requires" in
  let src_dune l = List.assoc "src/dune" (Nl.Dune_gen.project ~name:"t" ~requires:l ~has_main:false) in
  let has hay sub = let n = String.length hay and k = String.length sub in
    let rec go i = i + k <= n && (String.sub hay i k = sub || go (i + 1)) in go 0 in
  let value_only = req (Testlib.tast_file ~name:"t" "(fn f ((n : int) (r : Sql.row)) : (tuple Sql.value (option Sql.value)) (tuple (Sql.of-int n) (Sql.column? r \"x\")))\n(fn w ((u : unit)) : (list (tuple string Sql.sqltype)) [(tuple \"a\" (Sql.Int Sql.I8))])\n(fn e ((x : Sql.error) (y : (Sql.write-error int))) : string (match x ((Sql.Connection m) m) ((Sql.Query c _) c) ((Sql.Decode _) (match y ((Sql.Failed _) \"f\") (_ \"w\")))))") in
  Run.eq ~show value_only [];
  if has (src_dune value_only) "nl_rt.sql" then failwith (src_dune value_only);
  let exec =
    req (Testlib.tast_file ~name:"t"
           "(fn go ((c : (Sql.conn Sql.rw)) (q : (Sql.query unit unit (Sql.write Sql.any-conflict)))) : bool\n  (match (Sql.exec c q ()) ((Outcome.Done _) true) (_ false)))")
  in
  Run.eq ~show exec [ "nl_rt.sql" ];
  Run.contains (src_dune exec) "nl_rt.sql";
  (* a type alone reaches its shim *)
  Run.eq ~show (req (Testlib.tast_file ~name:"t" "(fn f ((c : Sql.config)) : Sql.config c)")) [ "nl_rt.sql" ];
  (* an imported .nli val whose shim is Nl_rt_mssql.* (emission only; never built) *)
  let d = Testlib.temp_dir "nl-mssql-lib" "" in
  Out_channel.with_open_bin (Filename.concat d "x.nli") (fun oc -> output_string oc "(val go : (-> int int) (shim \"Nl_rt_mssql.go\"))\n");
  let f =
    match Testlib.run ~send:false ~file:(Filename.concat d "t.nl") "(import X (ocaml \"x.nli\"))\n(fn h ((n : int)) : int (X.go n))\n" with
    | Some f, _ -> f
    | None, _ -> failwith "check"
  in
  let l = req f in
  Run.eq ~show l [ "nl_rt.mssql" ];
  Run.contains (src_dune l) "nl_rt.mssql";
  (match Nl.Emit_file.file f with Ok o -> Run.contains o.ml "Nl_rt_mssql.go" | Error ds -> failwith (Nl.Diag.code (List.hd ds)));
  Run.eq ~show:Fun.id (Nl.Emit_file.lib_of_symbol "Nl_rt_mssql.fetch") "nl_rt.mssql";
  Run.eq ~show (Nl.Emit_file.libraries_of_symbols [ "Nl_rt_mssql.fetch" ]) [ "nl_rt.mssql" ])
